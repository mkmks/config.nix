{ config, lib, modulesPath, ... }:

let
  hostPkgs = config.virtualisation.host.pkgs;
  inherit (import ./credentials.nix) githubSsh;
  policy = import ./policy.nix;
  guestEndpoint = port: "${policy.guestAddress}:${toString port}";
  githubAgentRelay = hostPkgs.writeShellScript "agent-sandbox-github-relay" ''
    runtime="''${XDG_RUNTIME_DIR:-/run/user/$(${hostPkgs.coreutils}/bin/id -u)}"
    exec ${lib.getExe hostPkgs.python3} -I ${./ssh-agent-relay.py} \
      "$runtime/${policy.sshAgent.socket}" ${githubSsh.knownHosts} "$HOME/${githubSsh.identityFile}.pub"
  '';
  githubMcpRelay = hostPkgs.writeShellScript "agent-sandbox-github-mcp-relay" ''
    runtime="''${XDG_RUNTIME_DIR:-/run/user/$(${hostPkgs.coreutils}/bin/id -u)}"
    exec ${lib.getExe hostPkgs.socat} STDIO "UNIX-CONNECT:$runtime/${policy.githubMcp.socketName}"
  '';
  modelGatewayRelay = hostPkgs.writeShellScript "agent-sandbox-openai-relay" ''
    exec ${lib.getExe hostPkgs.socat} STDIO \
      "UNIX-CONNECT:''${AGENT_SANDBOX_MODEL_GATEWAY_SOCKET:?Set by the host agent-sandbox service}"
  '';
  systemDiskBytes = toString (config.virtualisation.diskSize * 1024 * 1024);
  wrapVm =
    vm:
    let
      runner = hostPkgs.writeShellApplication {
        name = vm.meta.mainProgram;
        runtimeInputs = [ hostPkgs.jq hostPkgs.qemu-utils ];
        text = ''
          defaultImage=${lib.escapeShellArg (toString config.virtualisation.diskImage)}
          image="''${NIX_DISK_IMAGE:-$defaultImage}"
          # The NixOS runner applies diskSize only when creating a new image.
          if [[ -e "$image" ]]; then
            size=$(qemu-img info -f qcow2 --output=json -- "$image" | jq -er '."virtual-size" | numbers')
            if (( size < ${systemDiskBytes} )); then
              qemu-img resize -q -f qcow2 -- "$image" ${systemDiskBytes}
            fi
          fi
          exec ${lib.getExe vm} "$@"
        '';
      };
    in
    hostPkgs.symlinkJoin {
      name = "agent-sandbox-vm";
      paths = [ vm ];
      inherit (vm) meta;
      postBuild = ''
        ln -sf ${lib.getExe runner} "$out/bin/${vm.meta.mainProgram}"
      '';
    };
  workspaceBytes = toString (100 * 1024 * 1024 * 1024);
  workspaceImage = hostPkgs.writeShellApplication {
    name = "agent-sandbox-workspace-image";
    runtimeInputs = [ hostPkgs.coreutils hostPkgs.jq hostPkgs.qemu-utils ];
    text = ''
      image=''${NIX_WORKSPACE_IMAGE:-"$(dirname -- "$1")/workspace.qcow2"}
      if [[ "$image" != /* || "$image" == "$1" || "$image" -ef "$1" ]]; then
        echo "NIX_WORKSPACE_IMAGE must be an absolute path distinct from the system image" >&2
        exit 1
      fi

      if [[ ! -e "$image" ]]; then
        temporary=$(mktemp -- "$image.XXXXXX")
        trap 'rm -f -- "$temporary"' EXIT
        qemu-img create -q -f qcow2 "$temporary" ${workspaceBytes}
        # Publish the disk atomically without replacing one from another launcher.
        ln -T -- "$temporary" "$image" || [[ -f "$image" ]]
      fi

      # Expand existing images before QEMU opens them. Never shrink a larger workspace.
      size=$(qemu-img info -f qcow2 --output=json "$image" | jq -er '."virtual-size" | numbers')
      if (( size < ${workspaceBytes} )); then
        qemu-img resize -q -f qcow2 "$image" ${workspaceBytes}
      fi

      printf '%s\n' "$image"
    '';
  };
in
{
  imports = [ "${modulesPath}/virtualisation/qemu-vm.nix" ];

  options.system.build.vm = lib.mkOption {
    type = lib.types.package;
    apply = wrapVm;
  };

  # Enable discard on the standard runner's system disk.
  options.virtualisation.qemu.drives = lib.mkOption {
    apply = map (
      drive:
      if drive.name == "root" then
        drive // { driveExtraOpts = drive.driveExtraOpts // { discard = "unmap"; }; }
      else
        drive
    );
  };

  # SLiRP relays these guest connections into private host Unix sockets.
  options.virtualisation.qemu.networkingOptions = lib.mkOption {
    apply =
      networkOptions:
      let
        prefix = "-netdev user,id=user.0,";
        isUserNetwork = lib.hasPrefix prefix;
        relays = lib.concatStrings [
          "'guestfwd=tcp:${guestEndpoint policy.githubSsh.signerPort}-cmd:${githubAgentRelay}',"
          "'guestfwd=tcp:${guestEndpoint policy.githubMcp.guestPort}-cmd:${githubMcpRelay}',"
          "'guestfwd=tcp:${guestEndpoint policy.shunt.guestPort}-cmd:${modelGatewayRelay}',"
        ];
      in
      assert lib.assertMsg (builtins.length (builtins.filter isUserNetwork networkOptions) == 1)
        "agent-sandbox: expected exactly one QEMU network option starting with '${prefix}' to attach guest relays";
      map (
        option: if isUserNetwork option then prefix + relays + lib.removePrefix prefix option else option
      ) networkOptions;
  };

  config.virtualisation = {
    graphics = false;
    cores = 12;
    memorySize = 32 * 1024;
    diskSize = 100 * 1024;
    useBootLoader = true;
    mountHostNixStore = false;
    restrictNetwork = true;
    forwardPorts = [
      {
        from = "host";
        inherit (policy.sshLogin) host;
        guest.port = policy.sshLogin.guestPort;
      }
    ] ++ map ({ guestPort, host, ... }: {
      from = "guest";
      guest = { address = policy.guestAddress; port = guestPort; };
      inherit host;
    }) [ policy.localModel policy.dependencies policy.githubSsh policy.research ];
    # The standard runner adds writable exchange directories by default.
    sharedDirectories = lib.mkForce { };
    qemu = {
      enableSharedMemory = false;
      guestAgent.enable = false;
      drives = [
        {
          name = "workspace";
          file = ''"$(${lib.getExe workspaceImage} "$NIX_DISK_IMAGE")"'';
          driveExtraOpts = {
            format = "qcow2";
            discard = "unmap";
          };
          deviceExtraOpts.serial = "workspace";
        }
      ];
    };
  };
}
