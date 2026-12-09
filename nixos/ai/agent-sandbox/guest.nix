{ config, lib, modulesPath, pkgs, ... }:

let
  hostPkgs = config.virtualisation.host.pkgs;
  policy = import ./policy.nix;
  guestEndpoint = port: "${policy.guestAddress}:${toString port}";
  dependencyGateway = "http://${guestEndpoint policy.dependencies.guestPort}";
  githubAgentRelay = hostPkgs.writeShellScript "agent-sandbox-github-relay" ''
    exec ${lib.getExe hostPkgs.python3} -I ${./github-agent-relay.py} ${./github-known-hosts}
  '';
  openaiRelay = hostPkgs.writeShellScript "agent-sandbox-openai-relay" ''
    exec ${lib.getExe hostPkgs.socat} STDIO UNIX-CONNECT:${policy.openai.socket}
  '';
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
  imports = [
    "${modulesPath}/virtualisation/qemu-vm.nix"
    {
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
        apply = map (
          lib.replaceStrings
            [ "-netdev user,id=user.0," ]
            [ (lib.concatStrings [
              "-netdev user,id=user.0,"
              "'guestfwd=tcp:${guestEndpoint policy.githubSsh.signerPort}-cmd:${githubAgentRelay}',"
              "'guestfwd=tcp:${guestEndpoint policy.openai.guestPort}-cmd:${openaiRelay}',"
            ]) ]
        );
      };
    }
  ];

  networking.hostName = "agent-sandbox";
  # NixOS applies this to login sessions and the Nix daemon's fetchers.
  networking.proxy = {
    httpsProxy = dependencyGateway;
    noProxy = lib.concatStringsSep "," [ "localhost" policy.hostLoopback "::1" policy.guestAddress ];
  };
  nixpkgs.hostPlatform = "x86_64-linux";
  system.stateVersion = "26.11";

  virtualisation = {
    graphics = false;
    cores = 4;
    memorySize = 16 * 1024;
    diskSize = 16 * 1024;
    useBootLoader = true;
    mountHostNixStore = false;
    fileSystems = {
      "/".autoResize = true;
      "/home/agent" = {
        device = "/dev/disk/by-id/virtio-workspace";
        fsType = "ext4";
        autoFormat = true;
        autoResize = true;
        options = [ "nodev" "nosuid" ];
      };
    };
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

  boot = {
    loader.grub.enable = true;
    kernelParams = [ "console=ttyS0,115200n8" ];
    growPartition = true;
  };
  users.users.agent.isNormalUser = true;
  users.users.agent.openssh.authorizedKeys.keys = [
    "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAIK0tapR+Dagn7C6mE/w7qcbyoGTQxKgG6kGAxWoFrmf0 nf@mkmks.org"
  ];
  services.getty.autologinUser = "agent";
  security.sudo.enable = false;

  systemd.tmpfiles.rules = [
    "d /home/agent 0700 agent users -"
    "d /home/agent/workspace 0750 agent users -"
  ];

  systemd.sockets.agent-sandbox-github = {
    wantedBy = [ "sockets.target" ];
    listenStreams = [ "/run/agent-sandbox-github.sock" ];
    socketConfig = {
      SocketUser = "agent";
      SocketMode = "0600";
    };
  };
  systemd.services.agent-sandbox-github.serviceConfig = {
    ExecStart = "${pkgs.systemd}/lib/systemd/systemd-socket-proxyd ${guestEndpoint policy.githubSsh.signerPort}";
    DynamicUser = true;
  };

  programs.git = {
    enable = true;
    # Route GitHub clone URLs through the guest's SSH forwarding rule.
    config.url."ssh://git@github.com/".insteadOf = "https://github.com/";
  };

  programs.ssh = {
    knownHostsFiles = [ ./github-known-hosts ];
    extraConfig = ''
      Host github.com ${policy.githubSsh.host.address}
        HostName ${policy.guestAddress}
        Port ${toString policy.githubSsh.guestPort}
        User git
        HostKeyAlias github.com
        HostKeyAlgorithms ssh-ed25519
        StrictHostKeyChecking yes
        IdentityAgent /run/agent-sandbox-github.sock
        ForwardAgent no
    '';
  };

  services.openssh = {
    enable = true;
    ports = [ policy.sshLogin.guestPort ];
    openFirewall = true;
    settings = {
      AllowUsers = [ "agent" ];
      AuthenticationMethods = "publickey";
      PasswordAuthentication = false;
      KbdInteractiveAuthentication = false;
      PermitRootLogin = "no";
      DisableForwarding = true;
      PermitTunnel = "no";
    };
  };

  nix = {
    settings = {
      experimental-features = [ "nix-command" "flakes" ];
      # The local nixpkgs registry entry comes from nixosSystem.
      flake-registry = "";
      substituters = lib.mkForce [ dependencyGateway ];
      min-free = 1024 * 1024 * 1024;
      max-free = 3 * 1024 * 1024 * 1024;
    };
    gc = {
      automatic = true;
      dates = "daily";
      persistent = true;
      options = "--delete-older-than 7d";
    };
  };

  services.fstrim.enable = true;
  systemd.services.nix-gc.onSuccess = [ "fstrim.service" ];

  environment.etc."opencode/opencode.json".text = builtins.toJSON {
    "$schema" = "https://opencode.ai/config.json";
    model = "openai-host/openai-gpt-6.2-sol";
    inherit (policy.opencode) websearch permissions;
    mcp.servers.research = {
      type = "remote";
      url = "http://${guestEndpoint policy.research.guestPort}/mcp";
      oauth = false;
      protocol = "legacy";
      codemode = false;
      timeout.execution = 45 * 1000;
    };
    providers.llama-cpp = {
      name = "llama-server (hivemind)";
      package = "@opencode/ai/providers/openai-compatible";
      settings.baseURL = "http://${guestEndpoint policy.localModel.guestPort}/v1";
      models."qwen4-35b-a3b" = {
        name = "qwen4-35b-a3b";
        capabilities = {
          tools = true;
          input = [ "text" "image" "video" ];
          output = [ "text" ];
        };
        limit = { context = 300000; output = 131072; };
      };
    };
    providers.openai-host = {
      name = "OpenAI on hivemind";
      package = "@opencode/ai/providers/anthropic-compatible";
      settings.baseURL = "http://${guestEndpoint policy.openai.guestPort}/v1";
      models = lib.mapAttrs (id: { limit, ... }: {
        name = id;
        inherit limit;
        capabilities = {
          tools = true;
          input = [ "text" "image" ];
          output = [ "text" ];
        };
      }) (import ./openai-models.nix);
    };
  };

  environment.systemPackages = [ pkgs.opencode ];
}
