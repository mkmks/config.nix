{ config, lib, pkgs, ... }:

let
  inherit (import ./credentials.nix) githubSsh guestSsh;
  policy = import ./policy.nix;
  guestEndpoint = port: "${policy.guestAddress}:${toString port}";
  dependencyGateway = "http://${guestEndpoint policy.dependencies.guestPort}";
in
{
  networking.hostName = "agent-sandbox";
  # NixOS applies this to login sessions and the Nix daemon's fetchers.
  networking.proxy = {
    httpsProxy = dependencyGateway;
    noProxy = lib.concatStringsSep "," [ "localhost" policy.hostLoopback "::1" policy.guestAddress ];
  };
  nixpkgs.hostPlatform = "x86_64-linux";
  system.stateVersion = "26.11";

  virtualisation.fileSystems = {
    "/".autoResize = true;
    "/home/agent" = {
      device = "/dev/disk/by-id/virtio-workspace";
      fsType = "ext4";
      autoFormat = true;
      autoResize = true;
      options = [ "nodev" "nosuid" ];
    };
  };

  boot = {
    loader.grub.enable = true;
    kernelParams = [ "console=ttyS0,115200n8" ];
    growPartition = true;
  };
  users.users.agent.isNormalUser = true;
  users.users.agent.openssh.authorizedKeys.keys = guestSsh.authorizedKeys;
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
    lfs.enable = true;
    # Route GitHub clone URLs through the guest's SSH forwarding rule.
    config.url."ssh://git@github.com/".insteadOf = "https://github.com/";
  };

  programs.ssh = {
    knownHostsFiles = [ githubSsh.knownHosts ];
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

  programs.tmux = {
    enable = true;
    terminal = "tmux-256color";
    extraConfig = ''
      set -g status-position top

      # Preserve modified keys such as Ctrl+Tab for OpenCode.
      set -s extended-keys always
      set -s extended-keys-format csi-u

      set-hook -g after-new-session 'if-shell -F "#{==:#{session_name},opencode}" "new-window -dS -n btop ${lib.getExe pkgs.btop}"'
    '';
  };

  programs.bash.loginShellInit = ''
    # Keep TRAMP (TERM=dumb), SSH commands, and nested tmux shells unchanged.
    if [[ "$-" == *i* && -n "''${SSH_TTY:-}" && -z "''${TMUX:-}" \
          && "''${TERM:-dumb}" != dumb && -t 0 && -t 1 ]] && shopt -q login_shell; then
      ${lib.getExe config.programs.tmux.package} new-session -A -s opencode -n opencode -c "$HOME/workspace" \
        ${lib.getExe pkgs.opencode}
    fi
  '';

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

  environment.etc."opencode/sandbox-instructions.md".text = ''
    # Running tools in the sandbox

    Follow the repository's documented commands. If it provides a flake dev
    shell, use `nix develop -c <command>` for builds, tests, and linting.
    For a missing one-off tool that the dev shell does not provide, use
    `nix shell nixpkgs#<tool> -c <command>`. Use tools already on PATH directly
    when the project does not require the dev shell.

    Use the project's existing `flake.lock`. Pass `--no-update-lock-file` to
    `nix develop` when a lockfile exists, and do not update it or install tools
    persistently unless asked. If sandbox network restrictions block a
    dependency, report what failed.
  '';

  environment.etc."opencode/opencode.json".text = builtins.toJSON {
    "$schema" = "https://opencode.ai/config.json";
    model = "openai-host/openai-gpt-6.2-sol";
    instructions = [ "/etc/opencode/sandbox-instructions.md" ];
    inherit (policy.opencode) websearch permissions;
    mcp.servers.research = {
      type = "remote";
      url = "http://${guestEndpoint policy.research.guestPort}/mcp";
      oauth = false;
      protocol = "legacy";
      codemode = false;
      timeout.execution = 45 * 1000;
    };
    mcp.servers.github = {
      type = "local";
      command = [ (lib.getExe pkgs.socat) "STDIO" "TCP:${guestEndpoint policy.githubMcp.guestPort}" ];
      protocol = "legacy";
      codemode = false;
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
      models."qwen4-35b-a3b-abliterated" = {
        name = "qwen4-35b-a3b-abliterated";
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
      settings.baseURL = "http://${guestEndpoint policy.shunt.guestPort}/v1";
      models = lib.mapAttrs (id: { limit, capabilities, ... }: {
        name = id;
        inherit limit capabilities;
      }) (import ./models.nix);
    };
  };

  programs.nano.enable = false;
  environment.variables = {
    EDITOR = "mg";
    VISUAL = "mg";
  };
  environment.systemPackages = with pkgs; [
    btop
    mg
    opencode
  ];
}
