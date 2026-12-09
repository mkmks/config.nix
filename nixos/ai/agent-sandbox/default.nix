{ vm }:
{ lib, pkgs, ... }:

let
  stopVm = pkgs.writeShellScript "agent-sandbox-stop" ''
    set -euo pipefail
    if [[ -z "''${MAINPID:-}" || ! -S "$RUNTIME_DIRECTORY/monitor.sock" ]]; then
      exit 0
    fi

    printf 'system_powerdown\n' | ${lib.getExe pkgs.socat} -u STDIN "UNIX-CONNECT:$RUNTIME_DIRECTORY/monitor.sock"
    # ExecStop must wait for QEMU, or systemd will terminate it immediately.
    while kill -0 "$MAINPID" 2>/dev/null; do
      ${pkgs.coreutils}/bin/sleep 0.2
    done
  '';
in
{
  imports = [
    ./gateway.nix
    ./openai.nix
    ./research.nix
  ];

  environment.etc."ssh/agent-sandbox-github-known-hosts".source = ./github-known-hosts;

  systemd.user.services.agent-sandbox-github = {
    description = "Dedicated GitHub SSH agent for the sandbox";
    wantedBy = [ "default.target" ];
    unitConfig.ConditionUser = "!@system";
    serviceConfig = {
      Type = "exec";
      RuntimeDirectory = "agent-sandbox-github";
      RuntimeDirectoryMode = "0700";
      ExecStart = ''${pkgs.openssh}/bin/ssh-agent -D -P "" -a %t/agent-sandbox-github/agent.sock'';
      SuccessExitStatus = 2;
    };
  };

  systemd.user.services.agent-sandbox = {
    description = "Agent sandbox VM";
    serviceConfig = {
      Type = "exec";
      RuntimeDirectory = "agent-sandbox-vm";
      RuntimeDirectoryMode = "0700";
      StateDirectory = "agent-sandbox";
      StateDirectoryMode = "0700";
      ExecStop = stopVm;
      TimeoutStopSec = "60s";
    };
    script = ''
      # Use a fresh system disk for each guest build, with one shared workspace disk.
      system=$(${pkgs.coreutils}/bin/readlink ${vm}/system)
      generation=''${system##*/}
      export NIX_DISK_IMAGE="$STATE_DIRECTORY/guest-''${generation%%-*}.qcow2"
      export NIX_WORKSPACE_IMAGE="$STATE_DIRECTORY/workspace.qcow2"
      export TMPDIR="$RUNTIME_DIRECTORY" USE_TMPDIR=1
      export QEMU_OPTS="-monitor unix:$RUNTIME_DIRECTORY/monitor.sock,server=on,wait=off"
      exec ${vm}/bin/run-agent-sandbox-vm
    '';
  };

  environment.systemPackages = [
    (pkgs.writeShellApplication {
      name = "agent-sandbox";
      runtimeInputs = [ pkgs.coreutils pkgs.openssh pkgs.systemd ];
      text = ''
        usage='Usage: agent-sandbox {start|stop|ssh-add|login-openai}'
        if [[ $# -ne 1 ]]; then
          echo "$usage" >&2
          exit 2
        fi

        case "''${1:-}" in
          start|stop)
            exec systemctl --user "$1" agent-sandbox.service
            ;;
          ssh-add)
            key="$HOME/.ssh/agent-sandbox-github"
            if [[ ! -r "$key" || ! -r "$key.pub" ]]; then
              printf 'The sandbox needs both %s and %s.pub on the host.\n' "$key" "$key" >&2
              exit 1
            fi
            systemctl --user start agent-sandbox-github.service
            export SSH_AUTH_SOCK="''${XDG_RUNTIME_DIR:-/run/user/$(id -u)}/agent-sandbox-github/agent.sock"
            for _ in {1..50}; do
              [[ -S "$SSH_AUTH_SOCK" ]] && break
              sleep 0.1
            done
            exec ssh-add -k -H ${./github-known-hosts} -h git@github.com "$key"
            ;;
          login-openai)
            umask 077
            state="''${XDG_STATE_HOME:-$HOME/.local/state}/agent-sandbox-openai"
            install -d -m 0700 "$state" "$state/codex"
            export CODEX_HOME="$state/codex"
            exec ${lib.getExe pkgs.codex} -c cli_auth_credentials_store='"file"' login
            ;;
          -h|--help)
            echo "$usage"
            ;;
          *)
            echo "$usage" >&2
            exit 2
            ;;
        esac
      '';
    })
  ];
}
