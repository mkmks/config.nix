{ vm }:
{ lib, pkgs, ... }:

let
  inherit (import ./credentials.nix) stateDirectory githubSsh shuntAuth;
  inherit (import ./policy.nix) sshAgent;
  loadGithubSshKey = pkgs.writeShellApplication {
    name = "agent-sandbox-load-github-ssh-key";
    runtimeInputs = [ pkgs.coreutils pkgs.openssh ];
    text = ''
      key="$HOME/${githubSsh.identityFile}"
      if [[ ! -r "$key" || ! -r "$key.pub" ]]; then
        printf 'The sandbox needs both %s and %s.pub on the host.\n' "$key" "$key" >&2
        exit 1
      fi
      export SSH_AUTH_SOCK="''${XDG_RUNTIME_DIR:-/run/user/$(id -u)}/${sshAgent.socket}"
      for _ in {1..50}; do
        [[ -S "$SSH_AUTH_SOCK" ]] && break
        sleep 0.1
      done
      exec ssh-add -k -H ${githubSsh.knownHosts} -h ${lib.escapeShellArg githubSsh.destination} "$key"
    '';
  };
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
    ./mcp/github.nix
    ./mcp/research.nix
    ./gateway.nix
    ./ssh-agent.nix
  ];

  environment.etc."ssh/agent-sandbox-github-known-hosts".source = githubSsh.knownHosts;

  systemd.user.services.agent-sandbox = {
    description = "Agent sandbox VM";
    serviceConfig = {
      Type = "exec";
      RuntimeDirectory = "agent-sandbox-vm";
      RuntimeDirectoryMode = "0700";
      StateDirectory = stateDirectory;
      StateDirectoryMode = "0700";
      ExecStop = stopVm;
      TimeoutStopSec = "60s";
    };
    preStart = ''
      if ! SSH_ASKPASS_REQUIRE=never ${lib.getExe loadGithubSshKey} </dev/null; then
        echo 'GitHub SSH key was not loaded automatically; run agent-sandbox ssh-add if needed.' >&2
      fi
    '';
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
      runtimeInputs = [ pkgs.coreutils pkgs.systemd ];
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
            systemctl --user start ${sshAgent.name}.service
            exec ${lib.getExe loadGithubSshKey}
            ;;
          login-openai)
            umask 077
            state="''${XDG_STATE_HOME:-$HOME/.local/state}/${stateDirectory}"
            export CODEX_HOME="$state/${shuntAuth.codex.directory}"
            install -d -m 0700 -- "$state" "$CODEX_HOME"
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
