{ lib, pkgs, ... }:

let
  inherit (import ../credentials.nix) githubApi;
  inherit (import ../policy.nix) githubMcp;
  tools = lib.concatStringsSep "," (builtins.attrNames githubMcp.tools);
  features = lib.concatStringsSep "," githubMcp.features;
in
{
  systemd.user.services.agent-sandbox = {
    wants = [ "agent-sandbox-github-mcp.socket" ];
    after = [ "agent-sandbox-github-mcp.socket" ];
  };

  systemd.user.sockets.agent-sandbox-github-mcp = {
    description = "Private GitHub MCP socket for the sandbox";
    partOf = [ "agent-sandbox.service" ];
    listenStreams = [ "%t/${githubMcp.socketName}" ];
    socketConfig = {
      Accept = true;
      SocketMode = "0600";
      RemoveOnStop = true;
    };
  };

  systemd.user.services."agent-sandbox-github-mcp@" = {
    description = "GitHub MCP session for the sandbox";
    partOf = [ "agent-sandbox-github-mcp.socket" ];
    serviceConfig = {
      # Use the stored gh login, even if the user manager has a token override.
      UnsetEnvironment = [ "GH_TOKEN" "GITHUB_TOKEN" ];
      StandardInput = "socket";
      StandardOutput = "socket";
      StandardError = "journal";
      NoNewPrivileges = true;
      UMask = "0077";
    };
    script = ''
      if ! token="$(${lib.getExe pkgs.gh} auth token --hostname ${lib.escapeShellArg githubApi.host})" || [[ -z "$token" ]]; then
        echo 'No stored GitHub login; run gh auth login --hostname ${githubApi.host} on the host.' >&2
        exit 1
      fi
      export GITHUB_PERSONAL_ACCESS_TOKEN="$token"
      exec ${lib.getExe pkgs.github-mcp-server} --features=${lib.escapeShellArg features} stdio \
        --gh-host ${lib.escapeShellArg "https://${githubApi.host}"} --toolsets= --tools ${lib.escapeShellArg tools}
    '';
  };
}
