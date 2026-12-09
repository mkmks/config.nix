{ lib, pkgs, ... }:

let
  policy = import ../policy.nix;
  inherit (policy) research;
  inherit (research) searchEngines;
in
{
  services.searx = {
    enable = true;
    settings = {
      use_default_settings.engines.keep_only = searchEngines;
      engines = map (name: { inherit name; disabled = false; }) searchEngines;
      server = {
        bind_address = policy.hostLoopback;
        port = research.searchPort;
        secret_key = "$SEARX_SECRET_KEY";
      };
      search.formats = [ "json" ];
      outgoing.request_timeout = 4;
    };
  };

  systemd.services.searx-init.script = lib.mkBefore ''
    export SEARX_SECRET_KEY="$(${lib.getExe pkgs.openssl} rand -hex 32)"
  '';

  systemd.services.agent-sandbox-research = {
    description = "Read-only web research for the agent sandbox";
    wantedBy = [ "multi-user.target" ];
    wants = [ "searx.service" ];
    after = [ "searx.service" ];
    environment = {
      SEARXNG_URL = "http://${policy.hostLoopback}:${toString research.searchPort}";
      SEARXNG_LITE_TOOLS = "true";
      MCP_HTTP_HOST = policy.hostLoopback;
      MCP_HTTP_PORT = toString research.mcpPort;
      MCP_HTTP_STATELESS = "true";
      MCP_HTTP_ALLOW_PRIVATE_URLS = "false";
      FETCH_TIMEOUT_MS = "8000";
      URL_READ_MAX_CONTENT_LENGTH_BYTES = "1048576";
      URL_READ_MAX_CHARS = "20000";
    };
    serviceConfig = {
      ExecStart = lib.getExe pkgs.mcp-searxng;
      DynamicUser = true;
      NoNewPrivileges = true;
      PrivateTmp = true;
      ProtectHome = true;
      ProtectSystem = "strict";
      # The old reader used only IPv4. Some of the host's local IPv6 addresses
      # are globally numbered and would pass an address-based private-IP check.
      RestrictAddressFamilies = [ "AF_UNIX" "AF_INET" "AF_NETLINK" ];
      # Keep destination DNS checks in the reader, even if the host uses a proxy.
      UnsetEnvironment = [
        "HTTP_PROXY" "http_proxy" "HTTPS_PROXY" "https_proxy"
        "ALL_PROXY" "all_proxy" "URL_READER_HTTP_PROXY" "URL_READER_HTTPS_PROXY"
      ];
      Restart = "on-failure";
    };
  };
}
