{ lib, pkgs, ... }:

let
  python = pkgs.python3.withPackages (ps: [ ps.mcp ps.trafilatura ]);
  engines = [ "brave" "bing" "google" "wikipedia" ];
in
{
  services.searx = {
    enable = true;
    settings = {
      use_default_settings.engines.keep_only = engines;
      engines = map (name: { inherit name; disabled = false; }) engines;
      server = {
        bind_address = "127.0.0.1";
        port = 48085;
        secret_key = "$SEARX_SECRET_KEY";
      };
      search.formats = [ "json" ];
      outgoing.request_timeout = 4;
    };
  };

  systemd.services.searx-init.script = lib.mkBefore ''
    export SEARX_SECRET_KEY="$(${lib.getExe pkgs.openssl} rand -hex 32)"
  '';

  systemd.services.agent-sandbox-web = {
    description = "Read-only web research for the agent sandbox";
    wantedBy = [ "multi-user.target" ];
    wants = [ "searx.service" ];
    after = [ "searx.service" ];
    path = [ pkgs.curl pkgs.iproute2 ];
    serviceConfig = {
      ExecStart = "${lib.getExe python} -I ${./web-research.py}";
      DynamicUser = true;
      NoNewPrivileges = true;
      PrivateTmp = true;
      ProtectHome = true;
      ProtectSystem = "strict";
      Restart = "on-failure";
    };
  };
}
