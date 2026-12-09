{ lib, pkgs, ... }:

let
  policy = import ./policy.nix;
  shunt = pkgs.callPackage ../../../pkgs/shunt { };
  shuntConfig = (pkgs.formats.toml { }).generate "agent-sandbox-shunt.toml" {
    server = {
      bind = "${policy.hostLoopback}:${toString policy.openai.shuntPort}";
      default_provider = "unmapped";
      auth.tokens_env = "SHUNT_CLIENT_TOKENS";
    };
    providers = {
      codex = {
        kind = "responses";
        base_url = policy.openai.upstream;
        auth = "chatgpt_oauth";
      };
      # Unmapped requests must not fall through to shunt's Anthropic default.
      unmapped = {
        kind = "anthropic";
        base_url = "http://127.0.0.1:0";
        auth = "passthrough";
      };
    };
    routes = lib.mapAttrsToList (model: { provider, upstream_model, ... }: {
      inherit model provider upstream_model;
    })
      (import ./openai-models.nix);
  };
in
{
  systemd.user.services.agent-sandbox = {
    wants = [ "agent-sandbox-openai.service" ];
    after = [ "agent-sandbox-openai.service" ];
  };

  systemd.user.services.agent-sandbox-openai = {
    description = "Host-authenticated model gateway for the agent sandbox";
    partOf = [ "agent-sandbox.service" ];
    serviceConfig = {
      Type = "exec";
      EnvironmentFile = policy.openai.tokenFile;
      StateDirectory = "agent-sandbox-openai";
      StateDirectoryMode = "0700";
      UMask = "0077";
      Restart = "on-failure";
    };
    script = ''
      export SHUNT_CLIENT_TOKENS="sandbox:$SHUNT_TOKEN"
      export SHUNT_CODEX_ACCOUNTS_DIR="$STATE_DIRECTORY/codex"
      export CODEX_AUTH_FILE="$STATE_DIRECTORY/codex/auth.json"
      exec ${lib.getExe shunt} run --config ${shuntConfig}
    '';
  };
}
