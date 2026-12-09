{ lib, pkgs, ... }:

let
  shunt = pkgs.callPackage ../../pkgs/shunt { };
  shuntConfig = (pkgs.formats.toml { }).generate "agent-sandbox-shunt.toml" {
    server = {
      bind = "127.0.0.1:48087";
      default_provider = "unmapped";
      auth.tokens_env = "SHUNT_CLIENT_TOKENS";
    };
    providers = {
      codex = {
        kind = "responses";
        base_url = "https://chatgpt.com/backend-api";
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
      (import ./agent-sandbox-openai-models.nix);
  };

  caddyConfig = pkgs.writeText "agent-sandbox-openai.Caddyfile" ''
    {
      admin off
      persist_config off
    }

    http:// {
      bind unix/{$XDG_RUNTIME_DIR}/agent-sandbox-openai/gateway.sock
      @messages {
        method POST
        path /v1/messages
        query ""
      }
      handle @messages {
        reverse_proxy 127.0.0.1:48087 {
          header_up -Authorization
          header_up -X-Api-Key
          header_up -Cookie
          header_up X-Shunt-Token {$SHUNT_TOKEN}
          header_down -X-Shunt-Account
        }
      }
      handle {
        respond 403
      }
    }
  '';
in
{
  systemd.user.services.agent-sandbox = {
    wants = [ "agent-sandbox-openai-ingress.service" ];
    after = [ "agent-sandbox-openai-ingress.service" ];
  };

  systemd.user.services.agent-sandbox-openai = {
    description = "Host-authenticated model gateway for the agent sandbox";
    partOf = [ "agent-sandbox.service" ];
    serviceConfig = {
      Type = "exec";
      RuntimeDirectory = "agent-sandbox-openai";
      RuntimeDirectoryMode = "0700";
      RuntimeDirectoryPreserve = "restart";
      StateDirectory = "agent-sandbox-openai";
      StateDirectoryMode = "0700";
      UMask = "0077";
      Restart = "on-failure";
    };
    preStart = ''
      if [[ ! -s "$RUNTIME_DIRECTORY/gateway.env" ]]; then
        token="$(${lib.getExe pkgs.openssl} rand -hex 32)"
        printf 'SHUNT_TOKEN=%s\n' "$token" > "$RUNTIME_DIRECTORY/gateway.env"
      fi
    '';
    script = ''
      source "$RUNTIME_DIRECTORY/gateway.env"
      export SHUNT_CLIENT_TOKENS="sandbox:$SHUNT_TOKEN"
      export SHUNT_CODEX_ACCOUNTS_DIR="$STATE_DIRECTORY/codex"
      export CODEX_AUTH_FILE="$STATE_DIRECTORY/codex/auth.json"
      exec ${lib.getExe shunt} run --config ${shuntConfig}
    '';
  };

  systemd.user.services.agent-sandbox-openai-ingress = {
    description = "Private socket for sandbox model requests";
    partOf = [ "agent-sandbox-openai.service" ];
    requires = [ "agent-sandbox-openai.service" ];
    after = [ "agent-sandbox-openai.service" ];
    serviceConfig = {
      Type = "notify";
      Environment = "XDG_DATA_HOME=%t/agent-sandbox-openai";
      EnvironmentFile = "%t/agent-sandbox-openai/gateway.env";
      ExecStart = "${lib.getExe pkgs.caddy} run --config ${caddyConfig} --adapter caddyfile";
      Restart = "on-failure";
    };
  };
}
