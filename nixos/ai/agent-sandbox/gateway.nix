{
  config,
  lib,
  pkgs,
  ...
}:

let
  shuntDirectory = "agent-sandbox-openai";
  modelGatewaySocket = "/run/${shuntDirectory}/ingress/gateway.sock";
  shuntTokenFile = "/run/${shuntDirectory}/gateway.env";
  inherit (import ./credentials.nix) stateDirectory shuntAuth;
  policy = import ./policy.nix;
  inherit (policy)
    dependencies
    localModel
    modelProviders
    research
    shunt
    ;
  join = lib.concatStringsSep " ";
  hosts = join dependencies.https.hosts;

  # The VM and its Shunt service run as this user on hivemind.
  sandboxUser = "viv";
  caddy = config.services.caddy;

  shuntPackage = pkgs.callPackage ../../../pkgs/shunt { };
  makeShuntConfig =
    name: providers:
    (pkgs.formats.toml { }).generate name {
      server = {
        bind = "${policy.hostLoopback}:${toString shunt.hostPort}";
        default_provider = "unmapped";
        auth.tokens_env = "SHUNT_CLIENT_TOKENS";
      };
      providers =
        lib.mapAttrs (
          name: provider:
          (removeAttrs provider [ "baseUrl" ])
          // {
            base_url = provider.baseUrl;
            inherit (shuntAuth.${name}) auth;
          }
          // lib.optionalAttrs (shuntAuth.${name}.auth == "api_key") {
            api_key_env = shuntAuth.${name}.apiKey.env;
          }
        ) providers
        // {
          # Unmapped requests must not fall through to shunt's Anthropic default.
          unmapped = {
            kind = "anthropic";
            base_url = "http://127.0.0.1:0";
            auth = "passthrough";
          };
        };
      routes = lib.mapAttrsToList (model: { provider, upstream_model, ... }: {
        inherit model provider upstream_model;
      }) (lib.filterAttrs (_: model: builtins.hasAttr model.provider providers) (import ./models.nix));
    };
  shuntConfig = makeShuntConfig "agent-sandbox-shunt.toml" modelProviders;
  codexOnlyShuntConfig = makeShuntConfig "agent-sandbox-shunt-codex-only.toml" (
    removeAttrs modelProviders [ "abliteration" ]
  );
in
{
  services.caddy = {
    enable = true;
    package = pkgs.caddy.withPlugins {
      plugins = [ "github.com/caddyserver/forwardproxy@v0.0.0-20260321230143-0aab84dad4fc" ];
      hash = "sha256-EZYpYvAryPsRLQ7cg4wOXREOYqjg/MPCgowxHo25XJE=";
    };

    virtualHosts = {
      # Local models via llama-server.
      "http://:${toString localModel.host.port}" = {
        listenAddresses = [ localModel.host.address ];
        logFormat = null;
        extraConfig = ''
          @completion {
            method ${join localModel.methods}
            path ${join localModel.paths}
            query ""
          }
          handle @completion {
            reverse_proxy ${policy.hostLoopback}:${toString config.services.llama-cpp.settings.port} {
              header_up -Authorization
              header_up -Cookie
            }
          }
          handle {
            respond 403
          }
        '';
      };

      # Dependency downloads and the existing Nix binary cache share this port.
      "http://:${toString dependencies.host.port}" = {
        listenAddresses = [ dependencies.host.address ];
        logFormat = null;
        extraConfig = ''
          # Match the host before invoking the proxy so rejected names aren't resolved.
          @dependency {
            method CONNECT
            host ${hosts}
          }
          handle @dependency {
            route {
              forward_proxy {
                ports ${toString dependencies.https.port}
                dial_timeout 10s
                hide_ip
                hide_via
                acl {
                  deny ${join dependencies.https.denyIPv4}
                  deny ${join dependencies.https.denyIPv6}
                  allow ${hosts}
                  deny all
                }
              }
            }
          }

          @cache {
            method ${join dependencies.cache.methods}
            path ${join dependencies.cache.paths}
            query ""
          }
          handle @cache {
            reverse_proxy https://${dependencies.cache.upstream} {
              header_up Host ${dependencies.cache.upstream}
              header_up -Authorization
              header_up -Cookie
            }
          }
          handle {
            respond 403
          }
        '';
      };

      # Research MCP; restrict Host even though the listener is loopback-only.
      "http://:${toString research.host.port}" = {
        listenAddresses = [ research.host.address ];
        logFormat = null;
        extraConfig = ''
          @research {
            path /mcp
            header Host ${policy.guestAddress}:${toString research.guestPort}
            header Host ${research.host.address}:${toString research.host.port}
          }
          handle @research {
            request_body {
              max_size 16384
            }
            reverse_proxy ${policy.hostLoopback}:${toString research.mcpPort} {
              header_up -Authorization
              header_up -Cookie
              header_up -X-Forwarded-For
            }
          }
          handle {
            respond 403
          }
        '';
      };

      # Host-authenticated models via the user's Shunt service.
      "http://:48086" = {
        # A site label; the listener is a Unix socket.
        # Only the VM launcher can traverse the socket's directory besides Caddy.
        listenAddresses = [ "unix/${modelGatewaySocket}|0222" ];
        logFormat = null;
        extraConfig = ''
          @messages {
            method ${join shunt.methods}
            path ${join shunt.paths}
            query ""
          }
          handle @messages {
            reverse_proxy ${policy.hostLoopback}:${toString shunt.hostPort} {
              header_up -X-Api-Key
              header_up -Cookie
              header_up -X-Shunt-Token
              # Resolve at request time so the token is not in Caddy's admin config.
              header_up Authorization "Bearer {env.SHUNT_TOKEN}"
              header_down -X-Shunt-Account
            }
          }
          handle {
            respond 403
          }
        '';
      };
    };
  };

  systemd.services.caddy.serviceConfig = {
    EnvironmentFile = shuntTokenFile;
    ReadWritePaths = [ (dirOf modelGatewaySocket) ];
  };

  systemd.services.agent-sandbox-openai-access = {
    description = "Prepare the private OpenAI gateway socket and token";
    requiredBy = [ "caddy.service" ];
    before = [ "caddy.service" ];
    serviceConfig = {
      Type = "oneshot";
      RemainAfterExit = true;
      RuntimeDirectory = shuntDirectory;
      RuntimeDirectoryMode = "0700";
      RuntimeDirectoryPreserve = true;
      UMask = "0077";
    };
    path = [
      pkgs.acl
      pkgs.coreutils
      pkgs.openssl
    ];
    script = ''
      install -d -m 0700 -o ${caddy.user} -g ${caddy.group} "$RUNTIME_DIRECTORY/ingress"
      setfacl -m u:${sandboxUser}:--x "$RUNTIME_DIRECTORY/ingress"
      setfacl -m u:${sandboxUser}:--x,u:${caddy.user}:--x "$RUNTIME_DIRECTORY"

      if [[ ! -s ${shuntTokenFile} ]]; then
        token="$(openssl rand -hex 32)"
        temporary=$(mktemp "$RUNTIME_DIRECTORY/${baseNameOf shuntTokenFile}.XXXXXX")
        printf 'SHUNT_TOKEN=%s\n' "$token" > "$temporary"
        setfacl -m u:${sandboxUser}:r-- "$temporary"
        mv -T -- "$temporary" ${shuntTokenFile}
      fi
    '';
  };

  systemd.user.services.agent-sandbox = {
    wants = [ "agent-sandbox-openai.service" ];
    after = [ "agent-sandbox-openai.service" ];
    environment.AGENT_SANDBOX_MODEL_GATEWAY_SOCKET = modelGatewaySocket;
  };

  systemd.user.services.agent-sandbox-openai = {
    description = "Host-authenticated model gateway for the agent sandbox";
    partOf = [ "agent-sandbox.service" ];
    serviceConfig = {
      Type = "exec";
      EnvironmentFile = shuntTokenFile;
      StateDirectory = stateDirectory;
      StateDirectoryMode = "0700";
      UMask = "0077";
      Restart = "on-failure";
    };
    script = ''
      config=${shuntConfig}
      keyFile="$STATE_DIRECTORY/${shuntAuth.abliteration.apiKey.file}"
      if [[ -f "$keyFile" && -r "$keyFile" ]] && key="$(< "$keyFile")" && [[ -n "$key" ]]; then
        export ${shuntAuth.abliteration.apiKey.env}="$key"
      else
        echo "No readable Abliteration API key in $keyFile; starting Shunt with Codex only." >&2
        config=${codexOnlyShuntConfig}
      fi
      export SHUNT_CLIENT_TOKENS="sandbox:$SHUNT_TOKEN"
      export SHUNT_CODEX_ACCOUNTS_DIR="$STATE_DIRECTORY/${shuntAuth.codex.directory}"
      export CODEX_AUTH_FILE="$STATE_DIRECTORY/${shuntAuth.codex.authFile}"
      ${pkgs.coreutils}/bin/install -d -m 0700 -- "$SHUNT_CODEX_ACCOUNTS_DIR"
      exec ${lib.getExe shuntPackage} run --config "$config"
    '';
  };
}
