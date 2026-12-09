{ config, lib, pkgs, ... }:

let
  policy = import ./policy.nix;
  inherit (policy) dependencies localModel openai research;
  join = lib.concatStringsSep " ";
  hosts = join dependencies.https.hosts;

  # The VM and its Shunt service run as this user on hivemind.
  sandboxUser = "viv";
  caddy = config.services.caddy;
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

      # OpenAI models via the user's Shunt service.
      ${openai.caddySite} = {
        # Only the VM launcher can traverse the socket's directory besides Caddy.
        listenAddresses = [ "unix/${openai.socket}|0222" ];
        logFormat = null;
        extraConfig = ''
          @messages {
            method ${join openai.methods}
            path ${join openai.paths}
            query ""
          }
          handle @messages {
            reverse_proxy ${policy.hostLoopback}:${toString openai.shuntPort} {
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
    EnvironmentFile = openai.tokenFile;
    ReadWritePaths = [ (dirOf openai.socket) ];
  };

  systemd.services.agent-sandbox-openai-access = {
    description = "Prepare the private OpenAI gateway socket and token";
    requiredBy = [ "caddy.service" ];
    before = [ "caddy.service" ];
    serviceConfig = {
      Type = "oneshot";
      RemainAfterExit = true;
      RuntimeDirectory = openai.runtimeDir;
      RuntimeDirectoryMode = "0700";
      RuntimeDirectoryPreserve = true;
      UMask = "0077";
    };
    path = [ pkgs.acl pkgs.coreutils pkgs.openssl ];
    script = ''
      install -d -m 0700 -o ${caddy.user} -g ${caddy.group} "$RUNTIME_DIRECTORY/ingress"
      setfacl -m u:${sandboxUser}:--x "$RUNTIME_DIRECTORY/ingress"
      setfacl -m u:${sandboxUser}:--x,u:${caddy.user}:--x "$RUNTIME_DIRECTORY"

      if [[ ! -s ${openai.tokenFile} ]]; then
        token="$(openssl rand -hex 32)"
        temporary=$(mktemp "$RUNTIME_DIRECTORY/gateway.env.XXXXXX")
        printf 'SHUNT_TOKEN=%s\n' "$token" > "$temporary"
        setfacl -m u:${sandboxUser}:r-- "$temporary"
        mv -T -- "$temporary" ${openai.tokenFile}
      fi
    '';
  };
}
