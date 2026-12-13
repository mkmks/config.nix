{config, pkgs, ...}:

{
  home = {    
    packages = with pkgs; [
      apktool
      cmake-language-server
      gh
    ];
  };

  programs = {

    # tools

    devenv = {
      enable = true;
      enableFishIntegration = true;
    };

    direnv = {
      enable = true;
      nix-direnv.enable = true;
    };

    git = {
      enable = true;
      lfs.enable = true;
      settings.user = {
        email = "nf@mkmks.org";
        name = "Nikita Frolov";
      };
    };

    k9s.enable = true;

    # editors

    emacs.extraPackages = e: with e; [
      agent-shell
      company
      direnv
      ein
      envrc
      flycheck
      flycheck-eglot
      magit
      projectile
      projectile-ripgrep
      nix-buffer
      # programming languages
      capnp-mode
      cmake-mode
      dockerfile-mode
      elm-mode
      nix-mode
      protobuf-mode
      sql-clickhouse
      terraform-mode
      toml-mode
      typescript-mode
      yaml-mode
      zig-mode
      ## haskell
      flycheck-haskell
      haskell-mode
      ## ocaml
      merlin
      tuareg
      ## rust
      cargo-mode
      flycheck-rust
      rustic
      ## scala
	    sbt-mode
	    scala-mode
      ## solidity
      solidity-flycheck
      solidity-mode
    ];
    
    helix = {
      enable = true;
    };
    
    # agents

    opencode = {
      enable = true;
      package = pkgs.opencode;
      settings = {
        "$schema" = "https://opencode.ai/config.json";
        mcp.servers = {
          notion = {
            type = "remote";
            url = "https://mcp.notion.com/mcp";
          };
          slack = {
            type = "remote";
            url = "https://mcp.slack.com/mcp";
          };
        };
        providers = {
          llama-cpp = {
            name = "llama-server (local)";
            package = "@opencode/ai/providers/openai-compatible";
            settings = {
              baseURL = "http://localhost:11435/v1";
            };
            models = {
              "gpt-oss:20b" = {
                name = "gpt-oss:20b";
                modelID = "gpt-oss-20b";
                capabilities = {
                  tools = true;
                  input = [ "text" ];
                  output = [ "text" ];
                };
                limit = { context = 131072; output = 8192; };
              };
              "qwen3.8-flash-next" = {
                name = "qwen3.8-flash-next";
                modelID = "qwen3.8-flash-next";
                capabilities = {
                  tools = true;
                  input = [ "text" "image" ];
                  output = [ "text" ];
                };
                limit = { context = 65536; output = 8192; };
              };
              "qwen3.8-flash-next-abliterated" = {
                name = "qwen3.8-flash-next-abliterated";
                modelID = "qwen3.8-flash-next-abliterated";
                capabilities = {
                  tools = true;
                  input = [ "text" "image" ];
                  output = [ "text" ];
                };
                limit = { context = 65536; output = 8192; };
              };
              "qwen4-35b-a3b" = {
                name = "qwen4-35b-a3b";
                modelID = "qwen4-35b-a3b";
                capabilities = {
                  tools = true;
                  input = [ "text" "image" "video" ];
                  output = [ "text" ];
                };
                limit = { context = 300000; output = 131072; };
              };
              "qwen4-35b-a3b-abliterated" = {
                name = "qwen4-35b-a3b-abliterated";
                modelID = "qwen4-35b-a3b-abliterated";
                capabilities = {
                  tools = true;
                  input = [ "text" "image" "video" ];
                  output = [ "text" ];
                };
                limit = { context = 300000; output = 131072; };
              };
            };
          };
        };
      };
    };
  };

  services.lorri.enable = true;
}
