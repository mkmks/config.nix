rec {
  description = "My machines and home directories";

  inputs = {
    nixos.url = "github:nixos/nixpkgs/nixos-26.11";
    nixpkgs-unstable.url = "nixpkgs/nixpkgs-unstable";
    home-manager = {
      url = "github:nix-community/home-manager/release-26.11";
      inputs.nixpkgs.follows = "nixos";      
    };
    disko = {
      url = "github:nix-community/disko";
      inputs.nixpkgs.follows = "nixos";
    };
    # blockchains
    bitconix.url = "github:bitcoinix/bitcoinix/v0.2.1";
    ethereum-nix = {
      url = "github:nix-community/ethereum.nix";
      inputs.nixpkgs.follows = "nixos";
    };
    cardano-node.url = "github:IntersectMBO/cardano-node/11.2.1";
    cardano-db-sync = {
      url = "github:IntersectMBO/cardano-db-sync/13.8.0.0";
      # Only flake-compat matches the node's direct inputs.
      # Use db-sync's upstream lock for the rest to preserve cache compatibility.
      inputs.flake-compat.follows = "cardano-node/flake-compat";
    };
    cardano-wallet = {
      url = "github:cardano-foundation/cardano-wallet/v2026-07-23";
      inputs = {
        cardano-node-runtime.follows = "cardano-node";
      };
    };
    # applications
    emacs.url = "github:nix-community/emacs-overlay";
    niri.url = "github:epireyn/niri-flake";
    llama-nix-bin.url = "github:LoricAndre/llama-nix-bin";
    opencode.url = "github:anomalyco/opencode/v2.5.1";
  };

  outputs = { self, nixos, home-manager, ... }@inputs: let
    opencode-overlay = final: _prev: let
      system = final.stdenv.hostPlatform.system;
      upstream = inputs.opencode.packages.${system}.opencode;
    in {
      opencode = if system == "x86_64-linux" then upstream.override {
        # The v2.5.1 dependency hash doesn't match on x86_64-linux.
        node_modules = upstream.node_modules.override {
          hash = "sha256-DnYqeOBQPbAoC2X6xAHTzvKLSrX3ns3y6Asi9fpJAu8=";
        };
      } else upstream;
    };
    unstable-overlay = (final: prev: {
      unstable = import inputs.nixpkgs-unstable {
        system = prev.stdenv.hostPlatform.system;
        config.allowUnfree = true;
        config.cudaSupport = true;
      };
    });
    cardanoModules = [
      inputs.cardano-node.nixosModules.cardano-node
      inputs.cardano-node.nixosModules.cardano-submit-api
      inputs.cardano-node.nixosModules.cardano-tracer
      inputs.cardano-db-sync.nixosModules.cardano-db-sync
      inputs.cardano-wallet.nixosModules.cardano-wallet
      ({ pkgs, ... }: let
        system = pkgs.stdenv.hostPlatform.system;
      in {
        services.cardano-node.cardanoNodePackages =
          inputs.cardano-node.legacyPackages.${system}.cardanoNodePackages;
        services.cardano-wallet.package =
          inputs.cardano-wallet.legacyPackages.${system}
            .hsPkgs.cardano-wallet-application.components.exes.cardano-wallet;
      })
    ];
  in {
      packages.x86_64-linux.degenview =
        nixos.legacyPackages.x86_64-linux.callPackage ./pkgs/degenview { };

      devShells.x86_64-linux.default =
        let
          pkgs = nixos.legacyPackages.x86_64-linux;
        in
        pkgs.mkShell {
          packages = with pkgs; [
            nixd
            statix
            deadnix
          ];
        };

      nixosConfigurations = {
        agent-sandbox = nixos.lib.nixosSystem {
          modules = [
            ./nixos/ai/agent-sandbox/guest.nix
            ./nixos/ai/agent-sandbox/launcher.nix
            {
              nixpkgs.overlays = [ opencode-overlay ];
              programs.git.config.user = {
                inherit (self.homeConfigurations.viv.config.programs.git.settings.user) name email;
              };
            }
          ];
        };
        schildpad = nixos.lib.nixosSystem {
          modules = [
            ./nixos/hosts/schildpad.nix
          ];
        };
        loderunner = nixos.lib.nixosSystem {
          system = "x86_64-linux";
          modules = cardanoModules ++ [
            inputs.disko.nixosModules.disko
            ./nixos/blockchains/cardano.nix
            ./nixos/hosts/loderunner.nix
          ];
        };
        hivemind = nixos.lib.nixosSystem {
          modules = cardanoModules ++ [
            inputs.bitconix.nixosModules.default
            inputs.ethereum-nix.nixosModules.erigon
            ./nixos/blockchains
            ./nixos/ai
            (import ./nixos/ai/agent-sandbox {
              vm = self.nixosConfigurations.agent-sandbox.config.system.build.vm;
            })
            ./nixos/hosts/hivemind.nix
             {
               services.llama-cpp.package = inputs.llama-nix-bin.packages.x86_64-linux.master-cuda;
              nixpkgs = {
                config = {
                  cudaSupport = true;
                };
                overlays = [
                  inputs.ethereum-nix.overlays.default
                  unstable-overlay
                ];
              };
            }
          ];
        };
      };
      
      homeConfigurations = {
        viv = let
          system = "x86_64-linux";
          pkgs = nixos.legacyPackages.${system};
        in home-manager.lib.homeManagerConfiguration {
          inherit pkgs;
          
          modules = [
            inputs.niri.homeModules.niri
            ./home
            {
              nixpkgs = {
                config = {
                  allowUnfree = true;
                  cudaSupport = true;
                };
                overlays = [
                  inputs.emacs.overlays.emacs
                  inputs.emacs.overlays.package
                  inputs.niri.overlays.niri
                  opencode-overlay
                  unstable-overlay
                ];
              };
            }
          ];
        };
      };
    };
}
