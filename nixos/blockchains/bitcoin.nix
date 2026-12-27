{ config, ... }:

{
  networking.firewall = {
    allowedTCPPorts = [
      50001 # electrum/fulcrum
      60845 # mempool
    ];
  };
  
  nix-bitcoin = {
    generateSecrets = true;
    onionServices = {
      bitcoind = {
        enable = true;
        public = true;
      };
    };
  };

  services = {
    bitcoind = {
      enable = true;
      listen = true;
      tor = {
        proxy = true;
        enforce = true;
      };
      extraConfig = ''
        onlynet=onion
      '';
    };
    fulcrum = {
      enable = true;
      address = "0.0.0.0";
    };
    mempool = {
      enable = true;
      electrumServer = "fulcrum";
      # Backport of mempool/mempool#6823 (fixed upstream in PR #6823, but not
      # present in any release yet: verified absent in the v3.3.2 and v3.3.3
      # tags). With Redis disabled (the default here) the RBF cache event queue
      # is never drained and grows without bound, inflating heap size and GC
      # pressure. The patch only adds the upstream `queueCacheEvent` guard.
      package = config.nix-bitcoin.pkgs.mempool-backend.overrideAttrs (old: {
        patches = (old.patches or []) ++ [
          ../../pkgs/mempool/0004-only-queue-rbf-cache-events-when-redis-enabled.patch
        ];
      });
      # Poll bitcoind's mempool every 10s instead of the 2s default. Both CPU
      # consumers -- the full-mempool read/diff (MainThread) and the rust-gbt
      # block-template pass (tokio threads) -- run once per update cycle, so a
      # longer interval cuts average CPU roughly proportionally on this large
      # churning mempool. Trade-off: fee estimates and the mempool view update
      # every 10s instead of 2s. (During the hourly mining-indexer burst the
      # backend already backs this off 10x on its own; see index.js pollRate.)
      settings.MEMPOOL.POLL_RATE_MS = 10000;
      frontend.address = "0.0.0.0";
      tor = {
        proxy = true;
        enforce = true;        
      };
    };
  };

  # dependencies
  services = {
    # needed for mempool
    mysql.settings.mysqld.bind-address = "127.0.0.1";
  };

  users.users.viv = {
    extraGroups = [
      "bitcoin"
    ];
  };
}
