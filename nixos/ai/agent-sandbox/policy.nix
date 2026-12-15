# Network access through the sandbox's restricted QEMU network.
# Host-side allowlist changes do not require changing the guest's DNS.
rec {
  guestAddress = "10.0.2.100";
  hostLoopback = "127.0.0.1";

  sshLogin = {
    host = { address = hostLoopback; port = 2222; };
    guestPort = 22;
  };

  localModel = {
    guestPort = 8080;
    host = { address = hostLoopback; port = 48080; };
    methods = [ "POST" ];
    paths = [ "/v1/chat/completions" ];
  };

  dependencies = {
    guestPort = 8081;
    host = { address = hostLoopback; port = 48081; };

    # End-to-end TLS: this controls destinations, not paths or methods.
    https = {
      port = 443;
      hosts = [
        "github.com"
        "api.github.com"
        "codeload.github.com"
        "lfs.github.com"
        "github-cloud.githubusercontent.com"
        "static.rust-lang.org"
        "index.crates.io"
        "static.crates.io"
        "nvd.nist.gov"
      ];
      denyIPv4 = [
        "0.0.0.0/8" "10.0.0.0/8" "100.64.0.0/10" "127.0.0.0/8"
        "169.254.0.0/16" "172.16.0.0/12" "192.168.0.0/16" "224.0.0.0/3"
      ];
      denyIPv6 = [ "::/128" "::1/128" "fc00::/7" "fe80::/10" "ff00::/8" ];
    };

    cache = {
      upstream = "cache.nixos.org";
      methods = [ "GET" "HEAD" ];
      paths = [ "/nix-cache-info" "/*.narinfo" "/nar/*" ];
    };
  };

  sshAgent = rec {
    name = "agent-sandbox-ssh-agent";
    socket = "${name}/agent.sock";
  };

  githubSsh = {
    guestPort = 8082;
    host = { address = "ssh.github.com"; port = 443; };
    signerPort = 8083; # The signing relay only serves GitHub sessions.
  };

  githubMcp = {
    guestPort = 8085;
    socketName = "agent-sandbox-github-mcp.sock";
    # issues_granular splits issue_write into per-field tools such as
    # update_issue_labels.
    features = [ "issues_granular" ];
    # The host exposes only these tools. The values control OpenCode prompts.
    tools = {
      actions_get = "allow";
      actions_list = "allow";
      actions_run_trigger = "allow";
      create_pull_request = "allow";
      get_job_logs = "allow";
      issue_read = "allow";
      list_issues = "allow";
      list_pull_requests = "allow";
      pull_request_read = "allow";
      search_issues = "allow";
      update_issue_labels = "allow";
      update_pull_request = "allow";
    };
  };

  research = {
    guestPort = 8084;
    host = { address = hostLoopback; port = 48084; };
    searchPort = 48085;
    mcpPort = 48088;
    searchEngines = [ "brave" "bing" "google" "wikipedia" ];
    # mcp-searxng can read public HTTP(S) URLs over IPv4, including on
    # nonstandard web ports. It checks destinations and redirects.
  };

  shunt = {
    guestPort = 8086;
    hostPort = 48087;
    methods = [ "POST" ];
    paths = [ "/v1/messages" ];
  };

  # Host-side model endpoints reachable through Shunt.
  # Authentication for each provider is in credentials.nix.
  modelProviders = {
    abliteration = {
      kind = "anthropic";
      baseUrl = "https://api.abliteration.ai";
    };
    codex = {
      kind = "responses";
      baseUrl = "https://chatgpt.com/backend-api";
    };
  };

  # OpenCode permissions are separate from the network grants above.
  opencode = {
    websearch = false;
    permissions = [
      { action = "research_*"; resource = "*"; effect = "deny"; }
      { action = "research_searxng_web_search"; resource = "*"; effect = "allow"; }
      { action = "research_web_url_read"; resource = "*"; effect = "allow"; }
      { action = "webfetch"; resource = "*"; effect = "deny"; }
      { action = "github_*"; resource = "*"; effect = "deny"; }
    ] ++ map (tool: {
      action = "github_${tool}";
      resource = "*";
      effect = githubMcp.tools.${tool};
    }) (builtins.attrNames githubMcp.tools);
  };
}
