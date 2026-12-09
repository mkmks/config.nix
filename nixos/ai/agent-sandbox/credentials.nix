# Credentials the sandbox can use through hivemind, plus SSH login keys.
# This file contains paths, auth modes, and public keys only. Network and
# tool access is set in policy.nix; private keys and tokens are provisioned
# on the host.
{
  # Relative to XDG_STATE_HOME (normally ~/.local/state).
  stateDirectory = "agent-sandbox";

  # Loaded at VM startup, or by `agent-sandbox ssh-add` to unlock manually.
  # The VM can request signatures only.
  githubSsh = {
    identityFile = ".ssh/agent-sandbox-github"; # Relative to the host user's home.
    knownHosts = builtins.toFile "github-known-hosts" ''
      github.com ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAIOMqqnkVzrm0SdG6UOoqKLsabgH5C9okWi0dh2l9GKJl
    '';
    destination = "git@github.com";
  };

  # GitHub MCP uses the host user's active gh login for this host.
  # Repository access follows that login; the MCP tool allowlist is in policy.nix.
  githubApi.host = "github.com";

  # How Shunt authenticates to the providers in policy.nix.
  # Paths are relative to stateDirectory; key files hold one bare token.
  shuntAuth = {
    abliteration = {
      auth = "api_key";
      apiKey = {
        env = "ABLIT_KEY";
        file = "abliteration.key";
      };
    };
    # Codex OAuth, set by `agent-sandbox login-openai` and read by Shunt.
    codex = rec {
      auth = "chatgpt_oauth";
      directory = "codex";
      authFile = "${directory}/auth.json";
    };
  };

  # Public keys allowed to log in as agent over the host's SSH forward.
  guestSsh.authorizedKeys = [
    "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAIK0tapR+Dagn7C6mE/w7qcbyoGTQxKgG6kGAxWoFrmf0 nf@mkmks.org"
  ];
}
