{ pkgs, ... }:

let
  inherit (import ./policy.nix) sshAgent;
in
{
  systemd.user.services.agent-sandbox = {
    wants = [ "${sshAgent.name}.service" ];
    after = [ "${sshAgent.name}.service" ];
  };

  systemd.user.services.${sshAgent.name} = {
    description = "Dedicated SSH agent for the sandbox";
    wantedBy = [ "default.target" ];
    unitConfig.ConditionUser = "!@system";
    serviceConfig = {
      Type = "exec";
      RuntimeDirectory = sshAgent.name;
      RuntimeDirectoryMode = "0700";
      ExecStart = ''${pkgs.openssh}/bin/ssh-agent -D -P "" -a %t/${sshAgent.socket}'';
      SuccessExitStatus = 2;
    };
  };
}
