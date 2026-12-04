{ pkgs, ... }:

{
  imports = [
    ./workstation.nix
  ];
  
  environment.systemPackages = with pkgs; [
    acpi
    brightnessctl
    iw
    lm_sensors
    powertop
  ];
  
  networking = {
    wireless.iwd.enable = true;
    
    networkmanager = {
      enable = true;
      wifi.backend = "iwd";
    };
  };
  
  powerManagement.powertop.enable = true;
  
  services = {
    # brightnessctl ships 90-brightnessctl.rules, which grants the video
    # group write access to /sys/class/backlight (same as the old
    # programs.light module did).
    udev.packages = [ pkgs.brightnessctl ];
    throttled.enable = true;
    tlp = {
      enable = pkgs.lib.mkDefault true;
      settings = {
        START_CHARGE_THRESH_BAT0 = 75;
        STOP_CHARGE_THRESH_BAT0 = 80;
        CPU_SCALING_GOVERNOR_ON_BAT = "powersave";
        ENERGY_PERF_POLICY_ON_BAT = "powersave";
      };
    };
  };
}
