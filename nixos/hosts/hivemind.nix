{ lib, ... }:

{
  imports = [
    ../desktop.nix
  ];

  networking.hostName = "hivemind";
  nixpkgs.hostPlatform = lib.mkDefault "x86_64-linux";
  nixpkgs.config.cudaSupport = true;
  nix.settings = {
    substituters = [ "https://llama-nix-bin.cachix.org" ];
    trusted-public-keys = [ "llama-nix-bin.cachix.org-1:FbrkA2/RiLOndFgV+MUyS5Cd9vpB4Df0W0CGeZi2ewU=" ];
  };
  system.stateVersion = "25.11";


  boot = {
    # Allow PCI bridge windows to grow so the secondary NVIDIA GPU gets BAR space.
    kernelParams = [ "pci=realloc=on" ];
    initrd = {
      availableKernelModules = [ "nvme" "xhci_pci" "ahci" "usbhid" "usb_storage" "sd_mod" ];
      luks.devices = {
        "nixos-rootfs".device = "/dev/disk/by-uuid/27eace65-e9e4-4e26-bd67-1666079bfbe3";
        "nixos-varlib".device = "/dev/disk/by-uuid/35b77669-dd1c-425d-a6cc-2f7b477c1b03";
      };
    };
  };
  
  fileSystems = {
    "/" =
      { device = "/dev/disk/by-uuid/a85e4148-655f-451e-a6df-a91585f11cde";
        fsType = "ext4";
      };

    "/boot" =
      { device = "/dev/disk/by-uuid/5323-7111";
        fsType = "vfat";
        options = [ "fmask=0077" "dmask=0077" ];
      };
    "/var/lib" = {
      device = "/dev/disk/by-uuid/49d57d03-13ce-4d7e-bb54-132bae6c499d";
      fsType = "ext4";
    };
  };


  hardware = {
    cpu.intel.updateMicrocode = true;
    enableRedistributableFirmware = true;
    nvidia = {
      modesetting.enable = true;
      powerManagement = {
        enable = true;
        finegrained = false;
      };
      open = true;
      nvidiaSettings = true;
      prime = {
        intelBusId = "PCI:0:2:0";
        nvidiaBusId = "PCI:2:0:0";
        offload = {
          enable = true;
          enableOffloadCmd = true;
        };
      };
    };
  };

  networking.interfaces."enp128s31f6".useDHCP = true;
  powerManagement.cpuFreqGovernor = "performance";
  services.xserver.videoDrivers = [ "nvidia" ];
}
