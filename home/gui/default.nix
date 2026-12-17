{config, pkgs, ...}:

{
  imports = [
    ./wayland.nix
  ];
  
  home = {  
    packages = with pkgs; [
      android-file-transfer
      slack
      unstable.telegram-desktop
      
      dconf-editor
      seahorse
      
      papers
      gnome-maps
      gthumb
      loupe
      nautilus

      ledger-live-desktop
      trezor-suite
      unstable.sparrow # btc
      feather # xmr
      (symlinkJoin {
        name = "degenview-intel";
        paths = [ (callPackage ../../pkgs/degenview { }) ];
        nativeBuildInputs = [ makeWrapper ];
        postBuild = ''
          wrapProgram "$out/bin/degenview" \
            --set WGPU_BACKEND vulkan \
            --set VK_DRIVER_FILES /run/opengl-driver/share/vulkan/icd.d/intel_icd.x86_64.json
        '';
      })
      (unstable.eigenwallet.overrideAttrs (old: {
        buildInputs = (old.buildInputs or []) ++ [ unstable.sqlite ];
        # This release's libgit2-sys needs libgit2 1.8, not the current system version.
        preBuild = ''
          export LIBGIT2_NO_VENDOR=0
        '' + (old.preBuild or "");
      }))
    ];
  };  
  
  programs = {
    brave = {
      enable = true;
      package = (pkgs.brave.override {
        commandLineArgs = [
          "--enable-features=AcceleratedVideoEncoder"
          "--ignore-gpu-blocklist"
          "--enable-zero-copy"
        ];
      });
      extensions = [
        { id = "nngceckbapebfimnlniiiahkandclblb"; } # bitwarden
        { id = "dbepggeogbaibhgnhhndojpepiihcmeb"; } # vimium
        { id = "eimadpbcbfnmbkopoojfekhnkhdbieeh"; } # dark reader
        { id = "nibjojkomfdiaoajekhjakgkdhaomnch"; } # ipfs companion
        { id = "acmacodkjbdgmoleebolmdjonilkdbch"; } # rabby
        { id = "gafhhkghbfjjkeiendhlofajokpaflmk"; } # lace
        { id = "kmhcihpebfmpgmihbkipmjlmmioameka"; } # eternl
      ];
    };    

    foliate.enable = true;
    libreoffice.enable = true;
    
    mpv = {
      enable = true;
      config = {
        gpu-context = "wayland";
        hwdec = "vaapi";
        vo = "gpu-next";
      };
    };    
  };

  services = {
    blueman-applet.enable = true;
    gnome-keyring.enable = true;
    network-manager-applet.enable = true;
  };

  xdg = {
    enable = true;
    mime.enable = true;
    mimeApps = {
      enable = true;
      defaultApplications = {
        "application/pdf" = [ "org.gnome.Papers.desktop" ];
        "application/epub+zip" = [ "com.github.johnfactotum.Foliate.desktop" ];
        "image/gif" = [ "org.gnome.Loupe.desktop" ];
        "image/jpeg" = [ "org.gnome.Loupe.desktop" ];
        "image/png" = [ "org.gnome.Loupe.desktop" ];
        "image/vnd.djvu" = [ "org.gnome.Papers.desktop" ];
        "text/plain" = [ "emacsclient.desktop" ];
        "text/html" = [ "brave.desktop" ];
        "x-scheme-handler/http" = [ "brave.desktop" ];
        "x-scheme-handler/https" = [ "brave.desktop" ];
        "x-scheme-handler/chrome" = [ "brave.desktop" ];
        "x-scheme-handler/webcal" = [ "brave.desktop" ];        
      };
    };
    userDirs = {
      enable = true;
      setSessionVariables = false;
    };
  };
  
}
