{pkgs, ...}:

{
  programs.emacs = {
    enable = true;
    #package = pkgs.emacs-unstable-pgtk;
    package = pkgs.emacs-igc-pgtk;
    extraPackages = e: with e; [
      catppuccin-theme
      vs-dark-theme
      vs-light-theme
	    diminish
	    bind-key
      which-key      
	    pretty-mode
      rg
      ellama
      evil
      ivy
      ivy-posframe
      ivy-xref
      counsel
      counsel-at-point
      counsel-fd
      counsel-projectile
      gptel
      gptel-agent
      swiper
      posframe
      exec-path-from-shell
      frames-only-mode
      treesit-grammars.with-all-grammars
      treesit-auto
      # apps
      eat
      ghostel
      nov
      pdf-tools
      mpdel
#      slack
      smudge
      melpaStablePackages.telega
      restclient
      vterm
      multi-vterm
    ];
  };

  services.emacs = {
    enable = true;
    defaultEditor = true;
    startWithUserSession = "graphical";
  };
}
