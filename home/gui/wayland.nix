{config, lib, pkgs, ...}:

let
  term-font-family = "JetBrains Mono";
  term-font-size = 9;
  term-font = "${term-font-family} ${toString term-font-size}";
  cmd_lock = "${pkgs.swaylock}/bin/swaylock -f";
  cmd_display = status: "${pkgs.niri}/bin/niri msg action power-${status}-monitors";
  terminal-apps = [ "btop" "nvtop" "wiremix" ];
  start-terminal-apps = pkgs.writeShellApplication {
    name = "start-terminal-apps";
    runtimeInputs = [
      config.programs.niri.package
      config.programs.foot.package
      config.programs.btop.package
      pkgs.nvtopPackages.full
      pkgs.wiremix
      pkgs.jq
      pkgs.coreutils
    ];
    text = ''
      focused=$(niri msg --json focused-window | jq -r '.id // empty')
      for app in ${lib.escapeShellArgs terminal-apps}; do
        footclient --no-wait --client-environment --app-id "startup-terminal-$app" --title "$app" "$app"
      done

      # Wait for the windows to map, but still group survivors if an app exits.
      for ((attempt = 0; attempt < 100; attempt++)); do
        windows=$(niri msg --json windows | jq '[.[] | select(.app_id // "" | startswith("startup-terminal-"))]')
        if [ "$(jq 'length' <<< "$windows")" -eq ${toString (builtins.length terminal-apps)} ]; then
          break
        fi
        sleep 0.1
      done

      mapfile -t ids < <(jq -r 'sort_by(.id) | .[].id' <<< "$windows")
      first=true
      for id in "''${ids[@]}"; do
        niri msg action focus-window --id "$id"
        niri msg action move-column-to-first
        if [ "$first" = true ]; then
          niri msg action set-column-display tabbed
          first=false
        else
          # The new column is now immediately left of the existing tab stack.
          niri msg action consume-or-expel-window-right
        fi
      done

      if [ -n "$focused" ]; then
        niri msg action focus-window --id "$focused" || true
      fi
    '';
  };
  power-menu = pkgs.writeShellApplication {
    name = "power-menu";
    runtimeInputs = [
      config.programs.niri.package
      pkgs.rofi
      pkgs.systemd
    ];
    text = ''
      choice=$(printf 'Suspend\nTurn off screens\n' | rofi -dmenu -i -p "power")
      case "$choice" in
        "Suspend") systemctl suspend ;;
        "Turn off screens") niri msg action power-off-monitors ;;
      esac
    '';
  };
in
{
  dconf.settings = {
    "org/gnome/desktop/interface" = {
      color-scheme = "prefer-dark";
      gtk-key-theme = "Emacs";
    };
  };
  
  fonts.fontconfig.enable = true;

  systemd.user = {
    sockets.foot = {
      Unit = {
        Description = "Foot terminal server socket";
        PartOf = [ "graphical-session.target" ];
        Before = [ "graphical-session-pre.target" ];
      };
      Socket = {
        ListenStream = "%t/foot.sock";
        SocketMode = "0600";
        RemoveOnStop = true;
      };
      # Listen before niri runs its spawn-at-startup commands.
      Install.WantedBy = [ "graphical-session-pre.target" ];
    };

    services.foot = {
      Unit = {
        Description = "Foot terminal server";
        Requires = [ "foot.socket" ];
        After = [ "graphical-session.target" ];
        PartOf = [ "graphical-session.target" ];
        ConditionEnvironment = "WAYLAND_DISPLAY";
      };
      Service = {
        ExecStart = "${config.programs.foot.package}/bin/foot --server=3";
        Restart = "on-failure";
        OOMPolicy = "continue";
      };
    };
  };
  
  gtk = {
    enable = true;
    font = {
      name = "Dejavu Sans";
      size = 9;
      package = pkgs.dejavu_fonts;
    };
    iconTheme = {
      name = "Adwaita";
      package = pkgs.adwaita-icon-theme;
    };
    theme = {
      name = "Adwaita";
      package = pkgs.gnome-themes-extra;
    };
    gtk2.extraConfig = "gtk-key-theme-name = \"Emacs\"";
    gtk3.extraConfig = {
      gtk-application-prefer-dark-theme = true;
      gtk-key-theme-name = "Emacs";
    };
    gtk4 = {
      extraConfig = {
        gtk-application-prefer-dark-theme = true;
        gtk-key-theme-name = "Emacs";
      };
      theme = null;
    };
  };

  home = {
    packages = with pkgs; [
      waypipe
      xwayland-satellite
      
      # fonts
      cm_unicode
      corefonts
      font-awesome
      jetbrains-mono
      lmodern
      kochi-substitute
      wqy_zenhei
    ];
  };
  
  programs = {
    foot = {
      enable = true;
      server.enable = false;
      settings = {
        main = {
          font = "${term-font-family}:size=${toString term-font-size}";
        };
      };
    };

    ghostty = {
      enable = true;
      enableFishIntegration = true;
      package = pkgs.unstable.ghostty;
      settings = {
        font-family = "${term-font-family}";
        font-size = term-font-size;
        cursor-style = "block";
        cursor-style-blink = false;
        shell-integration-features = "no-cursor,title";
        theme = "Builtin Dark";
        link-url = true;
        gtk-single-instance = true;
        linux-cgroup = "single-instance";
      };
    };
    
    niri = {
      enable = true;
      package = pkgs.niri-unstable;
      settings = {
        animations.enable = false;
        gestures.hot-corners = {
          top-left = false;
          top-right = false;
          bottom-left = false;
          bottom-right = false;
        };
        hotkey-overlay.skip-at-startup = true;
        prefer-no-csd = true;
        cursor.theme = "Adwaita";
        environment = {
#          SDL_VIDEODRIVER = "wayland";
          # needs qt5.qtwayland in systemPackages
          QT_QPA_PLATFORM = "wayland";
          QT_WAYLAND_DISABLE_WINDOWDECORATION = "1";
          _JAVA_AWT_WM_NONREPARENTING = "1";
        };
        spawn-at-startup = [
          { command = [ "nvidia-settings" "--load-config-only" ]; }
          { command = [ "slack" ]; }
          { command = [ "Telegram" ]; }
          { command = [ "degenview" ]; }
          { command = [ "${start-terminal-apps}/bin/start-terminal-apps" ]; }
        ];
        input = {
          keyboard.xkb = {
            layout = "us,ru";
            variant = "colemak,";
            options = "grp:shifts_toggle,lv3:ralt_switch_multikey,compose:prsc,caps:ctrl_modifier";
          };
          mouse = {
            accel-profile = "adaptive";
            accel-speed = 0.5;
          };
          touchpad = {
            dwt = true;
            dwtp = true;
            natural-scroll = true;
            accel-profile = "adaptive";
            scroll-method = "two-finger";
          };
          trackball = {
            natural-scroll = true;
          };
          trackpoint = {
            natural-scroll = true;
            accel-profile = "flat";
          };
          focus-follows-mouse = {
            enable = true;
            max-scroll-amount = "0%";
          };
        };
        layout = {
          always-center-single-column = true;
          gaps = 4;
          tab-indicator.place-within-column = true;
          default-column-width.fixed = 640;
          preset-column-widths = [
            { proportion = 1. / 4.; }
            { proportion = 1. / 3.; }
            { proportion = 1. / 2.; }
            { proportion = 2. / 3.; }
            { proportion = 1. ; }
          ];
          preset-window-heights = [
            { proportion = 1. / 4.; }
            { proportion = 1. / 3.; }
            { proportion = 1. / 2.; }
            { proportion = 2. / 3.; }
            { proportion = 1. ; }
          ];
        };
        binds = with config.lib.niri.actions; let
          left  = "a";
          down  = "r";
          up    = "s";
          right = "t";
          home  = "q";
          pgdn  = "w";
          pgup  = "f";
          end   = "p";
          input-volume = spawn "swayosd-client" "--input-volume";
          output-volume = spawn "swayosd-client" "--output-volume";
          pctl = spawn "swayosd-client" "--playerctl";
        in {
          "XF86MonBrightnessDown".action = spawn "brightnessctl" "set" "5%-";
          "XF86MonBrightnessUp".action = spawn "brightnessctl" "set" "+5%";
          "Mod+multi_key".action.switch-layout = "next";
                    
          # media
          "XF86AudioMute".action                   = output-volume "mute-toggle";
          "XF86AudioMute".allow-when-locked        = true;
          "XF86AudioMicMute".action                = input-volume "mute-toggle";
          "XF86AudioMicMute".allow-when-locked     = true;
          "XF86AudioRecord".action                 = input-volume "mute-toggle";
          "XF86AudioRecord".allow-when-locked      = true;
          "XF86AudioPlay".action                   = pctl "play-pause";
          "XF86AudioPlay".allow-when-locked        = true;
          "Mod+j".action                           = pctl "play-pause";
          "Mod+j".allow-when-locked                = true;
          "XF86AudioRaiseVolume".action            = output-volume "raise";
          "XF86AudioRaiseVolume".allow-when-locked = true;
          "Mod+h".action                           = output-volume "raise";
          "Mod+h".allow-when-locked                = true;
          "XF86AudioLowerVolume".action            = output-volume "lower";
          "XF86AudioLowerVolume".allow-when-locked = true;
          "Mod+k".action                           = output-volume "lower";
          "Mod+k".allow-when-locked                = true;
          "XF86AudioPrev".action                   = pctl "previous";
          "XF86AudioPrev".allow-when-locked        = true;
          "Mod+Ctrl+h".action                      = pctl "previous";
          "Mod+Ctrl+h".allow-when-locked           = true;
          "XF86AudioNext".action                   = pctl "next";
          "XF86AudioNext".allow-when-locked        = true;
          "Mod+Ctrl+k".action                      = pctl "next";
          "Mod+Ctrl+k".allow-when-locked           = true;
          # launchers
          "Mod+z".action = spawn (lib.strings.splitString " " cmd_lock);
          "Mod+x".action = spawn "rofi" "-show" "run";
          "Mod+c".action = spawn "emacsclient" "-cn";
          "Mod+v".action.screenshot = { show-pointer =  false; };
          "Mod+b".action = spawn "rofi" "-show" "window";
          "Mod+Ctrl+z".action = spawn "${power-menu}/bin/power-menu";
          "Mod+Ctrl+c".action = close-window;
          # layouts
          "Mod+escape".action = open-overview;
          "Mod+tab".action       = toggle-column-tabbed-display;
          "Mod+backspace".action = toggle-window-floating;
          "Mod+return".action    = fullscreen-window;          

          # windows/columns
          ## focus
          "Mod+${left}".action  = focus-column-or-monitor-left;
          "Mod+${down}".action  = focus-window-or-monitor-down;
          "Mod+${up}".action    = focus-window-or-monitor-up;
          "Mod+${right}".action = focus-column-or-monitor-right;
          
          ## move
          "Mod+Ctrl+${left}".action  = move-column-left-or-to-monitor-left;
          "Mod+Ctrl+${down}".action  = move-window-down;
          "Mod+Ctrl+${up}".action    = move-window-up;
          "Mod+Ctrl+${right}".action = move-column-right-or-to-monitor-right;
          "Mod+Ctrl+left".action  = consume-or-expel-window-left;
          "Mod+Ctrl+down".action  = move-workspace-down;
          "Mod+Ctrl+up".action    = move-workspace-up;
          "Mod+Ctrl+right".action = consume-or-expel-window-right;
          ## resize
          "Mod+left".action  = switch-preset-column-width-back;
          "Mod+down".action  = switch-preset-window-height-back;
          "Mod+up".action    = switch-preset-window-height;
          "Mod+right".action = switch-preset-column-width;

          # workspaces
          ## focus
          "Mod+1".action.focus-workspace = 1;
          "Mod+2".action.focus-workspace = 2;
          "Mod+3".action.focus-workspace = 3;
          "Mod+4".action.focus-workspace = 4;
          "Mod+5".action.focus-workspace = 5;
          "Mod+6".action.focus-workspace = 6;
          "Mod+7".action.focus-workspace = 7;
          "Mod+8".action.focus-workspace = 8;
          "Mod+9".action.focus-workspace = 9;
          "Mod+0".action.focus-workspace = 10;
          ## move columns
          "Mod+Ctrl+1".action.move-column-to-workspace = 1;
          "Mod+Ctrl+2".action.move-column-to-workspace = 2;
          "Mod+Ctrl+3".action.move-column-to-workspace = 3;
          "Mod+Ctrl+4".action.move-column-to-workspace = 4;
          "Mod+Ctrl+5".action.move-column-to-workspace = 5;
          "Mod+Ctrl+6".action.move-column-to-workspace = 6;
          "Mod+Ctrl+7".action.move-column-to-workspace = 7;
          "Mod+Ctrl+8".action.move-column-to-workspace = 8;
          "Mod+Ctrl+9".action.move-column-to-workspace = 9;
          "Mod+Ctrl+0".action.move-column-to-workspace = 10;

          # monitors
          ## focus
          "Mod+${home}".action = focus-monitor-left;
          "Mod+${pgdn}".action = focus-monitor-down;
          "Mod+${pgup}".action = focus-monitor-up;
          "Mod+${end}".action  = focus-monitor-right;          
          ## move columns
          "Mod+Ctrl+${home}".action = move-column-to-monitor-left;
          "Mod+Ctrl+${pgdn}".action = move-column-to-monitor-down;
          "Mod+Ctrl+${pgup}".action = move-column-to-monitor-up;
          "Mod+Ctrl+${end}".action  = move-column-to-monitor-right;
        };
        layer-rules = [
          {
            matches = [ { namespace = "^notifications$"; } ];
            block-out-from = "screencast";
          }
        ];
        window-rules = [
          {
            matches = [ { app-id = "^startup-terminal-"; } ];
            open-on-workspace = "1";
            open-floating = false;
            open-focused = false;
            default-column-display = "tabbed";
          }
          {
            matches = [
              { app-id = "^Slack$"; }
              { app-id = "^org.telegram.desktop$"; }
            ];
            block-out-from = "screencast";
          }
          {
            matches = [
              { app-id = "^frame$"; }
            ];
            open-floating = false;
          }
          {
            matches = [
              { app-id = "^footclient$"; }
            ];
            default-column-display = "tabbed";
          }
        ];
      };
    };

    rofi = {
      enable = true;
      settings = {
        font = term-font;
        location = 2; # Top
        terminal = "${pkgs.ghostty}/bin/ghostty";
      };
      theme = "android_notification";
    };

    swaylock = {
      enable = true;
      settings = {
        color = "ff0000";
      };
    };
    
    waybar = {
      enable = true;
      systemd.enable = true;
      settings = {
        mainBar = {
          height = 10;
          spacing = 0;
          layer = "top";
          modules-left = [
            "niri/workspaces"
          ];
          modules-center = [
            "niri/window"
          ];
          modules-right = [
            "tray"
            "niri/language"
            "clock"
          ];
          "niri/workspaces" = {
            current-only = true;
          };
          "niri/language" = {
            format = "{short}";
          };
          "clock" = {
            format = "{:L%a %b %d %R}";
          };
        };
      };
      style = ''
* {
  border: none;
  border-radius: 0;
  font-family: Jetbrains Mono, FontAwesome;
  font-size: 12;
  min-height: 0;
  padding: 0;
}

#window, #workspaces {
    background: #285577;
    border: 1px solid #4c7899;
    color: #ffffff;
    padding: 1px;
}

#workspaces button {
    min-width: 0;
    min-height: 0;
    padding: 0 4px;
}

#clock, #language {
    background: #222222;
    border: 1px solid #555555;
    padding: 0 2px;
}
      '';
    };
  };

  # Only start batsignal where a real battery exists.  On this desktop
  # /sys/class/power_supply holds only pseudo-batteries (e.g. the
  # Logitech HID++ dongle of the wireless mouse), which batsignal
  # exits with an error on, leaving a failed unit behind.
  systemd.user.services.batsignal.Unit.ConditionPathExistsGlob =
    "/sys/class/power_supply/BAT*";

  services = {
    batsignal.enable = true;
    
    gammastep = {
      enable = true;
      latitude = "48.8566";
      longitude = "2.3522";
      provider = "manual";
    };

    kanshi = {
      enable = true;
      systemdTarget = "graphical-session.target";
      settings = [
        {
          profile.name = "on-the-go";
          profile.outputs = [
            {
              criteria = "eDP-1";
              status = "enable";
              scale = 2.0;
            }
          ];
        }
        {
          profile.name = "home-office";
          profile.outputs = [
            {
              criteria = "Lenovo Group Limited T32p-30 V30AKM70";
              position = "0,0";
              scale = 2.0;
            }
            {
              criteria = "eDP-1";
              position = "0,1440";
              status = "disable";
            }            
          ];
        }
        {
          profile.name = "desktop";
          profile.outputs = [
            {
              criteria = "Lenovo Group Limited P32UD-40 VNACGZ12";
              mode = "3840x2160@119.880";
              position = "0,0";
              scale = 1.5;
              adaptiveSync = true;
            }
            {
              criteria = "Lenovo Group Limited T32p-30 V30AKM70";
              position = "2560,0";
              scale = 1.5;
#              transform = "270";
            }

          ];
        }        
      ];
    };

    mako = {
      enable = true;
      settings = {
        font = "${term-font}";
        default-timeout = 5000;       
      };
    };
    
    swayidle = {
      enable = true;
      events.before-sleep = cmd_lock;
      timeouts = [
        {
          timeout = 300;
          command = cmd_lock;
        }
        {
          timeout = 600;
          command = cmd_display "off";
          resumeCommand = cmd_display "on";
        }
      ];
    };

    swayosd.enable = true;
  };
}
