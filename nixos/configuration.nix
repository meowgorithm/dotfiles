# Edit this configuration file to define what should be installed on
# your system. Help is available in the configuration.nix(5) man page, on
# https://search.nixos.org/options and in the NixOS manual (`nixos-help`).
{
  config,
  lib,
  pkgs,
  hostname,
  inputs,
  ...
}: let
  mainUser = "christian";
  isStrixHalo = hostname == "baobao";
in {
  imports = [
    inputs.noctalia.nixosModules.default
    inputs.umbriel.nixosModules.default
    inputs.noctalia-greeter.nixosModules.default
    inputs.luciole.nixosModules.default
    inputs.xremap.nixosModules.default
    ./modules/1password/default.nix
    ./modules/gmail/default.nix
    ./modules/linear/default.nix
    ./modules/twitter/default.nix
    ./modules/voxtype/default.nix
    ./modules/yubikey.nix
  ];

  # Binary caches for the flake inputs. The noctalia cache carries noctalia,
  # luciole and noctalia-greeter; umbriel publishes its own cache (and
  # mirrors it there); gufo publishes its Strix Halo build.
  nix.settings = {
    extra-substituters = [
      "https://noctalia.cachix.org"
      "https://umbriel.cachix.org"
      "https://gufo.cachix.org"
    ];
    extra-trusted-public-keys = [
      "noctalia.cachix.org-1:pCOR47nnMEo5thcxNDtzWpOxNFQsBRglJzxWPp3dkU4="
      "umbriel.cachix.org-1:JfNq/2yg2S6D6z4Z2dVSZrZlDPQTKtexB6GAVLD98nw="
      "gufo.cachix.org-1:rfZe3n4lHINgyoACKzs5EthIZmBNvEyCCtufUpth0PE="
    ];
    trusted-users = [mainUser];
  };

  # Use the systemd-boot EFI boot loader.
  boot.loader.systemd-boot.enable = true;
  boot.loader.systemd-boot.configurationLimit = 5;
  boot.loader.efi.canTouchEfiVariables = true;

  # For running local models.
  boot.kernelParams = lib.mkIf isStrixHalo ["amdgpu.gttsize=126976" "ttm.pages_limit=32505856"];
  security.pam.loginLimits = lib.mkIf isStrixHalo [
    {
      domain = "*";
      type = "-";
      item = "memlock";
      value = "unlimited";
    }
  ];

  # Use latest kernel.
  boot.kernelPackages = pkgs.linuxPackages_latest;

  networking.hostName = hostname; # Define your hostname.

  # Configure network connections interactively with nmcli or nmtui.
  networking.networkmanager.enable = true;

  hardware.bluetooth.enable = true;

  # ZSA keyboards (Moonlander, Voyager, etc.): udev rules for flashing.
  hardware.keyboard.zsa.enable = true;

  hardware.opentabletdriver.enable = true;

  # Key remapping.
  services.xremap = {
    enable = true;
    serviceMode = "user";
    userName = mainUser;
    withWlroots = true;
    watch = true;
    config.virtual_modifiers = ["CapsLock"];
    config.modmap = [
      {
        name = "Caps Lock tap Escape, hold virtual modifier";
        remap.CapsLock = {
          alone = "BTN_TRIGGER_HAPPY1";
          held = "CapsLock";
          free_hold = true;
        };
      }
    ];
    config.keymap = [
      # Releasing caps lock becomes escape.
      {
        name = "Emit Caps Lock for XKB Escape";
        remap.BTN_TRIGGER_HAPPY1 = "CapsLock";
      }
      # Caps + hjkl maps to the arrow keys.
      {
        name = "Caps Lock arrow keys";
        remap = {
          "CapsLock-h" = "Left";
          "CapsLock-j" = "Down";
          "CapsLock-k" = "Up";
          "CapsLock-l" = "Right";
        };
      }
      # Emacs key mapping for certain programs, right ctrl key only.
      {
        name = "Emacs-style navigation and kill (Right Control)";
        application.only = [
          "chatgpt"
          "com.anthropic.Claude"
          "discord"
          "firefox"
          "google-chrome"
          "grok-bot"
          "md.obsidian.Obsidian"
          "slack"
        ];
        remap = {
          "Ctrl_R-a" = "Home";
          "Ctrl_R-b" = "Left";
          "Ctrl_R-d" = "Delete";
          "Ctrl_R-e" = "End";
          "Ctrl_R-f" = "Right";
          "Ctrl_R-h" = "Backspace";
          "Ctrl_R-k" = ["Shift-End" "Delete"];
          "Ctrl_R-n" = "Down";
          "Ctrl_R-p" = "Up";
          "Ctrl_R-u" = ["Shift-Home" "Delete"];
          "Ctrl_R-Alt_R-b" = "Ctrl-Left";
          "Ctrl_R-Alt_R-d" = "Ctrl-Delete";
          "Ctrl_R-Alt_R-f" = "Ctrl-Right";
          "Ctrl_R-Alt_R-h" = "Ctrl-Backspace";
        };
      }
    ];
  };
  systemd.user.services.xremap.unitConfig.ConditionUser = mainUser;

  services.tuned.enable = true;
  services.upower.enable = true;
  services.gvfs.enable = true;

  # Cap battery charge at 80% to extend cell lifespan. The EC exposes
  # charge_control_end_threshold through the asus battery driver, but
  # asus_nb_wmi has no module parameter for it, so set it at boot.
  # Machines without a battery (desktops) have no BAT* device, so this
  # is a no-op there.
  systemd.services.battery-charge-limit = {
    description = "Cap battery charge at 80%";
    wantedBy = ["multi-user.target"];
    serviceConfig.Type = "oneshot";
    script = ''
      for threshold in /sys/class/power_supply/BAT*/charge_control_end_threshold; do
        if [ -e "$threshold" ]; then
          echo 80 > "$threshold"
        fi
      done
    '';
  };

  programs.luciole.enable = true;

  # Set your time zone.
  time.timeZone = "America/New_York";

  # Windows expects the clock to be in local time. This setting allows Windows
  # and Linux to work on the same system.
  time.hardwareClockInLocalTime = true;

  # Enable dynamic linking.
  programs.nix-ld.enable = true;

  # Needed for ghcup
  programs.nix-ld.libraries = with pkgs; [
    gmp
    ncurses
  ];

  nixpkgs.config.allowUnfree = true;

  # Configure network proxy if necessary
  # networking.proxy.default = "http://user:password@proxy:port/";
  # networking.proxy.noProxy = "127.0.0.1,localhost,internal.domain";

  # Select internationalisation properties.
  # i18n.defaultLocale = "en_US.UTF-8";
  # console = {
  #   font = "Lat2-Terminus16";
  #   keyMap = "us";
  #   useXkbConfig = true; # use xkb.options in tty.
  # };

  # Enable the X11 windowing system.
  # services.xserver.enable = true;

  # Configure keymap in X11
  # services.xserver.xkb.layout = "us";
  # services.xserver.xkb.options = "eurosign:e,caps:escape";

  # Enable CUPS to print documents.
  # services.printing.enable = true;

  # Enable sound.
  # services.pulseaudio.enable = true;
  # OR
  services.pipewire = {
    enable = true;
    pulse.enable = true;
  };

  # Enable touchpad support (enabled default in most desktopManager).
  # services.libinput.enable = true;

  # User accounts.
  users.users.${mainUser} = {
    isNormalUser = true;
    # video/render cover GPU and NPU access (/dev/kfd, /dev/dri/renderD*,
    # /dev/accel/accel0), which Gufo needs.
    extraGroups =
      ["wheel" "postgres" "plugdev" "video" "render"]
      ++ lib.optionals (builtins.elem hostname ["whitenoise" "celeste"]) ["i2c"];
    packages = [];
  };

  # DDC/CI for external monitor brightness control (whitenoise, celeste).
  boot.kernelModules = lib.optionals (builtins.elem hostname ["whitenoise" "celeste"]) ["i2c-dev"];
  hardware.i2c.enable = lib.mkIf (builtins.elem hostname ["whitenoise" "celeste"]) true;

  security.sudo.extraRules = [
    {
      users = [mainUser];
      commands = [
        {
          command = "ALL";
          options = ["NOPASSWD"];
        }
      ];
    }
  ];

  programs.firefox = {
    enable = true;
    package = pkgs.firefox.override {
      extraAutoConfig = ''
        pref("general.config.sandbox_enabled", false);
      '';
    };
    autoConfig = ''
      const tabDirections = new Map([["BracketLeft", -1], ["BracketRight", 1]]);

      Services.obs.addObserver(window => {
        window.addEventListener("keydown", event => {
          const direction = tabDirections.get(event.code);
          if (!direction || !event.isTrusted || !event.ctrlKey || !event.shiftKey ||
              event.altKey || event.metaKey || event.isComposing) {
            return;
          }

          event.preventDefault();
          window.gBrowser.tabContainer.advanceSelectedTab(direction, true, event);
        }, { capture: true, mozSystemGroup: true });
      }, "browser-delayed-startup-finished");
    '';
  };
  programs.google-chrome = {
    enable = true;
    policies.BackgroundModeEnabled = false;
  };

  # List packages installed in system profile.
  # You can use https://search.nixos.org/ to find more packages (and options).
  environment.systemPackages = with pkgs;
    [
      adwaita-icon-theme
      age
      air
      alejandra
      alsa-utils
      bash
      brightnessctl
      chatgpt
      clang
      claude-code
      curl
      delve
      direnv
      duf
      efibootmgr
      ffmpeg
      fzf
      gcc
      gh
      ghostty
      git
      git-lfs
      glow
      gmp
      gnumake
      gnupg
      go
      gofumpt
      golangci-lint
      golangci-lint-langserver
      google-cloud-sdk
      gopls
      go-task
      gotools
      gum
      helix
      hivemind
      htop
      imagemagick
      imv
      jq
      jujutsu
      keymapp
      kitty
      mako
      mise
      neovim
      nil
      nix-bash-completions
      nodejs
      obsidian
      openssl
      optipng
      pkg-config
      prettier
      psmisc
      (python3.overrideAttrs (old: {
        passthru = (old.passthru or {}) // {
          doc = python3.doc.overrideAttrs (doc: {
            postPatch = (doc.postPatch or "") + ''
              substituteInPlace Doc/conf.py \
                --replace-fail 'html_search_scorer = "tools/static/search_scorer.js"' 'html_search_scorer = "Doc/tools/static/search_scorer.js"'
            '';
          });
        };
      }))
      rio
      ripgrep
      rtk
      shellcheck
      shfmt
      signal-desktop
      slack
      spotify
      stylua
      sqlc
      svgo
      swaybg
      taplo
      telegram-desktop
      tmux
      vim
      wget
      whatsapp-electron
      wl-clipboard
      tree-sitter
      uhubctl
      unzip
      usbutils
      v4l-utils
      xz
      yaml-language-server
      zellij
      zlib
      z-lua

      inputs.grok-bot.packages.${pkgs.stdenv.hostPlatform.system}.default
      inputs.claude-desktop.packages.${pkgs.stdenv.hostPlatform.system}.default
      inputs.gufo.packages.${pkgs.stdenv.hostPlatform.system}.default
    ]
    ++ (with pkgs.haskellPackages; [
      cabal-fmt
      fourmolu
    ])
    ++ (with pkgs.elmPackages; [
      elm
      elm-format
      elm-language-server
      elm-review
      elm-test
    ])
    ++ lib.optionals (builtins.elem hostname ["whitenoise" "celeste"]) [
      ddcutil
    ];

  fonts.packages = with pkgs; [
    jetbrains-mono
    maple-mono.NF-CN
    noto-fonts
  ];

  programs = {
    noctalia = {
      enable = true;
      package = inputs.noctalia.packages.${pkgs.stdenv.hostPlatform.system}.default;
      # Start with the graphical session instead of from a compositor autostart;
      # the session launcher (start-umbriel) imports WAYLAND_DISPLAY into the
      # user manager so the service can reach the compositor.
      systemd.enable = true;
    };
    umbriel = {
      enable = true;
    };
    bash.completion.enable = true;
  };

  services = {
    displayManager.noctalia-greeter = {
      enable = true;
      # Let Noctalia shell push its wallpaper/palette to the greeter
      # without a Polkit prompt.
      passwordless-sync-users = [mainUser];
      settings = {
        session.default = "Umbriel";
        user.default = mainUser;
        # Submit an empty password so pam_u2f can log in with a key touch.
        auth.allow_empty_password = true;
        cursor = {
          path = pkgs.adwaita-icon-theme;
          theme = "Adwaita";
          size = 24;
        };
        keyboard.layout = "us";
      };
    };

    tailscale.enable = true;

    openssh = {
      enable = true;
      settings.PasswordAuthentication = false;
    };

    avahi = {
      enable = true;
      nssmdns4 = true;
      openFirewall = true;
      settings.publish = {
        "disable-publishing" = false;
        publish-addresses = true;
        publish-workstation = true;
      };
    };

    postgresql = {
      enable = true;
      ensureDatabases = ["christian"];
      ensureUsers = [
        {
          name = "christian";
          ensureDBOwnership = true;
          ensureClauses = {
            superuser = true;
          };
        }
      ];
      authentication = lib.mkOverride 10 ''
        local all all trust
        host  all all 127.0.0.1/32 trust
        host  all all ::1/128 trust
      '';
    };
  };

  systemd.user.services.llama-swap = lib.mkIf isStrixHalo {
    description = "llama-swap local LLM proxy";
    conflicts = ["gufo-qwen4.service"];
    after = ["gufo-qwen4.service"];
    wantedBy = ["default.target"];
    path = [
      inputs.gufo.packages.${pkgs.stdenv.hostPlatform.system}.default
      pkgs.bash
      pkgs.jq
    ];
    environment.GUFO_MODEL = "qwen4-35b-a3b-ud-q4_k_xl-loom";
    serviceConfig = {
      ExecStart = "${pkgs.llama-swap}/bin/llama-swap -listen 127.0.0.1:8080 -config ${pkgs.writeText "llama-swap.yaml" ''
        healthCheckTimeout: 600
        globalTTL: 180
        models:
          Qwen4-35B-A3B:
            cmd: ${pkgs.bash}/bin/bash ${../scripts/serve-gufo-model} --host 127.0.0.1 --port ''${PORT}
            proxy: http://127.0.0.1:''${PORT}
            checkEndpoint: /v1/models
      ''}";
      Restart = "on-failure";
      RestartSec = 10;
    };
  };

  # Persistent SSH agent (survives session restarts)
  systemd.user.services.ssh-agent = {
    description = "SSH key agent";
    wantedBy = ["default.target"];
    serviceConfig = {
      Type = "simple";
      ExecStart = "${pkgs.openssh}/bin/ssh-agent -D -a %t/ssh-agent.socket";
      Restart = "on-failure";
      RestartSec = 5;
    };
  };

  # Exports the GPG-encrypted environment from the dotfiles into the user
  # session before the graphical session starts. Only the script is in the
  # home directory; env.asc itself never enters the Nix store.
  systemd.user.services.meow-env = {
    description = "Export encrypted meow-env variables into the user session";
    wantedBy = ["default.target"];
    before = ["graphical-session.target"];
    serviceConfig = {
      Type = "oneshot";
      RemainAfterExit = true;
      ExecStart = "%h/.bin/meow-env-session";
    };
  };

  environment.sessionVariables.SSH_AUTH_SOCK = "\${XDG_RUNTIME_DIR}/ssh-agent.socket";

  # Some programs need SUID wrappers, can be configured further or are
  # started in user sessions.
  # programs.mtr.enable = true;
  # Graphical pinentry, so headless GPG operations (e.g. the meow-env
  # user service decrypting env.asc at login) can ask for a passphrase.
  # Noctalia's session launcher imports WAYLAND_DISPLAY into the user
  # manager, which is what lets a user service reach the GUI.
  programs.gnupg.agent = {
    enable = true;
    pinentryPackage = pkgs.pinentry-gnome3;
  };

  # Open ports in the firewall.
  # networking.firewall.allowedTCPPorts = [ ... ];
  # networking.firewall.allowedUDPPorts = [ ... ];
  # Or disable the firewall altogether.
  # networking.firewall.enable = false;

  # Copy the NixOS configuration file and link it from the resulting system
  # (/run/current-system/configuration.nix). This is useful in case you
  # accidentally delete configuration.nix.
  # system.copySystemConfiguration = true;

  # This option defines the first version of NixOS you have installed on this particular machine,
  # and is used to maintain compatibility with application data (e.g. databases) created on older NixOS versions.
  #
  # Most users should NEVER change this value after the initial install, for any reason,
  # even if you've upgraded your system to a new NixOS release.
  #
  # This value does NOT affect the Nixpkgs version your packages and OS are pulled from,
  # so changing it will NOT upgrade your system - see https://nixos.org/manual/nixos/stable/#sec-upgrading for how
  # to actually do that.
  #
  # This value being lower than the current NixOS release does NOT mean your system is
  # out of date, out of support, or vulnerable.
  #
  # Do NOT change this value unless you have manually inspected all the changes it would make to your configuration,
  # and migrated your data accordingly.
  #
  # For more information, see `man configuration.nix` or https://nixos.org/manual/nixos/stable/options#opt-system.stateVersion .
  system.stateVersion = "26.05"; # Did you read the comment?
}
