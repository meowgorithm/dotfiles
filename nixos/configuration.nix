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

  whisperModel = pkgs.fetchurl {
    url = "https://huggingface.co/ggerganov/whisper.cpp/resolve/main/ggml-large-v3-turbo.bin";
    hash = "sha256-H8cPd0046xaZk6w5Huo1fvR8iHV+9y7llDh5t+jivGk=";
  };

  voxtypeConfig = (pkgs.formats.toml {}).generate "voxtype.toml" {
    engine = "whisper";
    state_file = "auto";
    hotkey.enabled = false;

    osd = {
      enabled = true;
      frontend = "quickshell";
      palette = "package";
      style = "${./voxtype-osd}";
    };

    audio = {
      device = "default";
      feedback = {
        enabled = true;
        theme = "subtle";
        volume = 0.2;
      };
    };

    vad = {
      enabled = true;
      backend = "energy";
    };

    whisper = {
      mode = "local";
      model = "${whisperModel}";
      language = "en";
      translate = false;
      on_demand_loading = false;
      gpu_isolation = false;
      context_window_optimization = false;
      initial_prompt = "Technical discussion about Charm, Crush, Hyper, Prism, NixOS, Noctalia, Umbriel, Wayland, GitHub, NVIDIA, Vulkan, CUDA, ROCm, APIs, LLMs, SLMs, and GPUs.";
    };

    text.smart_auto_submit = false;
    output = {
      mode = "type";
      driver_order = ["wtype" "clipboard"];
      fallback_to_clipboard = true;
      restore_clipboard = true;
      type_delay_ms = 0;
      auto_submit = false;
      wait_for_modifier_release = false;
      notification = {
        on_recording_start = false;
        on_recording_stop = false;
        on_transcription = false;
        on_no_speech = true;
      };
    };
  };

  # Gmail in its own Chrome/Chromium app window.
  gmail = pkgs.symlinkJoin {
    name = "gmail";
    paths = [
      (pkgs.makeDesktopItem {
        name = "gmail";
        desktopName = "Gmail";
        comment = "Gmail in its own window";
        exec = "gmail";
        icon = "gmail";
        terminal = false;
        categories = ["Network" "Email"];
        startupWMClass = "gmail";
      })
      (pkgs.runCommand "gmail-launcher" {} ''
        install -Dm755 ${./gmail.sh} $out/bin/gmail
        patchShebangs $out/bin/gmail
        install -Dm644 ${./gmail.svg} $out/share/icons/hicolor/scalable/apps/gmail.svg
      '')
    ];
  };

  # Linear in its own Chrome/Chromium app window. There is no Linux build in
  # nixpkgs, so this wraps the web app.
  linear = pkgs.symlinkJoin {
    name = "linear";
    paths = [
      (pkgs.makeDesktopItem {
        name = "linear";
        desktopName = "Linear";
        comment = "Linear in its own window";
        exec = "linear";
        icon = "linear";
        terminal = false;
        categories = ["Network" "ProjectManagement"];
        startupWMClass = "linear";
      })
      (pkgs.runCommand "linear-launcher" {} ''
        install -Dm755 ${./linear.sh} $out/bin/linear
        patchShebangs $out/bin/linear
        install -Dm644 ${./linear.svg} $out/share/icons/hicolor/scalable/apps/linear.svg
      '')
    ];
  };

  # Twitter/X in its own Chrome/Chromium app window.
  twitter = pkgs.symlinkJoin {
    name = "twitter";
    paths = [
      (pkgs.makeDesktopItem {
        name = "twitter";
        desktopName = "Twitter";
        comment = "Twitter in its own window";
        exec = "twitter";
        icon = "twitter";
        terminal = false;
        categories = ["Network" "InstantMessaging"];
        startupWMClass = "twitter";
      })
      (pkgs.runCommand "twitter-launcher" {} ''
        install -Dm755 ${./twitter.sh} $out/bin/twitter
        patchShebangs $out/bin/twitter
        install -Dm644 ${./twitter.svg} $out/share/icons/hicolor/scalable/apps/twitter.svg
      '')
    ];
  };
in {
  imports = [
    inputs.noctalia.nixosModules.default
    inputs.umbriel.nixosModules.default
    inputs.noctalia-greeter.nixosModules.default
    inputs.luciole.nixosModules.default
    ./yubikey.nix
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

  services.tuned.enable = true;
  services.upower.enable = true;
  services.gvfs.enable = true;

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
      (writeTextDir "share/icons/hicolor/scalable/apps/1password-symbolic.svg" (builtins.readFile ./1password-symbolic.svg))
      adwaita-icon-theme
      age
      air
      alejandra
      alsa-utils
      bash
      brightnessctl
      chatgpt
      clang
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
      gmail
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
      linear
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
      python3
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
      twitter
      vim
      wget
      wl-clipboard
      tree-sitter
      uhubctl
      unzip
      usbutils
      v4l-utils
      voxtype-vulkan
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
    _1password.enable = true;
    _1password-gui = {
      enable = true;
      polkitPolicyOwners = [mainUser];
    };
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
      passwordAuthentication = false;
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

  environment.etc."voxtype/config.toml".source = voxtypeConfig;

  systemd.user.services.gufo-qwen4 = lib.mkIf isStrixHalo {
    description = "gufo Qwen4 LLM server";
    unitConfig.ConditionPathExists = "%h/.local/share/gufo/models/qwen4-35b-a3b-ud-q4_k_xl-loom/model.json";
    path = [
      inputs.gufo.packages.${pkgs.stdenv.hostPlatform.system}.default
      pkgs.bash
      pkgs.jq
    ];
    environment.GUFO_MODEL = "qwen4-35b-a3b-ud-q4_k_xl-loom";
    serviceConfig = {
      ExecStart = "%h/.bin/serve-gufo-model --host 127.0.0.1 --port 8080";
      Restart = "on-failure";
      RestartSec = 10;
    };
  };

  system.userActivationScripts.voxtype.text = ''
    if ${pkgs.systemd}/bin/systemctl --user is-active --quiet graphical-session.target; then
      ${pkgs.systemd}/bin/systemctl --user start --no-block voxtype.service
    fi
  '';

  systemd.user.services.voxtype = {
    description = "Voxtype local dictation";
    wantedBy = ["graphical-session.target"];
    partOf = ["graphical-session.target"];
    after = ["graphical-session.target" "pipewire.socket"];
    wants = ["pipewire.socket"];
    restartTriggers = [voxtypeConfig];
    unitConfig.ConditionUser = "!root";
    path = [pkgs.voxtype-vulkan pkgs.quickshell];
    environment = {
      RUST_LOG = "warn,voxtype::daemon=error,voxtype::transcribe::whisper=error";
      VOXTYPE_CONFIG = "/etc/voxtype/config.toml";
      VOXTYPE_OSD_FRONTEND = "quickshell";
      VOXTYPE_OSD_QML_PATH = "${pkgs.voxtype-vulkan.src}/quickshell";
    };
    serviceConfig = {
      ExecStart = "${lib.getExe pkgs.voxtype-vulkan} --config /etc/voxtype/config.toml daemon";
      Restart = "on-failure";
      RestartSec = 2;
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
