{lib, pkgs, ...}: let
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
      post_process = {
        command = "${pkgs.gnused}/bin/sed 's/\\bcrush[[:space:]]\\+rc\\b/crushrc/gI'";
        trim = false;
      };
      notification = {
        on_recording_start = false;
        on_recording_stop = false;
        on_transcription = false;
        on_no_speech = true;
      };
    };
  };
in {
  environment.systemPackages = [pkgs.voxtype-vulkan];
  environment.etc."voxtype/config.toml".source = voxtypeConfig;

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
}
