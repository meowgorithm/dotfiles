# The Meowgorithm Dotfiles, Collectors' Edition

This repo contains configuration for:

- macOS aarch64
- NixOS x86_64

## Getting Started

```bash
# Link all configs
./setup link

# Update dependencies (installs Nix, Homebrew packages, etc.)
./setup update

# Remove all symlinks
./setup remove
```

## Local dictation on NixOS

Hold **Super+D** to record, then release to type without submitting. Press
**Super+Backspace** to cancel, even while holding **Super+D**. If an application
misreads virtual keystrokes (some XWayland clients do), hold **Super+Ctrl+D**
instead and paste manually.
Direct typing leaves the clipboard alone; clipboard-only recording replaces it.

The shared NixOS configuration provisions Whisper Large V3 Turbo and starts
Voxtype with the Umbriel session. Voxtype's Quickshell overlay shows a live
waveform while recording and a **Transcribing** label after release. It is
hidden when idle. Noctalia still shows the transient no-speech alert. Dictation
uses the current PipeWire input; check `wpctl status` if nothing is captured.

Voxtype starts on rebuild if the graphical session is already active, and on
future logins. Use the system config for CLI commands so they ignore any old
per-user Voxtype config:

```sh
voxtype --config /etc/voxtype/config.toml status --follow --format json
journalctl --user -u voxtype.service -b
```

The journal names the physical GPU at startup. After the first transcription,
it should show `using Vulkan0 backend` (or the selected Vulkan device index).

## Local dictation on macOS

Run `install-voxtype` to install the latest release, download Whisper Large V3
Turbo, and add `Voxtype.app` to Login Items. `./setup link` symlinks the shared
configuration from `voxtype/config.toml`.

Hold **fn** to record, release to type, and press **Escape** to cancel. Grant
Accessibility, Input Monitoring, and Microphone access when macOS prompts.
Logs live in `~/Library/Logs/voxtype`.

## Figma on NixOS

Launch **Figma** from the Noctalia launcher and sign in; authentication persists
in the default Chromium profile. Open a design file, then go to **Preferences →
Permissions and helpers → Apps on device → Connect** and allow Chromium's
"access apps and services on this device" prompt. The helper should show
**Connected** and makes local fonts available to Figma.

The `figma-agent` user service is socket-activated on `127.0.0.1:44950` and
rescans fontconfig directories and `~/.local/share/fonts` on every request, so
new fonts are picked up automatically.
