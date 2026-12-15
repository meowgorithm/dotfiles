# CRUSH Configuration for Christian's Dotfiles

## Overview

This is a hybrid dotfiles repository that uses direct symlinks for
configuration management rather than Nix/Home Manager. The repository supports
multiple platforms and uses different package managers depending on the OS.

## Platform Support

- **macOS** (aarch64 and x86_64): Homebrew for packages, direct symlinks for configs
- **NixOS** (x86_64): Nix for system packages, direct symlinks for user configs
- **Fedora**: dnf for packages, direct symlinks for configs
- **Other Linux**: System package manager (e.g., apt, pacman) + direct symlinks
- **WSL**: Treats as Linux

## Setup & Management

### Initial Setup

```bash
# Clone the repo
git clone <repo-url> ~/.dotfiles
cd ~/.dotfiles

# Install and link everything
./setup link

# Update all dependencies (installs tools via Homebrew, etc.)
./setup update
```

### Symlink Management

The `setup` script manages configuration files via symlinks to this repository:

```bash
# Link all configs (backs up existing files)
./setup link

# Remove all symlinks
./setup remove

# Update dependencies
./setup update
```

### Nix Profile

Package installation is managed via `nix-profile/flake.nix` using the modern `nix profile` command. This handles tools like `fourmolu`, `cabal-fmt`, and other packages previously installed via `cabal`.

The `setup update` command automatically:
1. Installs Nix if not present (via `scripts/install-nix`)
2. Upgrades all profile packages: `nix profile upgrade --all`
3. Or installs them initially: `nix profile install ./nix-profile`

```bash
# Manual nix-profile management
nix profile install ./nix-profile    # First-time install
nix profile upgrade --all            # Upgrade all packages
```



### Skills

Skills go in the ./crush/skills directory, which is symlinked to
~/.config/crush/skills. When creating or managing skills, do not try and put
them anywhere else.

**Note:** Do not create `.skill` packaged files in this repository. The
`package_skill.py` script creates these for distribution, but for personal
use the unpacked skill directories are sufficient. Keep only the source
files (SKILL.md, scripts/, etc.) in the repo.

## Architecture

### Configuration Structure

All user configurations are managed as direct symlinks from the repository:

- **Shell**: `bash/` → `~/.bashrc`, `~/.bash_profile`, `~/.profile`
- **Editors**: `nvim/`, `vim/`, `helix/` → `~/.config/`
- **Terminal**: `kitty/`, `ghostty/` → `~/.config/`
- **Compositor & Shell (NixOS)**: `umbriel/`, `noctalia/` → `~/.config/`
- **Tools**: `tmux/`, `git/`, `ssh/`, `prettier/`, `fourmolu/` → various locations
- **Scripts**: `scripts/` → `~/.bin/`

### Package Management

**macOS**:

- Uses `Brewfile` for all package management
- Includes Homebrew formulas and casks
- Nix profile for Haskell tools (fourmolu, cabal-fmt, etc.)
- Font management via copying

**NixOS**:

- User packages are NOT managed via Nix (use nix-profile instead)
- `modules/nixos/` is being phased out

**Fedora**:

- Uses dnf for system package management
- `./setup update` installs tools via dnf
- Nix profile for Haskell tools (fourmolu, cabal-fmt, etc.)
- `scripts/dnf-bundle` manages packages declaratively (like Homebrew's Brewfile)
- User configs managed via direct symlinks

**Other Linux**:

- Uses system package manager (apt, pacman, etc.)
- Nix profile for Haskell tools (fourmolu, cabal-fmt, etc.)
- Manual installation of tools via `./setup update`

### Functions & Utilities

Common bash functions available in `bash/bash_funcs`:

- `num_cores()`: Returns number of CPU cores
- `which_os()`: Detects OS (darwin, nixos, fedora, void, arch, debian, linux)
- `command_exists()`: Checks if a command exists
- `getCharmRepos()`: Lists all Charm repos
- `pickCharmRepo()`: Interactive repo selection with gum

## Supported Systems

- **macOS** (aarch64 and x86_64): Homebrew for packages
- **Fedora**: dnf for packages
- **Other Linux**: System package manager + nix profile

### Desktop Environments

- **macOS**: Native desktop with Kitty/Ghostty terminals
- **Linux (NixOS)**: Umbriel compositor + Noctalia shell

Umbriel configuration can be checked with `umbriel config validate -c umbriel/config.toml`.
Validate Noctalia with `noctalia config validate noctalia/config.toml` and apply
changes to the running shell with `noctalia msg config-reload`.
Noctalia does not load plugins from the config dir on its own: `./setup link`
registers `noctalia/plugins` as the `dotfiles` plugin source and enables every
plugin. It needs a running shell, so rerun it after pulling new plugins on a
machine. Inspect state with `noctalia msg plugins list` and enable individual
plugins with `noctalia msg plugins enable <author/plugin>` (the plugin id from
the top of `plugin.toml`, not the widget id).
The tray filter matches Chrome by process name because the ChatGPT app shares
its `chrome_status_icon_1` tray ID.
Use Charmtone for desktop UI colors, including the Voxtype overlay.
See the README's local dictation section for Voxtype controls and diagnostics.

### Lid suspend on baobao (ROG Flow Z13)

`nixos/hosts/baobao/default.nix` is imported only by baobao. The ACPI lid-close event starts
`lid-suspend.service` on demand. Do not make it wanted by `acpid.service`:
that suspended the machine about five seconds into boot without a lid event.

Before suspending, `lid-suspend.service` reads DRM connector status from
sysfs. If any non-internal output (anything but `eDP-*` and `Writeback-*`) is
connected, it exits without suspending: closing the lid on an external display
keeps the session awake and unlocked (clamshell). With no external display it
runs `systemctl suspend`, and Noctalia's `lockscreen.lock_before_suspend`
locks as usual. This gate is independent of the power-cord wakeup quirks below.

In clamshell the internal panel is also removed and powered off. Umbriel's
`[events]` lid hooks call `~/.bin/lid-clamshell` (`scripts/lid-clamshell`,
linked only on baobao): `close` runs `umbriel msg output-disable eDP-1` when an
external display is connected, evacuating its workspaces to the external
monitor; `open` runs `output-enable eDP-1` to restore them. `output-disable` is
used instead of `dpms-off`, which leaves windows stranded on the dark panel and
has wake/re-enable bugs. The script locates the compositor IPC socket itself,
since lid hooks may not inherit `WAYLAND_DISPLAY`/`UMBRIEL_SOCKET`. Note
`umbriel msg` only accepts real actions (`output-disable`, `dpms-off`,
`config-reload`, ...); `outputs`/`windows` are direct subcommands, not actions.

On Linux 7.3.7, amdgpu reported `IB test failed on vpe (-110)` after lid sleep
and `resume of IP block <vpe_v6_1> failed -110` on another wake. The host's
`amdgpu.ip_block_mask=0xfffff7ff` skips only the video processing engine, not
the separate display or video codec blocks. The mask uses a **block index**:
after changing kernels or GPUs, check `journalctl -k -b -g 'ip block'` and
confirm VPE is still block 11. To undo the GPU workaround, remove just this
parameter and rebuild, or select the previous NixOS generation at boot.

### Wacom Tablet (NixOS)

The Intuos Pro M ("Wacom PTH-660") is driven by OpenTabletDriver, enabled via
`hardware.opentabletdriver.enable = true;` in `nixos/configuration.nix` (all
hosts). It runs as the user service `opentabletdriver.service`; the GUI is
`otd-gui` and the CLI is `otd` (talks to the running daemon).

OTD has no built-in xsetwacom-style "pan". Drag-scroll comes from the
**Scroll Bindings** plugin (Mrcubix/Scroll-Bindings, listed in OTD's official
plugin repository). Its DLLs live in
`~/.config/OpenTabletDriver/Plugins/ScrollBindings/` (top-level `*.dll`, not
repo-managed; reinstall on a new machine from
`https://github.com/Mrcubix/Scroll-Bindings/releases/download/1.2.1/ScrollBindings-0.6.x.zip`,
sha256 `b50220e9c4ba7eb8a9e3e62dff42edcf96a84423d825e684bc237ba31b0c3b6e`).

Current setup (Artist Mode, so pen pressure works):

- Pen button 1: `ScrollBinding.DragScrollBinding` (hold + pen motion scrolls,
  cursor frozen, hover-pan via `DragScrollingPressureThreshold: 0`)
- Pen button 2: Adaptive Binding "Button 1" (right click in GTK/Qt apps)
- The `ScrollBinding.ScrollBindingFilter` filter MUST be enabled in the
  profile or the binding fails
- Scroll speed: `XSensitivity`/`YSensitivity` (currently 0.225/0.45);
  direction: `InvertScroll`; the freeze property is `FrozenCursor` (not
  "FreezeCursor")

Pen button 2 (Adaptive Binding "Button 1") emits `BTN_STYLUS2`, which is
right click for native tablet-v2 clients (GTK, Qt, Chromium). Chromium and
Electron apps (e.g. Grok Bot) ignore pen barrel buttons pressed while
hovering: no click or context menu fires until the tip touches the tablet
(crbug 41494215, 468458732). Workarounds: press the button with the tip in
contact, or run the app under XWayland. Note that Umbriel's pointer-emulation
fallback (for clients without tablet-v2) maps `BTN_STYLUS`/`BTN_STYLUS2`
inverted vs the toolkits; a `postPatch` swap was tried but removed, since
Grok Bot turned out to use native tablet-v2.

Config lives in `~/.config/OpenTabletDriver/settings.json` (not repo-managed).
Presets: `DragScroll`/`Artist` (current setup) and `Scroll` (Absolute Mode +
auto-repeat scroll fallback; no pen pressure). Useful commands:

```bash
otd getbindings "Wacom PTH-660"     # inspect live bindings
otd load <settings.json>            # apply live (not persisted)
otd save-defaults                   # persist to settings.json
otd applypreset "Artist"            # switch preset
otd savepreset "Name"               # refuses to override; delete the preset file first
systemctl --user restart opentabletdriver.service
```

Logs: `~/.config/OpenTabletDriver/Logs/`. Mouse Button/Scroll bindings do NOT
work in Artist Mode ("IMouseScrollHandler unavailable"); the Drag Scroll
plugin works in any mode because it emits wheel events on its own uinput
device ("OpenTabletDriver Mouse Wheel"). The old `setup-wacom` script is
X11-only (`xsetwacom`) and does not apply under Umbriel/Wayland.

### YubiKey

See `pantera/AGENTS.md` for YubiKey setup, enrollment, and recovery.

## Important Notes

### Workflow

1. **Add new config**: Add file to repository, run `./setup link`
2. **Remove config**: Delete symlink, run `./setup remove` if needed
3. **Update tools**: Run `./setup update` to install/update dependencies



## Editor Configuration

### Neovim

- Located in `nvim/init.lua`
- LSP setup, colorschemes (charmtone, pantera-negra)
- Snippets in `nvim/vsnip/`

### Vim

- Located in `vim/vimrc`
- Traditional vim configuration
- Plugins managed via `vim/plugged/`

### Helix

- Located in `helix/config.toml`
- Language configuration in `helix/languages.toml`
- Themes: maas, charm

## Key Tools & Scripts

### Scripts in `~/.bin/`

- `tm`, `tmls`: tmux utilities
- `sessions`: Session management
- `install-stuff`: Install additional tools
- `install-nix`: Install the Nix package manager
- `fix-docker-desktop`: Fix Docker Desktop issues
- `setup-mouse`, `setup-wacom`: Peripheral setup
- `kitty-here`: New kitty window in the focused terminal's directory (Umbriel
  terminal keybind). Uses kitty's remote control socket, enabled by `listen_on`
  in `kitty/kitty.conf`
- `install-gufo-model`, `serve-gufo-model`: Pick a gufo model to install or
  serve (Qwen4 models run with the DFlash2 drafter). Both pickers also offer
  the Qwen4 Loom kernel packages for AMD, listed first

### Local LLM (llama-swap and gufo)

On baobao, `llama-swap.service` starts at login and exposes
`http://127.0.0.1:8080/v1`. The Noctalia widget shows model status and toggles
the service on click. The proxy starts the gufo Qwen4 Loom model on demand when
a client requests `Qwen4-35B-A3B` and waits for `/v1/models` before forwarding
requests. Models unload after three minutes idle; the proxy keeps running. It
listens only on loopback. Install that model first with `install-gufo-model`;
an absent model causes the first inference request to fail. Use
`systemctl --user start llama-swap.service` or `systemctl --user stop llama-swap.service`
to control the proxy. During migration, starting it stops the old
`gufo-qwen4.service` if still active; a manually started server on port 8080
must be stopped separately. Additional models need explicit llama-swap
configuration before they can be selected.

The served model id remains `Qwen4-35B-A3B` (1M context).
`serve-gufo-model` passes `--dflash-model` the drafter GGUF file from
`installed.json`, not the model directory: a directory fails to mmap and the
server exits after loading the weights. The global `crush/crushrc` registers
the `gufo` provider and sets it as the large and small model, so Crush needs
the server running before it starts a session.

Both pickers also offer the Qwen4 Loom kernel packages for AMD (Strix Halo),
listed first. gufo installs them by repository but registers a normalized id
(`qwen4-35b-a3b-ud-q4_k_xl-loom`, extension `loom`), reusing the native model's
GGUF weights. `serve-gufo-model` serves loom packages with no speculative
flags: the card's hybrid DFlash2+MTP drafter is automatic, and forcing
`--speculative dflash2` breaks MTP parameter indexing (`blk.40.nextn` missing).
It also passes `--served-model-name` from the card's `model.name`, since gufo
otherwise exposes the card's repo id and Crush would not match it.

### GPG

- `gpg-send`, `gpg-recv`: Key sharing utilities
- `gpg-edit-key`: Edit GPG keys
- `gpg-fix-lock`: Recover a stale keyboxd database lock on Linux. If the lock
  PID was reused by an unrelated process, the script saves the old lock as
  `pubring.db.lock.stale-*` and verifies that GPG can list keys again.
- Encrypted environment files in `pantera/`

### Development Tools

- Format: Fourmolu (Haskell), Prettier, shfmt, stylua, gofumpt
- LSP: Language servers for Go, Lua, Python, etc.
- Git: Configured with useful aliases and hooks

## Fonts

Custom fonts managed via `fonts/` directory:

- Copied to `~/Library/Fonts/Meowgorithm` on macOS via `./setup`
- Includes: IBM Plex, Inter, JetBrains Mono, and custom fonts

## Commit Style

All commit messages should:

- Be one line
- Be under 78 columns
