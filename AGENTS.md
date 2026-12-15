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
- Shared config lives in `nixos/configuration.nix`; host overrides live in
  `nixos/hosts/<host>/`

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

### Host Notes

- Lid suspend, clamshell mode, and amdgpu workarounds on baobao: see
  `nixos/hosts/baobao/README.md`.
- Wacom tablet / OpenTabletDriver: see `nixos/README.md`.
- YubiKey: see `pantera/AGENTS.md` for setup, enrollment, and recovery.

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
