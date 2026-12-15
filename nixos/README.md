# NixOS Configuration

Shared configuration lives in `configuration.nix`; host-specific overrides live
in `hosts/<host>/`. `flake.nix` defines the `baobao`, `whitenoise`, and
`celeste` systems.

## Wacom Tablet

The Intuos Pro M ("Wacom PTH-660") is driven by OpenTabletDriver, enabled via
`hardware.opentabletdriver.enable = true;` in `configuration.nix` (all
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
