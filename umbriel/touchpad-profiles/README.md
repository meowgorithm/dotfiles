# Z13 touchpad tuning

macOS-inspired configuration for the built-in ASUS ROG Flow Z13 (GZ302EA)
detachable touchpad, running NixOS + Umbriel + Noctalia.

## Hardware diagnosis

- Device: `ASUSTeK Computer Inc. GZ302EA-Keyboard Touchpad`, USB `0b05:1a30`,
  event node of the detachable keyboard's HID interface 3.
- Driver: `hid-multitouch` (the kernel has an explicit device alias; the other
  keyboard interfaces bind to `hid-asus`). The pad reports as a Windows
  Precision Touchpad: true multitouch (5 contacts), not mouse emulation. The
  separate "Mouse" node is the inactive BIOS-mode emulation interface.
- libinput: tagged `ID_INPUT_TOUCHPAD=1`; the hwdb override in
  `nixos/hosts/baobao/default.nix` marks it `internal` so disable-while-typing pairs it with
  the keyboard (USB devices default to external).
- Surface: 125.2 x 69.4 mm, logical range 3929 x 2181, ~31.4 units/mm
  (~800 dpi). Clickpad: single physical button, clickfinger only.
- Not reported by the hardware: pressure, contact size, orientation. Palm and
  thumb rejection therefore rely on the firmware confidence bit, libinput
  edge exclusion zones, and disable-while-typing; pressure/size quirks are
  not applicable.
- USB full-speed interrupt endpoint, bInterval 1 ms (up to 1 kHz reporting).
- Known firmware quirk: occasional large touch jumps. libinput already
  detects and discards them ("Touch jump detected and discarded" in the
  journal); no configuration needed or available for this.
- Display: 2560x1600 @ 180 Hz, scale 1.6 -> 1600x1000 logical pixels. Pointer
  deltas are logical pixels, so ~51 mm of finger travel crosses the screen at
  unity gain.

## Pointer acceleration (the three profiles)

Umbriel passes `accel_profile = "custom <step> <points...>"` to libinput's
custom profile: x = finger speed in raw device units/ms (no DPI normalization
for this profile), y = pointer speed in logical px/ms; the applied factor is
y/x, linearly interpolated between points and linearly extrapolated past the
last two. `sensitivity` has no effect under a custom profile.

All three curves sample `factor(s) = fmin + (fmax-fmin) * s^2/(s^2+c^2)` every
0.5 units/ms up to 24 units/ms (~760 mm/s). The shape is smooth with no
perceptible transitions: heavy deceleration at low speed, concave-up rise
through normal speeds, saturation at flick speeds. It approximates published
macOS measurements (~95 px/inch slow -> ~418 px/inch at 200 mm/s on a 128 dpi
logical screen); it is not Apple's algorithm.

| Profile   | fmin | fmax | c   | Feel                                        |
|-----------|------|------|-----|---------------------------------------------|
| mac       | 0.14 | 1.05 | 6.3 | default; one fast swipe crosses the display |
| precision | 0.08 | 0.70 | 7.5 | ~half the gain; pixel-level control         |
| fast      | 0.25 | 1.75 | 5.5 | one relaxed swipe crosses ~2 screens        |

Switch live (no logout): `touchpad-profile mac|precision|fast`, or
`touchpad-profile` for status. The script replaces the `accel_profile` line of
the `[[input.device]]` block in `umbriel/config.toml` and reloads Umbriel.

Tuning: raise `fmin` for a faster slow-speed feel, raise `fmax`/lower `c` for
stronger acceleration. Regenerate points by sampling the formula above
(step 0.5, 49 points, max 64 allowed). If the display scale changes, scale all
y values by new_scale/1.6 to keep the same physical feel.

## Scrolling

- `natural_scroll = true`, `scroll_method = "two_finger"`.
- libinput two-finger scroll is unaccelerated raw device units (~31 px/mm
  here); the custom pointer curve does not touch it (libinput keeps scroll on
  a flat fallback function). `scroll_factor = 0.1` in `[input.touchpad]`
  scales application scroll events to ~3 px/mm. Raise toward 1.0 for faster
  scrolling. Per-axis: `scroll_factor = { horizontal = x, vertical = y }`.
  Verify the live setting with `umbriel config get input.touchpad.scroll_factor`.
- Momentum/kinetic scrolling is the application toolkit's job (libinput only
  reports the finger source). GTK/Qt/Firefox decide per widget; Umbriel adds
  none, so there is no double momentum. Where apps lack it, scrolls stop at
  finger lift.

## Clicking, dragging, gestures

- `tap`, `tap_and_drag`, `drag_lock = "timeout"`: tap-drag survives a brief
  finger lift (use `"sticky"` to hold until the next tap, `"off"` to disable).
- `click_method = "clickfinger"`: physical two-finger click = right click
  anywhere on the pad, three = middle; no corner areas.
- `tap_button_map = "left_right_middle"`: 1/2/3-finger taps.
- Three-finger swipes: left/right switch workspaces, up opens the workspace
  overview, down the spread overview. Four-finger defaults kept. Pinch and
  hold are forwarded to applications (app-native zoom). Two-finger horizontal
  swipes are horizontal scroll; browsers turn that into back/forward.
- All pad tuning is scoped to the `[[input.device]]` block named exactly
  `ASUSTeK Computer Inc. GZ302EA-Keyboard Touchpad`; mice are unaffected.

## Limitations vs macOS

- No pressure/size data: no pressure-based palm/thumb rejection or
  light-touch threshold tuning; firmware confidence + DWT only.
- No three-finger drag: libinput supports it but Umbriel exposes no option,
  and it would conflict with the three-finger workspace gestures.
- No system-wide kinetic scrolling; depends on the toolkit.
- Swipe gesture deltas pass through the pointer curve (wlroots forwards
  accelerated deltas), so workspace/overview swipes need slightly more
  travel than with the stock profile; still ~15-30 mm per action.
- Clickpad physical clicks can move the cursor a little; clickfinger
  minimizes this but libinput has no further tunable here.
- The acceleration curve is an approximation of measured macOS behavior,
  not a reproduction of Apple's proprietary algorithm.

## Reverting

- Profiles: `touchpad-profile mac` (or delete the `accel_profile` line to
  fall back to libinput adaptive).
- Everything: `git checkout -- umbriel/config.toml setup` and remove
  `scripts/touchpad-profile`, `umbriel/touchpad-profiles/`, and the
  `~/.bin/touchpad-profile` symlink. The NixOS hwdb quirk predates this
  change and is independent.