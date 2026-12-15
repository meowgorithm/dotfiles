# Baobao (ASUS ROG Flow Z13, GZ302EA)

Host-specific configuration lives in `default.nix`. Notes below cover behavior
that is not obvious from the Nix expressions.

## Lid suspend and clamshell

`default.nix` is imported only by baobao. The ACPI lid-close event starts
`lid-suspend.service` on demand. Do not make it wanted by `acpid.service`:
that suspended the machine about five seconds into boot without a lid event.

Before suspending, `lid-suspend.service` reads DRM connector status from
sysfs. If any non-internal output (anything but `eDP-*` and `Writeback-*`) is
connected, it exits without suspending: closing the lid on an external display
keeps the session awake and unlocked (clamshell). With no external display it
runs `systemctl suspend`, and Noctalia's `lockscreen.lock_before_suspend`
locks as usual. This gate is independent of the power-cord wakeup quirks in
`default.nix`.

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

## amdgpu VPE workaround

On Linux 7.3.7, amdgpu reported `IB test failed on vpe (-110)` after lid sleep
and `resume of IP block <vpe_v6_1> failed -110` on another wake. The host's
`amdgpu.ip_block_mask=0xfffff7ff` skips only the video processing engine, not
the separate display or video codec blocks. The mask uses a **block index**:
after changing kernels or GPUs, check `journalctl -k -b -g 'ip block'` and
confirm VPE is still block 11. To undo the GPU workaround, remove just this
parameter and rebuild, or select the previous NixOS generation at boot.
