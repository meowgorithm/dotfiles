# Baobao: ASUS ROG Flow Z13 (GZ302EA) Strix Halo tablet.
{...}: {
  services.asusd.enable = true;

  # Freeze workaround.
  boot.kernelParams = [
    "amdgpu.cwsr_enable=0"
    "amdgpu.ip_block_mask=0xfffff7ff"
  ];

  # Suspend-drain fix.
  boot.extraModprobeConfig = ''
    options mt7925e disable_aspm=1
  '';

  # Mark the ASUS ROG Flow Z13 (GZ302EA) detachable touchpad as internal
  # so libinput enables disable-while-typing. The touchpad connects over
  # USB and would otherwise be treated as external. Pointer, scroll, and
  # gesture tuning lives in the dotfiles umbriel config (see
  # umbriel/touchpad-profiles/README.md).
  services.udev.extraHwdb = ''
    touchpad:usb:v0b05p1a30:*
     ID_INPUT_TOUCHPAD_INTEGRATION=internal
  '';

  # Suspend on lid close. Logind's HandleLidSwitch doesn't work reliably
  # with Wayland sessions, so acpid triggers a oneshot service instead.
  services.logind.settings.Login = {
    HandleLidSwitch = "ignore";
    HandleLidSwitchExternalPower = "ignore";
    HandleLidSwitchDocked = "ignore";
  };

  systemd.services.lid-suspend = {
    description = "Suspend on lid close unless an external display is connected";
    after = ["acpid.service"];
    serviceConfig.Type = "oneshot";
    script = ''
      for status in /sys/class/drm/card*-*/status; do
        connector=''${status%/status}
        connector=''${connector##*/}
        case "$connector" in
          *-eDP-*|*-Writeback-*) continue ;;
        esac
        if [ "$(cat "$status")" = connected ]; then
          exit 0
        fi
      done
      systemctl suspend
    '';
  };

  services.acpid = {
    enable = true;
    handlers.lid-close = {
      event = "button/lid.*close";
      action = "systemctl start lid-suspend.service";
    };
  };

  # Prevent USB autosuspend for ASUS 5M webcam (636e:0bda).
  # The device fails to resume from suspend (error -22) and disconnects.
  #
  # Also disable PS/2 (serio0) wakeup so plugging/unplugging the power cord
  # doesn't resume suspend. The EC raises a spurious i8042 IRQ1 alongside the
  # ACPI SCI on AC plug/unplug (and on Charging->Full); the ACPI event is
  # correctly cancelled but the IRQ1 wakeup still resumes s2idle. The folio
  # keyboard is USB, so nothing is lost. Upstream quirk dea72765985f
  # ("platform/x86/amd/pmc: Add spurious_8042 to ASUS ROG Flow Z13 GZ302EA")
  # is not in this kernel yet.
  services.udev.extraRules = ''
    ACTION=="add", SUBSYSTEM=="usb", ATTR{idVendor}=="636e", ATTR{idProduct}=="0bda", ATTR{power/autosuspend}="-1"
    ACTION=="add", SUBSYSTEM=="usb", ATTR{idVendor}=="636e", ATTR{idProduct}=="0bda", ATTR{power/control}="on"
    ACTION=="add", SUBSYSTEM=="serio", KERNEL=="serio0", ATTR{power/wakeup}="disabled"
  '';

  # Rebind the xHCI controller after suspend so the webcam re-enumerates.
  systemd.services.fix-webcam-resume = {
    description = "Fix ASUS webcam after suspend/resume";
    after = ["suspend.target" "hibernate.target" "hybrid-sleep.target"];
    wantedBy = ["suspend.target" "hibernate.target" "hybrid-sleep.target"];
    serviceConfig.Type = "oneshot";
    script = ''
      CONTROLLER="/sys/bus/pci/drivers/xhci_hcd/0000:c4:00.4"
      if [ -e "$CONTROLLER" ]; then
        echo "0000:c4:00.4" > /sys/bus/pci/drivers/xhci_hcd/unbind
        sleep 1
        echo "0000:c4:00.4" > /sys/bus/pci/drivers/xhci_hcd/bind
        sleep 2
      fi
    '';
  };
}
