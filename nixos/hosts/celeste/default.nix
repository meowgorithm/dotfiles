# Celeste: desktop with an RTX 4090 and MediaTek MT7927 wireless.
{ pkgs, ... }:

{
  boot.kernelModules = [ "mt7925e" ];
  boot.initrd.kernelModules = [ "mt7925e" ];
  boot.initrd.extraFirmwarePaths = [
    "mediatek/mt7927/WIFI_MT6639_PATCH_MCU_2_1_hdr.bin"
    "mediatek/mt7927/WIFI_RAM_CODE_MT6639_2_1.bin"
  ];

  networking.networkmanager.unmanaged = [ "interface-name:wlp10s0" ];

  # Keep the Logitech BRIO (046d:085e) and Shure MV7 (14ed:1012) from
  # autosuspending on the ASMedia xHCI controller. The BRIO produces stale
  # transfer events and can wedge the controller (HC died), taking the camera
  # offline until the controller is rebound.
  services.udev.extraRules = ''
    ACTION=="add", SUBSYSTEM=="usb", ATTR{idVendor}=="046d", ATTR{idProduct}=="085e", ATTR{power/autosuspend}="-1", ATTR{power/control}="on"
    ACTION=="add", SUBSYSTEM=="usb", ATTR{idVendor}=="14ed", ATTR{idProduct}=="1012", ATTR{power/autosuspend}="-1", ATTR{power/control}="on"
  '';

  systemd.services.mt7927-bt-rescan = {
    description = "Re-enumerate MT7927 Bluetooth after the Wi-Fi driver initializes CONNINFRA";
    wantedBy = [ "multi-user.target" ];
    after = [ "systemd-modules-load.service" ];
    path = [ pkgs.coreutils ];
    serviceConfig.Type = "oneshot";
    script = ''
      for i in $(seq 1 30); do
        [ -d /sys/class/net/wlp10s0 ] && break
        sleep 1
      done
      sleep 2
      if [ -z "$(ls -A /sys/class/bluetooth 2>/dev/null)" ]; then
        for hub in /sys/bus/usb/devices/usb*; do
          [ "$(basename "$(readlink -f "$hub/..")")" = "0000:0f:00.0" ] || continue
          bus=$(basename "$hub")
          port="$hub/''${bus#usb}-0:1.0/$bus-port6/disable"
          [ -w "$port" ] || continue
          echo 1 > "$port"
          sleep 2
          echo 0 > "$port"
        done
        sleep 5
      fi
      if [ -n "$(ls -A /sys/class/bluetooth 2>/dev/null)" ]; then
        /run/current-system/sw/bin/systemctl start bluetooth.service || true
      fi
    '';
  };

  hardware.firmware = [
    (pkgs.runCommand "mt7927-bt-firmware"
      {
        src = pkgs.fetchurl {
          url = "https://dlcdnets.asus.com/pub/ASUS/mb/08WIRELESS/DRV_WiFi_MTK_MT7925_27_TP_W11_64_V5706054_20260706R.zip";
          hash = "sha256-9CHj5up/ozXrs/tw129VBwn+L4vVJjPVGOS0K/oCGcs=";
        };
        nativeBuildInputs = [ pkgs.python3 pkgs.unzip ];
      }
      ''
        unzip -j "$src" mtkwlan.dat
        python3 ${./extract-bt-firmware.py} mtkwlan.dat \
          BT_RAM_CODE_MT6639_2_1_hdr.bin BT_RAM_CODE_MT6639_2_1_hdr.bin
        install -Dm644 BT_RAM_CODE_MT6639_2_1_hdr.bin \
          "$out/lib/firmware/mediatek/mt7927/BT_RAM_CODE_MT6639_2_1_hdr.bin"
      '')
  ];
}
