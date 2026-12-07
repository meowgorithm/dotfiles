# celeste-only tweaks
{ ... }:

{
  # Wired-only: disable Wi-Fi (MediaTek MT7925, wlp10s0).
  boot.blacklistedKernelModules = [ "mt7925e" ];
}
