{pkgs, ...}: let
  # Discord 1.0.170+ dropped the legacy module updater, so the nixpkgs build
  # crashes on launch with "Cannot find module 'discord_desktop_core'". Point
  # the host at its packaged modules via build_info.json. Backport of
  # NixOS/nixpkgs#596428; drop this once nixos-unstable includes it.
  discord = pkgs.discord.override {
    unwrappedDiscord = pkgs.discord.unwrappedDiscord.overrideAttrs (old: {
      nativeBuildInputs = (old.nativeBuildInputs or []) ++ [pkgs.jq];
      postInstall =
        (old.postInstall or "")
        + ''
          for app in $out/opt/*/; do
            jq --arg root "''${app}modules" '. + { disableUpdater: true, localModulesRoot: $root }' \
              "$app/resources/build_info.json" > build_info.json
            install -m444 build_info.json "$app/resources/build_info.json"
          done
        '';
    });
  };
in {
  environment.variables.NIXOS_OZONE_WL = "1";

  # By default Discord requires that the latest version be installed. Turn that
  # off.
  environment.etc."discord/settings.json".text = ''{"SKIP_HOST_UPDATE": true}'';

  # Desktop entry with HiDPI scaling for native Wayland
  environment.systemPackages = [
    discord
    (pkgs.makeDesktopItem {
      name = "discord";
      desktopName = "Discord";
      comment = "All-in-one voice and text chat for gamers";
      genericName = "Internet Messenger";
      exec = "discord --force-device-scale-factor=1.5 %U";
      icon = "discord";
      terminal = false;
      categories = ["Network" "InstantMessaging"];
      mimeTypes = ["x-scheme-handler/discord"];
    })
  ];
}
