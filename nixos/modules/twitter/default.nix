{pkgs, ...}: let
  # Twitter/X in its own Chrome/Chromium app window.
  twitter = pkgs.symlinkJoin {
    name = "twitter";
    paths = [
      (pkgs.makeDesktopItem {
        name = "twitter";
        desktopName = "Twitter";
        comment = "Twitter in its own window";
        exec = "twitter";
        icon = "twitter";
        terminal = false;
        categories = ["Network" "InstantMessaging"];
        startupWMClass = "twitter";
      })
      (pkgs.runCommand "twitter-launcher" {} ''
        install -Dm755 ${./twitter.sh} $out/bin/twitter
        patchShebangs $out/bin/twitter
        install -Dm644 ${./twitter.svg} $out/share/icons/hicolor/scalable/apps/twitter.svg
      '')
    ];
  };
in {
  environment.systemPackages = [twitter];
}
