{pkgs, ...}: let
  # Gmail in its own Chrome/Chromium app window.
  gmail = pkgs.symlinkJoin {
    name = "gmail";
    paths = [
      (pkgs.makeDesktopItem {
        name = "gmail";
        desktopName = "Gmail";
        comment = "Gmail in its own window";
        exec = "gmail";
        icon = "gmail";
        terminal = false;
        categories = ["Network" "Email"];
        startupWMClass = "gmail";
      })
      (pkgs.runCommand "gmail-launcher" {} ''
        install -Dm755 ${./gmail.sh} $out/bin/gmail
        patchShebangs $out/bin/gmail
        install -Dm644 ${./gmail.svg} $out/share/icons/hicolor/scalable/apps/gmail.svg
      '')
    ];
  };
in {
  environment.systemPackages = [gmail];
}
