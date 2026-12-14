{pkgs, ...}: let
  # Linear in its own Chrome/Chromium app window. There is no Linux build in
  # nixpkgs, so this wraps the web app.
  linear = pkgs.symlinkJoin {
    name = "linear";
    paths = [
      (pkgs.makeDesktopItem {
        name = "linear";
        desktopName = "Linear";
        comment = "Linear in its own window";
        exec = "linear";
        icon = "linear";
        terminal = false;
        categories = ["Network" "ProjectManagement"];
        startupWMClass = "linear";
      })
      (pkgs.runCommand "linear-launcher" {} ''
        install -Dm755 ${./linear.sh} $out/bin/linear
        patchShebangs $out/bin/linear
        install -Dm644 ${./linear.svg} $out/share/icons/hicolor/scalable/apps/linear.svg
      '')
    ];
  };
in {
  environment.systemPackages = [linear];
}
