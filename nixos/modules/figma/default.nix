{pkgs, ...}: let
  # Figma in its own Chromium app window, with its local font helper.
  figma = pkgs.symlinkJoin {
    name = "figma";
    paths = [
      (pkgs.makeDesktopItem {
        name = "figma";
        desktopName = "Figma";
        comment = "Figma in its own window";
        exec = "figma";
        icon = "figma";
        terminal = false;
        categories = ["Graphics"];
        startupWMClass = "chrome-www.figma.com__-Default";
      })
      (pkgs.runCommand "figma-launcher" {} ''
        install -Dm755 ${./figma.sh} $out/bin/figma
        substituteInPlace $out/bin/figma \
          --replace '@chromium@' '${pkgs.chromium}/bin/chromium'
        patchShebangs $out/bin/figma
        install -Dm644 ${./figma.svg} $out/share/icons/hicolor/scalable/apps/figma.svg
      '')
    ];
  };
in {
  environment.systemPackages = [figma];

  systemd.user.sockets.figma-agent = {
    description = "Figma Agent for Linux Socket";
    wantedBy = ["sockets.target"];
    socketConfig.ListenStream = "127.0.0.1:44950";
  };

  systemd.user.services.figma-agent = {
    description = "Figma Agent for Linux Service";
    requires = ["figma-agent.socket"];
    serviceConfig = {
      Type = "exec";
      ExecStart = "${pkgs.figma-agent}/bin/figma-agent";
    };
  };
}
