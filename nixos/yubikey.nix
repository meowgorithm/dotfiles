{pkgs, ...}: {
  programs.yubikey-manager.enable = true;
  programs.yubikey-touch-detector.enable = true;

  security.pam.u2f = {
    enable = true;
    control = "sufficient";
    settings.cue = true;
  };

  security.pam.services.sshd.u2fAuth = false;

  services.pcscd.ignoreReaderNames = ["Yubico"];

  environment.systemPackages = with pkgs; [
    libfido2
  ];
}
