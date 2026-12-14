{pkgs, ...}: {
  programs.yubikey-manager.enable = true;
  programs.yubikey-touch-detector.enable = true;

  # A key touch is sufficient for login and sudo, but the password remains a
  # fallback (control = "sufficient"), so a lost key cannot lock us out.
  security.pam.u2f = {
    enable = true;
    control = "sufficient";
    settings = {
      cue = true;
      # FIDO credentials are bound to this origin. Pinning it instead of using
      # the default pam://$HOSTNAME lets one u2f_keys work on every host;
      # enroll with `pamu2fcfg -u christian -o pam://yubikey`.
      origin = "pam://yubikey";
    };
  };

  # Never let a remote SSH login be satisfied by the key alone.
  security.pam.services.sshd.u2f.enable = false;

  # The FIDO-only Bio exposes its FIDO-over-CCID reader to pcscd, which makes
  # libfido2 see it twice (HID and pcsc://slot0) and breaks OpenSSH
  # enrollment. Ignore only that reader: the 5C NFC's CCID interface must stay
  # available for OpenPGP, PIV, and OATH.
  services.pcscd.ignoreReaderNames = ["Yubico YubiKey FIDO+CCID"];

  environment.systemPackages = with pkgs; [
    libfido2
    opensc
    yubikey-personalization
    yubioath-flutter
  ];
}
