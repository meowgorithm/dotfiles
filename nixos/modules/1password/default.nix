{pkgs, ...}: {
  environment.systemPackages = [
    (pkgs.writeTextDir "share/icons/hicolor/scalable/apps/1password-symbolic.svg" (builtins.readFile ./1password-symbolic.svg))
  ];

  programs = {
    _1password.enable = true;
    _1password-gui = {
      enable = true;
      polkitPolicyOwners = ["christian"];
    };
  };
}
