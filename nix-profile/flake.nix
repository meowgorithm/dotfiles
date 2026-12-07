{
  inputs.nixpkgs.url = "github:NixOS/nixpkgs/nixpkgs-unstable";

  outputs = {nixpkgs, ...}: let
    supportedSystems = [
      "x86_64-linux"
      "aarch64-darwin"
    ];

    forAllSystems = nixpkgs.lib.genAttrs supportedSystems;
  in {
    packages = forAllSystems (system: let
      pkgs = nixpkgs.legacyPackages.${system};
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
      default = pkgs.buildEnv {
        name = "meowgorithm";
        paths = with pkgs;
          [
            alejandra
            gmail
            nil
            sqlc
            tree-sitter
          ]
          ++ (with haskellPackages; [
            cabal-fmt
            fourmolu
          ]);
      };
    });
  };
}
