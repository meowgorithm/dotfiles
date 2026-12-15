# Edit this configuration file to define what should be installed on
# your system. Help is available in the configuration.nix(5) man page, on
# https://search.nixos.org/options and in the NixOS manual (`nixos-help`).
{
  description = "System Configuration";

  # Applies at evaluation time, so even the first rebuild on a fresh
  # machine substitutes from the cache (nix.settings in configuration.nix
  # only takes effect after activation).
  nixConfig = {
    extra-substituters = [
      "https://noctalia.cachix.org"
      "https://umbriel.cachix.org"
      "https://gufo.cachix.org"
    ];
    extra-trusted-public-keys = [
      "noctalia.cachix.org-1:pCOR47nnMEo5thcxNDtzWpOxNFQsBRglJzxWPp3dkU4="
      "umbriel.cachix.org-1:JfNq/2yg2S6D6z4Z2dVSZrZlDPQTKtexB6GAVLD98nw="
      "gufo.cachix.org-1:rfZe3n4lHINgyoACKzs5EthIZmBNvEyCCtufUpth0PE="
    ];
  };

  inputs = {
    nixpkgs.url = "github:NixOS/nixpkgs/nixos-unstable";
    xremap = {
      url = "github:xremap/nix-flake";
      inputs.nixpkgs.follows = "nixpkgs";
    };
    noctalia = {
      url = "github:noctalia-dev/noctalia";
    };
    umbriel = {
      url = "github:noctalia-dev/umbriel";
    };
    noctalia-greeter = {
      url = "github:noctalia-dev/noctalia-greeter";
      # No nixpkgs.follows: keeping the repo's own pin produces the same
      # store paths CI pushes to noctalia.cachix.org, so builds are cached.
    };
    luciole = {
      url = "github:noctalia-dev/luciole/cachix";
    };
    grok-bot = {
      url = "github:jordangarrison/grok-bot-flake";
      inputs.nixpkgs.follows = "nixpkgs";
    };
    claude-desktop = {
      url = "github:aaddrick/claude-desktop-debian";
      inputs.nixpkgs.follows = "nixpkgs";
    };
    gufo = {
      url = "github:gufo-org/gufo";
      # No nixpkgs.follows: the package must match the store paths built by
      # upstream CI and served from gufo.cachix.org, or it rebuilds locally.
    };
  };

  outputs = {
    self,
    nixpkgs,
    ...
  } @ inputs: {
    nixosConfigurations = {
      baobao = nixpkgs.lib.nixosSystem {
        system = "x86_64-linux";
        specialArgs = {
          inherit inputs;
          hostname = "baobao";
        };
        modules = [
          ./configuration.nix
          ./modules/discord.nix
          ./modules/figma/default.nix
          ./modules/podman.nix
          ./modules/zoom.nix
          ./hosts/baobao/default.nix
          ./hosts/baobao/hardware-configuration.nix
        ];
      };

      whitenoise = nixpkgs.lib.nixosSystem {
        system = "x86_64-linux";
        specialArgs = {
          inherit inputs;
          hostname = "whitenoise";
        };
        modules = [
          ./configuration.nix
          ./modules/discord.nix
          ./modules/figma/default.nix
          ./modules/podman.nix
          ./modules/zoom.nix
          ./hosts/whitenoise/rtx3090.nix
          ./hosts/whitenoise/hardware-configuration.nix
        ];
      };

      celeste = nixpkgs.lib.nixosSystem {
        system = "x86_64-linux";
        specialArgs = {
          inherit inputs;
          hostname = "celeste";
        };
        modules = [
          ./configuration.nix
          ./modules/discord.nix
          ./modules/figma/default.nix
          ./modules/podman.nix
          ./modules/zoom.nix
          ./hosts/celeste/rtx4090.nix
          ./hosts/celeste/default.nix
          ./hosts/celeste/hardware-configuration.nix
        ];
      };
    };
  };
}
