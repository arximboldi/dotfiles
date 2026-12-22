{
  description = "nixos configurations, with flakes";

  inputs = {
    nixos.url = "github:NixOS/nixpkgs/nixos-26.11";
    nixos-26_05.url = "github:NixOS/nixpkgs/nixos-26.05";
    nixos-unstable.url = "github:NixOS/nixpkgs/nixos-unstable";
    nixpkgs-unstable.url = "github:NixOS/nixpkgs/nixpkgs-unstable";

    nix-darwin.url = "github:nix-darwin/nix-darwin/nix-darwin-26.05";
    nix-darwin.inputs.nixpkgs.follows = "nixos-26_05";

    ucodenix.url = "github:e-tho/ucodenix";
    nixos-hardware.url = "github:NixOS/nixos-hardware";

    musnix.url = "github:musnix/musnix";
    musnix.inputs.nixpkgs.follows = "nixos";

    zen-browser.url = "github:0xc000022070/zen-browser-flake";
    zen-browser.inputs.nixpkgs.follows = "nixos";

    dms.url = "github:AvengeMedia/DankMaterialShell/stable";
    dms.inputs.nixpkgs.follows = "nixos-unstable";

    cantata.url = "github:nullobsi/cantata";
    cantata.inputs.nixpkgs.follows = "nixos";

    mpd-sima-gui.url = "github:arximboldi/mpd-sima-gui";
    mpd-sima-gui.inputs.nixpkgs.follows = "nixos";

    nori.url = "github:norifm/nori/v1.3.7"; # stable tags only; bump with nix/os/bump-nori
    nori.inputs.nixpkgs.follows = "nixos-unstable";

    media-logger.url = "github:arximboldi/media-logger";
    media-logger.inputs.nixpkgs.follows = "nixos";

    claudebox.url = "github:arximboldi/claudebox";
    claudebox.inputs.nixpkgs.follows = "nixos-unstable";

    llm-agents.url = "github:numtide/llm-agents.nix";
    llm-agents.inputs.nixpkgs.follows = "nixos-unstable";

    ai-jail.url = "github:akitaonrails/ai-jail";
    ai-jail.inputs.nixpkgs.follows = "nixos-unstable";

    # only for emacsWithPackagesFromUsePackage, see common/my-emacs.nix
    emacs-overlay.url = "github:nix-community/emacs-overlay";
    emacs-overlay.flake = false;
  };

  outputs = { self, nixos, nix-darwin, ... }@inputs: {
    darwinConfigurations = rec {
      # macbook pro (last intel gen)
      tyrell1 = nix-darwin.lib.darwinSystem {
        specialArgs = { inherit inputs; };
        modules = [
          ./tyrell0/darwin-configuration.nix
          {
            nixpkgs.hostPlatform = "x86_64-darwin";
            system.stateVersion = 4;
          }
          ./modules/darwin/system-defaults.nix
        ];
      };
      tyrell2 = nix-darwin.lib.darwinSystem {
        specialArgs = { inherit inputs; };
        modules = [
          ./tyrell0/darwin-configuration.nix
          {
            nixpkgs.hostPlatform = "aarch64-darwin";
            # ids.gids.nixbld = 350;
            system.stateVersion = 6;
          }
        ];
      };
    };

    nixosConfigurations = {
      # framework laptop with amd ai 300
      ce3 = nixos.lib.nixosSystem {
        system = "x86_64-linux";
        specialArgs = { inherit inputs; };
        modules = [
          ./ce3/configuration.nix
        ];
      };

      # nxt desktop
      ce2 = nixos.lib.nixosSystem {
        system = "x86_64-linux";
        specialArgs = { inherit inputs; };
        modules = [
          ./ce2/configuration.nix
        ];
      };

      # lenovo x1 carbon 5th gen
      ce1 = nixos.lib.nixosSystem {
        system = "x86_64-linux";
        specialArgs = { inherit inputs; };
        modules = [
          ./ce1/configuration.nix
        ];
      };
    };
  };
}
