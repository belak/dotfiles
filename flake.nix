# Configures personal systems, packages, and development shells.
{
  description = "Belak's Polyglot Nix configuration";

  inputs = {
    nixpkgs.url = "github:nixos/nixpkgs/nixos-unstable";
    nixpkgs-stable.url = "github:nixos/nixpkgs/nixos-26.05";

    nixos-hardware = {
      url = "github:NixOS/nixos-hardware";
      inputs.nixpkgs.follows = "nixpkgs";
    };

    flake-parts = {
      url = "github:hercules-ci/flake-parts";
      inputs.nixpkgs-lib.follows = "nixpkgs";
    };

    nix-vscode-extensions = {
      url = "github:nix-community/nix-vscode-extensions";
      inputs.nixpkgs.follows = "nixpkgs";
    };

    disko = {
      url = "github:nix-community/disko";
      inputs.nixpkgs.follows = "nixpkgs";
    };

    emacs-overlay = {
      url = "github:nix-community/emacs-overlay";
      inputs.nixpkgs.follows = "nixpkgs";
      inputs.nixpkgs-stable.follows = "nixpkgs-stable";
    };

    home-manager = {
      url = "github:nix-community/home-manager";
      inputs.nixpkgs.follows = "nixpkgs";
    };

    darwin = {
      url = "github:LnL7/nix-darwin";
      inputs.nixpkgs.follows = "nixpkgs";
    };

    llm-agents = {
      url = "github:numtide/llm-agents.nix";
      inputs.nixpkgs.follows = "nixpkgs";
    };

    deploy-rs = {
      url = "github:serokell/deploy-rs";
      inputs.nixpkgs.follows = "nixpkgs";
    };

    nix-flatpak.url = "github:gmodena/nix-flatpak";
  };

  outputs =
    inputs@{
      self,
      nixpkgs,
      flake-parts,
      ...
    }:
    let
      myLib = import ./nix/lib.nix inputs;
    in

    flake-parts.lib.mkFlake { inherit inputs; } {
      systems = nixpkgs.lib.systems.flakeExposed;

      flake = {
        lib = myLib;

        darwinModules.default = import ./nix/darwin/modules;
        homeModules.default = import ./nix/home/modules;
        nixosModules.default = import ./nix/nixos/modules;

        overlays = import ./nix/overlays.nix inputs;

        darwinConfigurations = {
          "melinoe" = myLib.mkDarwinSystem {
            modules = [
              ./nix/darwin/hosts/melinoe.nix
              ./nix/darwin/users/belak
            ];
            homeUsers = {
              belak = ./nix/home/users/belak/melinoe.nix;
            };
          };
        };

        nixosConfigurations = {
          # Intel MacBook Pro (2020)
          "kuja" = myLib.mkNixosSystem {
            modules = [
              ./nix/nixos/hosts/kuja
              ./nix/nixos/users/belak
            ];
            homeUsers = {
              belak = ./nix/home/users/belak/kuja.nix;
            };
          };
        };

        # There are some things nixos and nix-darwin can't provide; for everything
        # else there's home-manager.
        homeConfigurations = {
          # Steam Deck OLED running SteamOS
          "deck@cid" = myLib.mkHome {
            system = "x86_64-linux";
            modules = [
              ./nix/home/users/belak/cid
              inputs.nix-flatpak.homeManagerModules.nix-flatpak
            ];
          };
        };

        deploy.nodes = {
          cid = {
            hostname = "cid.elwert.dev";
            profiles.home = myLib.mkHomeDeploy self.homeConfigurations."deck@cid";
          };
        };
      };

      perSystem =
        {
          pkgs,
          system,
          config,
          lib,
          ...
        }:
        {
          _module.args.pkgs = inputs.nixpkgs.legacyPackages.${system};

          devShells.default = pkgs.mkShell {
            packages = [ pkgs.deploy-rs ];
          };

          formatter = pkgs.treefmt.withConfig {
            runtimeInputs = [ pkgs.nixfmt ];

            settings = {
              # Log level for files treefmt won't format
              on-unmatched = "info";

              # Configure nixfmt for .nix files
              formatter.nixfmt = {
                command = "nixfmt";
                includes = [ "*.nix" ];
              };
            };
          };
        };
    };
}
