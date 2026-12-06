{
  self,
  nixpkgs,
  disko,
  home-manager,
  darwin,
  nixos-hardware,
  ...
}:
{
  # mkNixosSystem is a convenience function for declaring a nixos system.
  mkNixosSystem =
    {
      modules,
      homeUsers ? { },
    }:
    nixpkgs.lib.nixosSystem {
      specialArgs = {
        inherit self;
        inherit nixos-hardware;
      };

      modules = [
        self.nixosModules.default
        disko.nixosModules.disko
        home-manager.nixosModules.default
        { home-manager.users = homeUsers; }
      ]
      ++ modules;
    };

  # mkDarwinSystem is a convenience function for declaring a nix-darwin system.
  mkDarwinSystem =
    {
      modules,
      homeUsers ? { },
    }:
    darwin.lib.darwinSystem {
      # We sometimes turn this on when testing against the nix-darwin master
      # branch. This is used to bypass a confidence check which makes sure
      # you're using a stable nixpkgs with stable nix-darwin.
      #
      #enableNixpkgsReleaseCheck = false;

      specialArgs = {
        inherit self;
      };

      modules = [
        self.darwinModules.default
        home-manager.darwinModules.default
        { home-manager.users = homeUsers; }
      ]
      ++ modules;
    };

  # mkHome is a convenience function for declaring a home-manager config.
  mkHome =
    {
      modules,
      system,
    }:
    home-manager.lib.homeManagerConfiguration {
      pkgs = nixpkgs.legacyPackages.${system};

      extraSpecialArgs = {
        inherit self;
      };

      modules = [
        self.homeModules.default
      ]
      ++ modules;
    };

  # mkHomeDeploy turns a standalone home-manager config into a deploy-rs
  # profile.
  mkHomeDeploy =
    homeConfig:
    let
      inherit (homeConfig.config.home) homeDirectory username;
    in
    {
      user = username;
      sshUser = username;
      # Share home-manager's own profile so its generations and rollback
      # still work.
      profilePath = "${homeDirectory}/.local/state/nix/profiles/home-manager";
      path = homeConfig.pkgs.deploy-rs.lib.activate.home-manager homeConfig;
    };
}
