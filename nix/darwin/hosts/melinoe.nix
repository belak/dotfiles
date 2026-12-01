{
  self,
  config,
  lib,
  pkgs,
  ...
}:

{
  nixpkgs.hostPlatform = lib.mkDefault "aarch64-darwin";

  system.primaryUser = "belak";

  # Unfortunately we can't set these in the common module without an option
  # because the management policy on my work laptop doesn't work with it
  # as expected.
  system.defaults.screensaver = {
    askForPassword = true;
    # TODO: this doesn't seem to work, so we have to set it manually
    askForPasswordDelay = 5;
  };

  homebrew = {
    casks = [
      "adobe-digital-editions"
      "blackhole-2ch"
      "calibre"
      "inkscape"
      "modrinth"
      "orcaslicer"
      "prusaslicer"

      # I ran into more crashes with Prism Launcher when running in NixOS, so we
      # just use homebrew for now.
      "prismlauncher"
    ];

    # See nix/darwin/modules/common.nix — disabled until
    # nix-darwin/nix-darwin#1668 lands.
    masApps = lib.mkIf false {
      "Logic Pro" = 634148309;
      "MediaInfo" = 510620098;
      "Meta" = 558317092;
      "Mp3tag" = 1532597159;

      # Stuff I'm trying out
      MusicBox = 1614730313;
    };
  };

  # Used for backwards compatibility, please read the changelog before changing.
  # $ darwin-rebuild changelog
  system.stateVersion = 5;
}
