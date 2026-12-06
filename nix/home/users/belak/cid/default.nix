# Steam Deck on stock SteamOS: home-manager only, as the "deck" user. Setup
# notes: ../README.md.
{ pkgs, ... }:
{
  belak = {
    username = "deck";
    dotfiles.enable = true;
  };

  # CLI tools and flatpaks only; we don't want any confusion with the SteamOS
  # graphics stack.
  targets.genericLinux = {
    enable = true;
    gpu.enable = false;
  };

  # Elsewhere fish comes from the system config; ~/.config/fish is symlinked
  # from the dotfiles, so this skips programs.fish.
  home.packages = [ pkgs.fish ];

  # A user service, so it keeps syncing in Game Mode. Devices and folders are
  # managed from the web UI.
  services.syncthing.enable = true;

  # User installs; leave Discover's system installs alone.
  services.flatpak = {
    enable = true;
    packages = [
      "com.github.tchx84.Flatseal"
      "com.moonlight_stream.Moonlight"
      "net.davidotek.pupgui2" # ProtonUp-Qt
      "org.libretro.RetroArch"
    ];
    update.auto.enable = true;
  };

  home.stateVersion = "27.05";
}
