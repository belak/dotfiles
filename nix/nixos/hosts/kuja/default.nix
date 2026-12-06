{
  config,
  lib,
  pkgs,
  nixos-hardware,
  ...
}:

{
  imports = [
    # Include the results of the hardware scan.
    ./hardware-configuration.nix

    # This is arguably hardware-related
    nixos-hardware.nixosModules.apple-t2
  ];

  networking = {
    hostName = "kuja";
    domain = "elwert.dev";
  };

  # Enable touchBar support. Due to a hardware quirk, this shuts down on
  # suspend but never starts up on resume, so we have to manually configure
  # that.
  hardware.apple.touchBar.enable = true;
  hardware.apple.touchBar.settings = {
    FontTemplate = "Monaspace Neon:bold";
    # Show media icons by default; hold Fn for F-keys.
    MediaLayerDefault = true;
  };
  # tiny-dfr runs as a system service, so it needs the font system-wide.
  fonts.packages = [ pkgs.monaspace ];
  systemd.services.tiny-dfr = {
    wantedBy = [ "suspend.target" ];
    after = [ "suspend.target" ];
  };

  # Community Hydra cache from the t2linux wiki FAQ; avoids rebuilding linux-t2.
  nix.settings = {
    substituters = [ "https://cache.soopy.moe" ];
    trusted-public-keys = [
      "cache.soopy.moe-1:0RZVsQeR+GOh0VQI9rvnHz55nVXkFardDqfm4+afjPo="
    ];
  };

  # That cache builds linux-t2 against stable nixpkgs, so build it from stable
  # too to keep getting cache hits.
  boot.kernelPackages = lib.mkForce (
    pkgs.stable.linuxPackagesFor (
      pkgs.stable.callPackage "${nixos-hardware}/apple/t2/pkgs/linux-t2" { }
    )
  );
  # Unstable reads these defaults from kernel attrs stable kernels lack.
  hardware.deviceTree.enable = false;
  system.boot.loader.kernelFile = pkgs.stable.stdenv.hostPlatform.linux-kernel.target;

  belak = {
    gnome.enable = true;
  };

  programs.firefox.enable = true;

  # List packages installed in system profile.
  # You can use https://search.nixos.org/ to find more packages (and options).
  environment.systemPackages = with pkgs; [
    git
    htop
    ghostty
    neovim
  ];

  # List services that you want to enable:

  # Enable the OpenSSH daemon.
  services.openssh.enable = true;

  # This option defines the first version of NixOS you have installed on this particular machine,
  # and is used to maintain compatibility with application data (e.g. databases) created on older NixOS versions.
  #
  # Most users should NEVER change this value after the initial install, for any reason,
  # even if you've upgraded your system to a new NixOS release.
  #
  # This value does NOT affect the Nixpkgs version your packages and OS are pulled from,
  # so changing it will NOT upgrade your system - see https://nixos.org/manual/nixos/stable/#sec-upgrading for how
  # to actually do that.
  #
  # This value being lower than the current NixOS release does NOT mean your system is
  # out of date, out of support, or vulnerable.
  #
  # Do NOT change this value unless you have manually inspected all the changes it would make to your configuration,
  # and migrated your data accordingly.
  #
  # For more information, see `man configuration.nix` or https://nixos.org/manual/nixos/stable/options#opt-system.stateVersion .
  system.stateVersion = "26.05"; # Did you read the comment?
}
