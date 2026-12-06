{ pkgs, config, ... }:
let
  ifTheyExist = groups: builtins.filter (group: builtins.hasAttr group config.users.groups) groups;
  extraGroups = ifTheyExist [ "networkmanager" ];
in
{
  users.users.belak = {
    home = "/home/belak";
    isNormalUser = true;
    # Provisioned by hand on each machine; see README.md in this directory.
    hashedPasswordFile = "/etc/secrets/belak-password";
    description = "Kaleb Elwert";
    extraGroups = [
      "cdrom"
      "wheel"
      "dialout"
    ]
    ++ extraGroups;
    shell = pkgs.fish;

    # subuid and subgid allows podman to work as expected.
    subUidRanges = [
      {
        startUid = 100000;
        count = 65536;
      }
    ];
    subGidRanges = [
      {
        startGid = 100000;
        count = 65536;
      }
    ];
  };

  # With mutableUsers off, a missing password file locks the account, so refuse
  # to switch without it.
  system.preSwitchChecks.belakPasswordFile = ''
    f=${config.users.users.belak.hashedPasswordFile}
    if [ ! -s "$f" ]; then
      echo "$f is missing or empty; see nix/nixos/users/belak/README.md" >&2
      exit 1
    fi
  '';
}
