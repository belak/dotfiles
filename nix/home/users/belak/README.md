# belak home-manager configs

`kuja.nix` and `melinoe.nix` are applied through their NixOS and nix-darwin
hosts. `cid/` is standalone, as `homeConfigurations."deck@cid"`, and is
deployed with deploy-rs.

## cid (Steam Deck on SteamOS)

SteamOS owns the OS, kernel, drivers and Steam. Nix and home-manager only
manage the `deck` user's environment: CLI tools, Syncthing, and user-level
flatpaks. sshd setup is manual, and the config file lives here as
`cid/sshd.conf`.

### Bootstrap

From Desktop Mode, in Konsole:

1. Set a password for `deck` with `passwd`, since the installer and sshd
   setup need sudo.
2. Install upstream Nix with the NixOS installer's Steam Deck planner, which
   keeps `/nix` across SteamOS updates:

   ``` shell
   curl -sSfL https://channels.nixos.org/nix-latest/nix-installer | sh -s -- install steam-deck --enable-flakes
   ```

3. Add your public key to `~/.ssh/authorized_keys`, then enable sshd:

   ``` shell
   sudo systemctl enable --now sshd
   ```

4. From another machine, confirm key login works with
   `ssh deck@cid.elwert.dev`. Then install the drop-in, which disables
   password login and puts nix on PATH for non-interactive ssh:

   ``` shell
   scp nix/home/users/belak/cid/sshd.conf deck@cid.elwert.dev:
   ssh -t deck@cid.elwert.dev 'sudo install -m644 sshd.conf /etc/ssh/sshd_config.d/10-cid.conf && rm sshd.conf && sudo sshd -t && sudo systemctl reload sshd'
   ```

   sshd uses the first value it reads, so the file needs to sort before
   `99-archlinux.conf`.

### Deploy

From a checkout of this repo:

``` shell
nix develop -c deploy --remote-build .#cid
```

The build runs on the Deck, and the deploy rolls back if activation fails.
Generations are shared with home-manager, so `home-manager generations` on
the Deck lists them.

If the Deck's nix-daemon refuses the build because `deck` isn't trusted,
add `trusted-users = root deck` to `/etc/nix/nix.custom.conf` and run
`sudo systemctl restart nix-daemon`.

### Notes

- For fish, set Konsole's profile command to
  `/home/deck/.nix-profile/bin/fish`. This leaves the login shell alone, so
  Steam and SteamOS updates aren't affected.
- Flatpaks listed in `cid/default.nix` are installed per-user. Apps
  installed through Discover are system-wide and left alone.
- Syncthing's web UI is at <http://127.0.0.1:8384> on the Deck.
- After a SteamOS update, check that `nix --version` still works and that
  `/etc/ssh/sshd_config.d/10-cid.conf` is still there.
- To remove Nix: `/nix/nix-installer uninstall`.
