{
  nixpkgs-stable,
  llm-agents,
  emacs-overlay,
  nix-vscode-extensions,
  deploy-rs,
  ...
}:
{
  additions = final: _prev: {
    my = final.lib.packagesFromDirectoryRecursive {
      callPackage = final.callPackage;
      directory = ./pkgs;
    };
  };

  llm-agents = llm-agents.overlays.shared-nixpkgs;

  emacs = emacs-overlay.overlays.default;

  # deploy-rs's lib, with its binary (deploy-rs.deploy-rs) taken from nixpkgs
  # so it comes from the cache rather than building from source.
  deploy-rs = final: prev: {
    deploy-rs = {
      inherit (prev) deploy-rs;
      inherit ((deploy-rs.overlays.default final prev).deploy-rs) lib;
    };
  };

  # Escape hatch for packages broken on unstable.
  stable = final: _prev: {
    stable = import nixpkgs-stable {
      # Only carry over the unfree predicate; the full config has options
      # stable nixpkgs doesn't accept.
      config = { inherit (final.config) allowUnfreePredicate; };
      inherit (final.stdenv.hostPlatform) system;
    };
  };

  vscode = final: _prev: {
    community-vscode-extensions = nix-vscode-extensions.extensions.${final.stdenv.hostPlatform.system};
  };
}
