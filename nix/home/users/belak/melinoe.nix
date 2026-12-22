{ pkgs, ... }:
{
  belak = {
    dotfiles.enable = true;
    dotfiles.symlink = true;
    apps.enable = true;
    dev.enable = true;
    emacs.enable = true;
    ghostty.enable = true;
    vscode.enable = true;
  };

  nixpkgs.allowedUnfree = [
    "claude-code"
  ];

  home.packages = with pkgs; [
    llm-agents.claude-code
    llm-agents.pi
    nodejs # npm is needed by pi

    neomutt
    pandoc
    typst
    typstyle
    tinymist

    my.senpai
  ];

  programs.starship = {
    enable = true;
  };

  # This value determines the Home Manager release that your
  # configuration is compatible with. This helps avoid breakage
  # when a new Home Manager release introduces backwards
  # incompatible changes.
  home.stateVersion = "25.11";
}
