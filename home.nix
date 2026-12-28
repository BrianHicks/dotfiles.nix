{
  profile,
  pkgs,
  ...
}:

{
  # Home Manager needs a bit of information about you and the paths it should
  # manage.
  home.username = "brianhicks";
  home.homeDirectory = "/Users/brianhicks";

  # This value determines the Home Manager release that your configuration is
  # compatible with. This helps avoid breakage when a new Home Manager release
  # introduces backwards incompatible changes.
  #
  # You should not change this value, even if you update Home Manager. If you do
  # want to update the value, then make sure to first check the Home Manager
  # release notes.
  home.stateVersion = "25.11"; # Please read the comment before changing.

  imports =
    let
      profileImports =
        if profile == "home" then
          [
            ./dotfiles/backrest
            ./dotfiles/bambu-studio
            ./dotfiles/gh
            ./dotfiles/nomad
            ./dotfiles/signal
            ./dotfiles/steam
          ]
        else if profile == "work" then
          [
            ./dotfiles/antigravity
            ./dotfiles/claude-code
            ./dotfiles/mcp-work
            ./dotfiles/mypy-type-work
            ./dotfiles/podman-desktop
          ]
        else
          [ ];
      commonImports = [
        ./dotfiles/1password
        ./dotfiles/anki
        ./dotfiles/chromium
        ./dotfiles/codebook
        ./dotfiles/container
        ./dotfiles/dictation
        ./dotfiles/diffoscope
        ./dotfiles/difftastic
        ./dotfiles/direnv
        ./dotfiles/discord
        ./dotfiles/docker-desktop
        ./dotfiles/dropbox
        ./dotfiles/dust
        ./dotfiles/element
        ./dotfiles/fzf
        ./dotfiles/ghostty
        ./dotfiles/git
        ./dotfiles/glab
        ./dotfiles/gpg
        ./dotfiles/graphviz
        ./dotfiles/helix
        ./dotfiles/hyperfine
        ./dotfiles/jj
        ./dotfiles/json
        ./dotfiles/kitty
        ./dotfiles/k9s
        ./dotfiles/lazygit
        ./dotfiles/lf
        ./dotfiles/mergiraf
        ./dotfiles/mise
        ./dotfiles/nix
        ./dotfiles/obsidian
        ./dotfiles/omnifocus
        ./dotfiles/pi
        ./dotfiles/pv
        ./dotfiles/python
        ./dotfiles/raycast
        ./dotfiles/ripgrep
        ./dotfiles/robot-friends
        ./dotfiles/slack
        ./dotfiles/spotify
        ./dotfiles/tofu
        ./dotfiles/tree
        ./dotfiles/watch
        ./dotfiles/xz
        ./dotfiles/zed
        ./dotfiles/zellij
        ./dotfiles/zoom
        ./dotfiles/zoxide
        ./dotfiles/zsh
        ./dotfiles/zstd
      ];
    in
    commonImports ++ profileImports;

  home.shellAliases = {
    # Home-manager commands
    hm = "home-manager";
    hms = "home-manager switch --flake $HOME/code/BrianHicks/dotfiles.nix#${profile}";
    hmb = "home-manager build --flake $HOME/code/BrianHicks/dotfiles.nix#${profile}";
    hmn = "home-manager news --flake $HOME/code/BrianHicks/dotfiles.nix#${profile}";
  };

  nix.package = pkgs.nix;

  # Let Home Manager install and manage itself.
  programs.home-manager.enable = true;
}
