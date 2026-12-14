{ ... }:
{
  programs.ghostty = {
    enable = true;
    enableZshIntegration = true;

    settings = {
      theme = "Adwaita Dark";
      macos-option-as-alt = true;
    };

    package = null; # Managed by homebrew
  };

  homebrew.formulae = [ "ghostty" ];
}
