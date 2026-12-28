{ ... }:
{
  programs.antigravity-cli = {
    enable = true;
    enableMcpIntegration = true;
    permissions = {
      deny = [ "command(git commit)" ];
    };
    skills = ../robot-friends/skills;
    context = {
      AGENTS = ''
        ${builtins.readFile ../robot-friends/browser-automation-context.md}

        ${builtins.readFile ../robot-friends/simplicity.md}
      '';
    };
  };
}
