{
  description = "Dotfiles galore!";

  inputs = {
    # Specify the source of Home Manager and Nixpkgs.
    nixpkgs.url = "github:nixos/nixpkgs/nixpkgs-unstable";

    home-manager = {
      url = "github:nix-community/home-manager";
      inputs.nixpkgs.follows = "nixpkgs";
    };

    crit = {
      url = "github:tomasz-tomczyk/crit";
      inputs.nixpkgs.follows = "nixpkgs";
    };

    learning-opportunities = {
      url = "github:DrCatHicks/learning-opportunities";
      flake = false;
    };

    pi = {
      url = "github:lukasl-dev/pi.nix";
      inputs.nixpkgs.follows = "nixpkgs";
    };
  };

  outputs =
    {
      nixpkgs,
      home-manager,
      crit,
      learning-opportunities,
      pi,
      ...
    }:
    let
      system = "aarch64-darwin";

      overlay = final: prev: {
        crit = crit.packages.${system}.crit;

        git-gclone = final.callPackage ./pkgs/git-gclone { };

        git-hclone = final.callPackage ./pkgs/git-hclone { };

        homebrew-sync = final.callPackage ./pkgs/homebrew-sync { };

        list-python-tests = final.callPackage ./pkgs/list-python-tests { };

        mypy-error-count-score = final.callPackage ./pkgs/mypy-error-count-score { };

        # source only
        inherit learning-opportunities;
      };

      pkgs = import nixpkgs {
        inherit system;
        overlays = [ overlay ];
      };

      mkProfile =
        profile:
        home-manager.lib.homeManagerConfiguration {
          inherit pkgs;

          modules = [
            ./home.nix
            ./modules/homebrew
            pi.homeModules.default
          ];

          extraSpecialArgs = { inherit profile; };
        };
    in
    {
      homeConfigurations = {
        home = mkProfile "home";
        work = mkProfile "work";
      };

      formatter.${system} = pkgs.nixfmt-tree;
    };
}
