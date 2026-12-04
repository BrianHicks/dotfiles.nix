{
  pkgs ? import <nixpkgs> { },
  dang-src,
  dang-nvim-src,
}:
let
  grammar = pkgs.tree-sitter.buildGrammar {
    language = "dang";
    version = "0.1.0"; # from treesitter/tree-sitter.json
    # the grammar lives in treesitter/ in the monorepo, and the parser is
    # checked in so there's no need to regenerate it
    src = pkgs.runCommand "tree-sitter-dang-src" { } ''
      mkdir $out
      cp -r ${dang-src}/treesitter/src $out/src
      cp ${dang-src}/treesitter/tree-sitter.json $out/tree-sitter.json
    '';
  };

  # queries come from the nvim plugin: the ones in vito/dang are just symlinks
  # into the zed submodule, and nvim capture names match helix best.
  queries =
    pkgs.runCommand "tree-sitter-dang-queries"
      {
        nativeBuildInputs = [ pkgs.gnused ];
      }
      ''
        mkdir -p $out/queries
        cp -r ${dang-nvim-src}/queries/dang $out/queries/dang
        chmod -R u+w $out

        # dang.nvim's query files use the neovim-only `#offset!` and `#trim!`
        # predicates. helix rejects unknown predicates, and a single one makes it
        # throw away the whole query file silently (even `hx --health` reports
        # the queries as fine), leaving the language with no highlighting at all.
        # The predicates are one-liners taking only captures and numbers, so they
        # strip cleanly and the enclosing patterns stay valid.
        sed -i -E 's/\(#(offset|trim)![^)]*\)//g' $out/queries/dang/*.scm

        # fail loudly if the regex misses one
        if grep -nE '#(offset|trim)!' $out/queries/dang/*.scm; then
          echo "queries still contain unsupported neovim predicates" >&2
          exit 1
        fi
      '';
in

# helix runtime layout: grammars/<language>.so + queries/<language>/*.scm
pkgs.linkFarm "tree-sitter-dang-helix-runtime" {
  "grammars/dang.so" = "${grammar}/parser";
  "queries/dang" = "${queries}/queries/dang";
}
