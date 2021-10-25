{ }:
let
  platform = import ./reflex-platform {};
  pkgs = platform.nixpkgs;
  drv = import ./default.nix {};
  drvWithTools = drv.ghcjs.env.overrideAttrs (old: {
    buildInputs = old.buildInputs ++ [ pkgs.entr pkgs.ncurses ];
  });
in
  drvWithTools
