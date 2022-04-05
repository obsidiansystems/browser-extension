{ }:
let
  platform = import ./reflex-platform {};
  pkgs = platform.nixpkgs;
  drv = import ./default.nix {};
  drvWithTools = drv.ghcjs.env.overrideAttrs (old: {
    nativeBuildInputs = (old.nativeBuildInputs or []) ++ [ pkgs.entr pkgs.cabal-install ];
    buildInputs = (old.buildInputs or []) ++ [ pkgs.ncurses ];
  });
in
  drvWithTools
