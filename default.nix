{ manifest ? ./assets/manifest.json
, images ? ./assets/images }:
let
  platform = import ./reflex-platform {};
  hsPkgs = platform.ghcjs.callCabal2nix "browser-extension" (platform.filterGit ./.) {};
  pkgs = platform.nixpkgs;
in
  { extension = pkgs.runCommand "mk-extension" {} ''
      mkdir $out
      ln -s ${hsPkgs}/bin/*.jsexe $out/
      cp ${manifest} $out/manifest.json
      cp ${./assets/content.js} $out/content.js
      ln -s ${images} $out/images
    '';
    ghcjs = hsPkgs;
    ghc = platform.ghc.callCabal2nix "browser-extension" (platform.filterGit ./.) {};
  }
