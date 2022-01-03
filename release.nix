{ }:
let manifestv2 = import ./default.nix { manifest = ./assets/manifest-v2.json; };
    manifestv3 = import ./default.nix { manifest = ./assets/manifest-v3.json; };
    platform = import ./reflex-platform {};
    r = platform.nixpkgs.lib.recurseIntoAttrs;
in r
  { v2 = r manifestv2;
    v3 = r manifestv3;
    shell = import ./shell.nix {};
  }
