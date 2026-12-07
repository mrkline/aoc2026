# Import the nixpkgs-unstable revision that ~/nixos/flake.lock pins.
# Then this GHC is the same store path as the system GHC,
# and it follows the system when ~/nixos updates.
let
  lock = builtins.fromJSON (builtins.readFile ~/nixos/flake.lock);
  unstable = import (builtins.fetchTree lock.nodes.nixpkgs-unstable.locked) {};
  # Keep this in sync with `hs` in ~/nixos/configuration.nix.
  hs = unstable.haskell.packages.ghc9124;
in unstable.mkShell {
  packages = [
    (hs.ghcWithPackages (p: with p; [
      bytestring
      containers
      linear
      text
      transformers
      unordered-containers
      vector
    ]))
  ];
}
