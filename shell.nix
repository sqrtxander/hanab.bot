{pkgs ? import <nixpkgs> {}}:
pkgs.mkShell {
  packages = [
    (pkgs.ghc.withPackages
      (pkgs: [pkgs.cabal-install]))
  ];
}
