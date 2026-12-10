{pkgs ? import <nixpkgs> {}}:
pkgs.mkShell {
  packages = with pkgs; [
    fourmolu
    (pkgs.ghc.withPackages
      (pkgs: [pkgs.cabal-install]))
  ];
}
