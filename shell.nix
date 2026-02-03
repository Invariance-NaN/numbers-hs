{ pkgs ? import <nixpkgs> {} }:
pkgs.mkShellNoCC {
  packages = [
    (pkgs.haskellPackages.ghcWithPackages (ps: [ ps.cabal-install ]))
    pkgs.haskell-language-server
  ];
}
