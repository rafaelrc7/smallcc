{
  pkgs ? import <nixpkgs> { },
  haskellPackages ? (import <nixpkgs> { }).haskellPackages,
  devTools ? true,
}:
let
  haskell = haskellPackages.extend (
    final: prev: { smallcc = pkgs.callPackage ./default.nix { inherit haskellPackages; }; }
  );
in
haskell.shellFor {
  packages = p: [ p.smallcc ];
  nativeBuildInputs = [
    pkgs.gcc
    (haskell.ghc.withPackages (p: [
      haskell.cabal-install
    ]))
  ]
  ++ pkgs.lib.optionals devTools [
    (haskell.ghc.withPackages (p: [
      p.ghci-dap
      p.haskell-dap
      p.haskell-language-server
      p.hlint
      p.stylish-haskell
    ]))
  ];
}
