{ pkgs ? import <nixpkgs> {} }:

pkgs.mkShell {
  packages = with pkgs; [
    opam
    pkg-config
    gnumake
    gmp
    z3
    cvc5
  ];
  shellHook = ''
    export LD_LIBRARY_PATH=$LD_LIBRARY_PATH:${pkgs.gmp}/lib
    eval $(opam env)
  '';
}
