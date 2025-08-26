# this is for lts whose ghc is not in nix
# but still slow compiling ghc
let
  pkgs = import <nixpkgs> { };
in
pkgs.buildFHSEnv {
  name = "fhs";
  targetPkgs =
    pkgs: with pkgs; [
      haskellPackages.stack
      gcc
      gmp
      ncurses
    ];
  runScript = pkgs.writeScript "init.sh" ''
    export LD_LIBRARY_PATH=/usr/lib
    exec bash
  '';
}
