{pkgs ? import <nixpkgs> {}}:
   pkgs.stdenv.mkDerivation {
     name = "futhark-website";
     buildInputs = [
       pkgs.emscripten
       pkgs.cacert
       pkgs.curl
       pkgs.file
       pkgs.git
       pkgs.cabal-install
       pkgs.ghc
       pkgs.pkg-config
       pkgs.zlib
       pkgs.zlib.out
       pkgs.pdf2svg
     ];
   }

