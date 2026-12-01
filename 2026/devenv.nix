{ inputs, pkgs, ... }:

{
  packages = [
    inputs.jank.packages.${pkgs.stdenv.hostPlatform.system}.jank-release
    pkgs.leiningen
    pkgs.just
  ];
  cachix.pull = [ "jank-lang" ];
}
