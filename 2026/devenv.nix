{ inputs, pkgs, ... }:

{
  packages = [
    inputs.jank.packages.${pkgs.stdenv.hostPlatform.system}.jank-release
    pkgs.leiningen
    pkgs.just
  ];
  languages.elixir.enable = true;
  cachix.pull = [ "jank-lang" ];
}
