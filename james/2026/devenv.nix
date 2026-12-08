{
  pkgs,
  lib,
  config,
  inputs,
  ...
}:

{
  packages = [
    pkgs.bacon
  ];
  languages.rust = {
    enable = true;
    channel = "nixpkgs";
  };
}
