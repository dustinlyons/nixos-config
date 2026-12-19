{
  self,
  inputs,
  pkgs,
  lib,
}:

import ../tests {
  inherit
    self
    inputs
    pkgs
    lib
    ;
}
