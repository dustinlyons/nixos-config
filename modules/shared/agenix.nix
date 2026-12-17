{ pkgs, ... }:

# Silence age 1.4+'s post-quantum warning during agenix activation.
# agenix decrypts using SSH host/recovery keys (ssh-ed25519), which are not
# post-quantum, so age otherwise prints a warning for every secret on every
# rebuild. See `man age` / https://age-encryption.org/pq-warning.
let
  ageQuiet = pkgs.writeShellScript "age-agenix" ''
    export AGE_PQC_WARNINGS=SILENCE_I_KNOW_ITS_NOT_SAFE
    exec ${pkgs.age}/bin/age "$@"
  '';
in
{
  age.ageBin = "${ageQuiet}";
}
