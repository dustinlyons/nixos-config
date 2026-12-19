# Overlays

Any `.nix` file (or subdirectory containing `default.nix`) placed in this directory is automatically loaded into `nixpkgs.overlays` by `modules/shared/default.nix`.

## Example

Create `overlays/10-example.nix`, stage it with `git add overlays/10-example.nix`, and run `nix run .#verify`:

```nix
_final: prev: {
  # Override or patch a package:
  # hello = prev.hello.overrideAttrs (old: { ... });
}
```
