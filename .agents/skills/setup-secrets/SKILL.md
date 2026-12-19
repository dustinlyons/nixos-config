---
name: setup-secrets
description: Enable declarative agenix secrets management with a private nix-secrets repository while preventing raw secrets or private keys from leaking.
---

# Setup Declarative Secrets with `agenix`

Use this skill when the user wants to manage SSH keys, API tokens, or credentials declaratively with `agenix`.

## Security Guardrails

- **Never** ask the user to paste raw secrets, private keys, or passwords into chat or into this repository.
- **Never** commit unencrypted secret files to git.
- All encrypted `.age` files live in a separate **private** GitHub repository (`nix-secrets`).

## Step 1: Create or Verify SSH/Age Keys

Check whether the user already has `~/.ssh/id_ed25519` (GitHub access) and `~/.ssh/id_ed25519_agenix` (secret encryption/decryption):

```bash
nix run .#keys -- check
```

If missing, guide the user to generate them:

```bash
nix run .#keys -- create
```

Remind the user to add `~/.ssh/id_ed25519.pub` to their GitHub account so Nix can fetch their private `nix-secrets` repository over SSH.

## Step 2: Create the Private `nix-secrets` Repository

Have the user create a **private** GitHub repository named `nix-secrets` containing a `secrets.nix` file at its root mapping `.age` filenames to their public key (`cat ~/.ssh/id_ed25519_agenix.pub`):

```nix
let
  userKey = "ssh-ed25519 AAAA...your-agenix-public-key...";
in
{
  "example-secret.age".publicKeys = [ userKey ];
}
```

Then let the user encrypt their first secret **directly in their own terminal** (not in chat):

```bash
cd /path/to/nix-secrets
EDITOR=vim nix run github:ryantm/agenix -- -e example-secret.age
git add secrets.nix example-secret.age
git commit -m "Add example secret"
git push
```

## Step 3: Wire `nix-secrets` into This Repository

1. Uncomment the `secrets` input in `flake.nix` and set the user's GitHub username:
   ```nix
   secrets = {
     url = "git+ssh://git@github.com/<github-user>/nix-secrets.git";
     flake = false;
   };
   ```
2. Set `features.secrets = true;` in `user.nix`.
3. Declare the secret in `modules/shared/secrets.nix`:
   ```nix
   age.secrets."example-secret" = {
     file = "${inputs.secrets}/example-secret.age";
     path = "${homeDir}/.secrets/example-secret";
     mode = "600";
     owner = userConfig.username;
   };
   ```
4. Update the flake lock to pin the new `secrets` input:
   ```bash
   nix flake lock --update-input secrets
   ```

## Step 4: Verify

```bash
nix run .#verify
nix run .#diff
```

Once verified, ask the user for confirmation before running `nix run .#build-switch`.
