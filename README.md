# dotfiles

Setup an environment for develop.

## Usage

```bash
./setup
```

Note:
- Dotfiles are symbolic link to this project.

## Windows (WSL only)

`setup.d/02-windows.sh` copies the git config to the Windows home directory.
The files are overwritten on every `./setup`; edit them in this repository.

Commits on Windows are signed with a plain SSH key (`gpg.format = ssh`).
The key is not managed by this repository. Create it manually:

1. `ssh-keygen -t ed25519` in PowerShell (saved as `~/.ssh/id_ed25519`).
2. Set the `OpenSSH Authentication Agent` service to start automatically, then `ssh-add` the key.
3. Register the public key on GitHub twice: as an `Authentication Key` and as a `Signing Key`.
