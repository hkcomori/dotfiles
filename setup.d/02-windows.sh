#!/usr/bin/env -S bash -eu -o pipefail

# Run on WSL only
which wslpath &>/dev/null || exit 0

WSL_USERPROFILE_DIR="$(wslpath "$(
  powershell.exe -Command '$env:USERPROFILE' \
  | sed -e 's/\r//g'
)")"

echo [Install git config for Windows]

# Shared with WSL
mkdir -pv "${WSL_USERPROFILE_DIR}/.config/git"
cp -v \
    .config/git/config \
    .config/git/hkcomori.conf \
    .config/git/windows.conf \
    "${WSL_USERPROFILE_DIR}/.config/git/"

# Windows only (overrides the shared configuration)
cp -v windows/.gitconfig "${WSL_USERPROFILE_DIR}/.gitconfig"
