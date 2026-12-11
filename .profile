# ~/.profile: executed by the command interpreter for login shells.
# This file is not read by bash(1), if ~/.bash_profile or ~/.bash_login
# exists.
# see /usr/share/doc/bash/examples/startup-files for examples.
# the files are located in the bash-doc package.

# the default umask is set in /etc/profile; for setting the umask
# for ssh logins, install and configure the libpam-umask package.
#umask 022

if locale -a | grep -i ja_JP.utf8 &>/dev/null; then
    export LC_ALL=ja_JP.utf8
fi
if which code &>/dev/null; then
    export EDITOR='code -w'
fi

# Load profiles for each environment (not managed in this repository)
if [ -d "$HOME/.config/profile.d" ]; then
    for i in "$HOME/.config/profile.d/"*.sh; do
        if [ -r $i ]; then
            . $i
        fi
    done
    unset i
fi

# if running bash
if [ -n "$BASH_VERSION" ]; then
    # include .bashrc if it exists
    if [ -f "$HOME/.bashrc" ]; then
        . "$HOME/.bashrc"
    fi
fi

# set PATH so it includes user's private bin if it exists
if [ -d "$HOME/bin" ] ; then
    PATH="$HOME/bin:$PATH"
fi

# set PATH so it includes user's private bin if it exists
if [ -d "$HOME/.local/bin" ] ; then
    PATH="$HOME/.local/bin:$PATH"
fi

# set PATH so it includes project's private bin
PATH=".venv/bin:$PATH"

# set PATH so it includes Rust environment variables
if [ -f "$HOME/.cargo/env" ] ; then
    . "$HOME/.cargo/env"
fi

# Remove trailing slash in XDG_RUNTIME_DIR (for WSL)
export XDG_RUNTIME_DIR="${XDG_RUNTIME_DIR%/}"

if [ -d "$HOME/.fly" ] ; then
    export FLYCTL_INSTALL="$HOME/.fly"
    export PATH="$FLYCTL_INSTALL/bin:$PATH"
fi

# if running on WSL
if which wslpath &>/dev/null; then
    export WIN_USER="$(powershell.exe '$env:USERNAME' </dev/null | sed -e 's/\r//g')"
    export WIN_HOME="$(wslpath "$(powershell.exe '$env:USERPROFILE' </dev/null | sed -e 's/\r//g')")"
fi

export ANSIBLE_ENABLE_TASK_DEBUGGER=yes
export ANSIBLE_COLLECTIONS_PATH=./.ansible/collections:~/.ansible/collections:/usr/share/ansible/collections
export ANSIBLE_ROLES_PATH=./.ansible/roles:~/.ansible/roles:/usr/share/ansible/roles:/etc/ansible/roles

# Import env:PLAYWRIGHT_AUTH_DIR from Windows
if dir_win=$(powershell.exe -NoProfile -Command '$env:PLAYWRIGHT_AUTH_DIR' </dev/null 2>/dev/null | tr -d '\r') && [ -n "$dir_win" ]; then
    export PLAYWRIGHT_AUTH_DIR=$(wslpath -u "$dir_win")
fi

# Set SSH_AUTH_SOCK to gpg-agent's SSH socket if available
# Fall back to starting a user-scoped ssh-agent instance otherwise
if [ -z "$SSH_AUTH_SOCK" ] || [ ! -S "$SSH_AUTH_SOCK" ]; then
    gpg_ssh_sock="$(gpgconf --list-dirs agent-ssh-socket 2>/dev/null)"

    if [ -n "$gpg_ssh_sock" ] && systemctl --user is-active --quiet gpg-agent-ssh.socket 2>/dev/null; then
        export SSH_AUTH_SOCK="$gpg_ssh_sock"
        export SSH_DEFAULT_KEY="$HOME/.ssh/id_gpg.pub"
    else
        mkdir -p "$XDG_RUNTIME_DIR/ssh"
        export SSH_AUTH_SOCK="$XDG_RUNTIME_DIR/ssh/agent.sock"
        export SSH_DEFAULT_KEY="$HOME/.ssh/id_ed25519"

        if ! pgrep -u "$USER" ssh-agent > /dev/null; then
            ssh-agent -a "$SSH_AUTH_SOCK" > /dev/null
        fi
    fi
fi
