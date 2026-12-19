# /etc/skel/.bashrc
#
# This file is sourced by all *interactive* bash shells on startup,
# including some apparently interactive shells such as scp and rcp
# that can't tolerate any output.  So make sure this doesn't display
# anything or bad things will happen !


# SSH agent.
# Local graphical session: use gcr-ssh-agent (gnome-keyring). Its passphrases
# are stored in the login keyring, which GDM unlocks at login, so no prompt.
# Remote (SSH) or VT login: use the forwarded agent if there is one, else the
# systemd user ssh-agent.service socket (keys are added on first use via
# AddKeysToAgent yes in ~/.ssh/config).
# The gcr socket is socket-activated by systemd and exists even with no
# graphical login (e.g. after a remote reboot), but gcr can only ask for a
# passphrase through a GUI prompter, so it must not be used over SSH.
_gcr_sock="${XDG_RUNTIME_DIR}/gcr/ssh"
_ssh_sock="${XDG_RUNTIME_DIR}/ssh-agent.socket"
if [[ -n $SHPOOL_SESSION_NAME ]]; then
    :   # inside shpool: SSH_AUTH_SOCK is shpool's link to the attaching client's
        # agent; the link is created only after shell startup, so no -S test here
elif [[ -n $SSH_CONNECTION && -S $SSH_AUTH_SOCK && $SSH_AUTH_SOCK != "$_gcr_sock" ]]; then
    :   # forwarded agent (ssh -A) or systemd ssh-agent inherited from parent shell
# Graphical login: niri-session (and GDM) run a login shell *before* the
# compositor sets WAYLAND_DISPLAY, so also accept XDG_SESSION_TYPE. Without
# this, SSH_AUTH_SOCK would point to ssh-agent.service and systemctl
# import-environment would push it to every app (Emacs/agent-shell), hiding gcr's keys.
elif [[ -z $SSH_CONNECTION && -S $_gcr_sock && ( -n ${WAYLAND_DISPLAY}${DISPLAY} || $XDG_SESSION_TYPE == wayland || $XDG_SESSION_TYPE == x11 ) ]]; then
    export SSH_AUTH_SOCK="$_gcr_sock"
elif [[ -S $_ssh_sock ]]; then
    export SSH_AUTH_SOCK="$_ssh_sock"
fi
unset _gcr_sock _ssh_sock

# Attach SSH, shpool, and non-interactive shells to the systemd user D-Bus bus
if [[ -z "${XDG_RUNTIME_DIR:-}" && -d "/run/user/${UID}" ]]; then
    export XDG_RUNTIME_DIR="/run/user/${UID}"
fi
if [[ -z "${DBUS_SESSION_BUS_ADDRESS:-}" && -S "${XDG_RUNTIME_DIR:-}/bus" ]]; then
    export DBUS_SESSION_BUS_ADDRESS="unix:path=${XDG_RUNTIME_DIR}/bus"
fi

# Test for an interactive shell.  There is no need to set anything
# past this point for scp and rcp, and it's important to refrain from
# outputting anything in those cases.
if [[ $- != *i* ]] ; then
    # Shell is non-interactive.  Be done now!
    return
fi

# Put your fun stuff here.
# Let gpg-agent's pinentry prompt on this terminal (needed over SSH).
export GPG_TTY=$(tty)

# Unlock the default login keyring once per boot/linger for remote interactive shells
if [[ ( -n "${SSH_CONNECTION:-}" || -n "${SHPOOL_SESSION_NAME:-}" ) && -t 0 && -S "${XDG_RUNTIME_DIR:-}/bus" ]]; then
    dbus-update-activation-environment --systemd DBUS_SESSION_BUS_ADDRESS >/dev/null 2>&1
    if busctl --user get-property org.freedesktop.secrets \
        /org/freedesktop/secrets/aliases/default \
        org.freedesktop.Secret.Collection Locked 2>/dev/null | grep -q 'b true'; then
        IFS= read -rsp "Unlock login keyring for $(hostname -s): " _kr_pw
        echo
        if [[ -n "${_kr_pw}" ]]; then
            printf '%s' "${_kr_pw}" | gnome-keyring-daemon --unlock >/dev/null
        fi
        unset _kr_pw
    fi
fi

# Enable checkwinsize so that bash will check the terminal size when
shopt -s checkwinsize

# Disable completion when the input buffer is empty.  i.e. Hitting tab
# and waiting a long time for bash to expand all of $PATH.
shopt -s no_empty_cmd_completion

# History
HISTDIR="$HOME/Desktop/.bash_history"
HISTHOST="${HOSTNAME%%.*}"
HISTFILE="$HISTDIR/$HISTHOST.history"
HISTSIZE=5000000
HISTFILESIZE=5000000
HISTCONTROL=ignoreboth:erasedups
HISTIGNORE='history:hibernate:exit:rm*:cd*:more*:ls'
shopt -s histappend cmdhist

[[ -d $HISTDIR ]] || mkdir -p -- "$HISTDIR"
[[ -e $HISTFILE ]] || : > "$HISTFILE"

__hist_sig() {
    stat -c '%n %s %Y' -- "$HISTDIR"/*.history 2>/dev/null
}

__hist_reload() {
    local merged="${XDG_RUNTIME_DIR:-/tmp}/bash-history-$$"
    local -a files=()
    local f
    for f in "$HISTDIR"/*.history; do
        [[ -f $f && $f != *sync-conflict* && $f != "$HISTFILE" ]] && files+=("$f")
    done
    files+=("$HISTFILE")
    cat -- "${files[@]}" | tac | awk 'NF && !seen[$0]++' | tac > "$merged"
    history -c
    history -r "$merged"
    rm -f -- "$merged"
}

__hist_sync() {
    local sig
    sig=$(__hist_sig)
    history -a
    [[ $sig == "$__HIST_SIG" ]] || __hist_reload
    __HIST_SIG=$(__hist_sig)
}

hist-compact() {
    local tmp="${XDG_RUNTIME_DIR:-/tmp}/bash-history-compact-$$"
    history -a
    tac -- "$HISTFILE" | awk 'NF && !seen[$0]++' | tac > "$tmp" && cat -- "$tmp" > "$HISTFILE"
    rm -f -- "$tmp"
    __HIST_SIG=
}

[[ $PROMPT_COMMAND == *__hist_sync* ]] || PROMPT_COMMAND="__hist_sync${PROMPT_COMMAND:+; $PROMPT_COMMAND}"

#autocd
shopt -s autocd

# exit child process in shpool
shopt -s huponexit

#------------------------------
# Alias
[ -f "$HOME/.aliases" ] && source "$HOME/.aliases"

# Dir colors
# LS_COLORS="$(vivid generate solarized-dark)"
# export LS_COLORS

# PATH
PATH=$PATH:$HOME/.local/bin:$HOME/.cargo/bin:$HOME/.local/python/bin

#------------------------------
# Functions
#------------------------------

#mkdir cd
mkcd ()
{
  mkdir -p -- "$1" && cd -P -- "$1"
}

#----------------------------------------
## fzf
eval "$(fzf --bash)"

# Use ~~ as the trigger sequence instead of the default **
export FZF_COMPLETION_TRIGGER='~~'

# Options to fzf command
export FZF_COMPLETION_OPTS='--border --info=inline'

# Use fd (https://github.com/sharkdp/fd) instead of the default find
# command for listing path candidates.
# - The first argument to the function ($1) is the base path to start traversal
# - See the source code (completion.{bash,zsh}) for the details.
_fzf_compgen_path() {
  fd --hidden --follow --exclude ".git" . "$1"
}

# Use fd to generate the list for directory completion
_fzf_compgen_dir() {
  fd --type d --hidden --follow --exclude ".git" . "$1"
}

#------------------------------
# Prompt
#------------------------------
PS1='\[\e[0;34m\][\[\e[01;33m\]\u\[\e[0;31m\]@\[\e[01;33m\]\h\[\e[01;35m\] \W\[\e[0;36m\]]\[\e[m\] \$ '

toggle-theme() {
    local pointer="$HOME/.config/alacritty/active_theme.toml"
    local theme_dir="$HOME/.config/alacritty/themes/themes"

    local light="$theme_dir/modus_operandi.toml"
    local dark="$theme_dir/modus_vivendi.toml"

    local current=$(gsettings get org.gnome.desktop.interface color-scheme)

    if [[ "$current" == *'prefer-dark'* ]]; then
        # Switch to Light Theme
        gsettings set org.gnome.desktop.interface color-scheme 'prefer-light'
        gsettings set org.gnome.desktop.interface gtk-theme 'Adwaita'
        ln -sf ~/.config/fuzzel/themes/light.ini ~/.config/fuzzel/fuzzel.ini
        ln -sf "$light" "$pointer"
    else
        # Switch to Dark Theme
        gsettings set org.gnome.desktop.interface color-scheme 'prefer-dark'
        gsettings set org.gnome.desktop.interface gtk-theme 'Adwaita-dark'
        ln -sf ~/.config/fuzzel/themes/dark.ini ~/.config/fuzzel/fuzzel.ini
        ln -sf "$dark" "$pointer"
    fi
}

# opencode
export PATH=/home/ronaldo/.opencode/bin:$PATH
opencode() {
    if ! curl -fsS --max-time 1 http://127.0.0.1:8080/health >/dev/null 2>&1; then
        systemctl --user start llama-server.service 2>/dev/null || true
        for _ in 1 2 3 4 5 6 7 8 9 10; do
            curl -fsS --max-time 1 http://127.0.0.1:8080/health >/dev/null 2>&1 && break
            sleep 0.5
        done
    fi
    command opencode "$@"
}
