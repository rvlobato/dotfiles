# ~/.bashrc
#
# Sourced by interactive bash shells (and non-interactive remote SSH shells on
# Gentoo via SSH_SOURCE_BASHRC). Keep everything above the interactive guard
# strictly silent so scp, rsync, and TRAMP never break.

# 1. Runtime & D-Bus session bus (must run before SSH_AUTH_SOCK checks).
if [[ -z "${XDG_RUNTIME_DIR:-}" && -d "/run/user/${UID}" ]]; then
    export XDG_RUNTIME_DIR="/run/user/${UID}"
fi
if [[ -z "${DBUS_SESSION_BUS_ADDRESS:-}" && -n "${XDG_RUNTIME_DIR:-}" && -S "${XDG_RUNTIME_DIR}/bus" ]]; then
    export DBUS_SESSION_BUS_ADDRESS="unix:path=${XDG_RUNTIME_DIR}/bus"
fi

# 2. Idempotent PATH setup (covers non-login shells without duplicating entries).
__rc_path_prepend() { [[ ":$PATH:" == *":$1:"* ]] || PATH="$1${PATH:+:$PATH}"; }
__rc_path_append()  { [[ ":$PATH:" == *":$1:"* ]] || PATH="${PATH:+$PATH:}$1"; }
__rc_path_prepend "$HOME/.cargo/bin"
__rc_path_prepend "$HOME/.local/bin"
__rc_path_prepend "$HOME/.local/share/flatpak/exports/bin"
__rc_path_prepend "$HOME/.pixi/bin"
__rc_path_prepend "$HOME/.juliaup/bin"
__rc_path_prepend "$HOME/.opencode/bin"
__rc_path_append  "$HOME/.local/python/bin"
export PATH
unset -f __rc_path_prepend __rc_path_append

# 3. SSH agent selection:
# - Inside shpool: keep shpool's per-session agent symlink (created on attach).
# - Over SSH with a forwarded agent (ssh -A) or non-gcr agent: keep it.
# - Local graphical session (live WAYLAND_DISPLAY/DISPLAY, or login shell
#   starting niri-session before WAYLAND_DISPLAY exists): use gcr-ssh-agent.
# - Remote SSH (without -A) or VT login: use systemd ssh-agent.socket so
#   passphrase prompts work in the terminal instead of requiring a GUI prompter.
if [[ -n "${XDG_RUNTIME_DIR:-}" ]]; then
    _gcr_sock="${XDG_RUNTIME_DIR}/gcr/ssh"
    _ssh_sock="${XDG_RUNTIME_DIR}/ssh-agent.socket"
    if [[ -n "${SHPOOL_SESSION_NAME:-}" ]]; then
        :
    elif [[ -n "${SSH_CONNECTION:-}" && -n "${SSH_AUTH_SOCK:-}" && -S "${SSH_AUTH_SOCK}" && "${SSH_AUTH_SOCK}" != "${_gcr_sock}" ]]; then
        :
    elif [[ -z "${SSH_CONNECTION:-}" && -S "${_gcr_sock}" && ( -n "${WAYLAND_DISPLAY:-}${DISPLAY:-}" || "${XDG_SESSION_TYPE:-}" == wayland || "${XDG_SESSION_TYPE:-}" == x11 ) ]]; then
        export SSH_AUTH_SOCK="${_gcr_sock}"
    elif [[ -S "${_ssh_sock}" ]]; then
        export SSH_AUTH_SOCK="${_ssh_sock}"
    fi
    unset _gcr_sock _ssh_sock
fi

# Stop here for non-interactive shells (scp, rsync, TRAMP).
if [[ $- != *i* ]] ; then
    return
fi

# Let gpg-agent's terminal pinentries know which TTY to prompt on.
export GPG_TTY=$(tty)

# Unlock the default login keyring over SSH (or manually via `unlock-keyring`).
# Terminates any locked/orphan gnome-keyring-daemon instances first (PAM
# `--login` instances use a separate control socket that `--replace` cannot
# reach, which otherwise causes "another secret service is running").
unlock-keyring() {
    [[ -n "${XDG_RUNTIME_DIR:-}" && -S "${XDG_RUNTIME_DIR}/bus" ]] || return 0
    command -v busctl >/dev/null 2>&1 && command -v gnome-keyring-daemon >/dev/null 2>&1 || return 0
    busctl --user get-property org.freedesktop.secrets \
        /org/freedesktop/secrets/aliases/default \
        org.freedesktop.Secret.Collection Locked 2>/dev/null | grep -q 'b true' || return 0
    [[ -t 0 ]] || return 1
    dbus-update-activation-environment --systemd DBUS_SESSION_BUS_ADDRESS >/dev/null 2>&1
    local _kr_pw _i
    IFS= read -rsp "Unlock login keyring for $(hostname -s): " _kr_pw
    echo
    [[ -n "${_kr_pw}" ]] || return 1
    pkill -u "$UID" -x gnome-keyring-d 2>/dev/null || true
    for _i in 1 2 3 4 5 6 7 8 9 10; do
        pgrep -u "$UID" -x gnome-keyring-d >/dev/null 2>&1 || break
        sleep 0.1
    done
    rm -rf -- "${XDG_RUNTIME_DIR}/keyring"
    printf '%s' "${_kr_pw}" | gnome-keyring-daemon --daemonize --unlock \
        --components=pkcs11,secrets -C "${XDG_RUNTIME_DIR}/keyring" >/dev/null
    if busctl --user get-property org.freedesktop.secrets \
        /org/freedesktop/secrets/aliases/default \
        org.freedesktop.Secret.Collection Locked 2>/dev/null | grep -q 'b false'; then
        echo "Login keyring unlocked."
    else
        echo "Warning: login keyring is still locked (check password)." >&2
        return 1
    fi
}

# Auto-check only on remote interactive SSH logins (avoids D-Bus forks on every
# local terminal / shpool tab).
if [[ -n "${SSH_CONNECTION:-}" && -t 0 ]]; then
    unlock-keyring
fi

shopt -s checkwinsize
shopt -s no_empty_cmd_completion
shopt -s autocd
shopt -s huponexit

#------------------------------
# History (multi-host synced via $HISTDIR)
#------------------------------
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

# Deduplicate top-level commands while preserving indented lines and bare
# block closers/delimiters so multiline literals/heredocs are not mangled.
__hist_dedup() {
    tac | awk 'NF && (/^[[:space:]]/ || /^(EOF|EOT|END|done|fi|esac|\}|\))$/ || !seen[$0]++)' | tac
}

__hist_reload() {
    local merged="${XDG_RUNTIME_DIR:-/tmp}/bash-history-$$"
    local -a files=()
    local f
    for f in "$HISTDIR"/*.history; do
        [[ -f $f && $f != *sync-conflict* && $f != "$HISTFILE" ]] && files+=("$f")
    done
    files+=("$HISTFILE")
    cat -- "${files[@]}" | __hist_dedup > "$merged"
    history -c
    history -r "$merged"
    rm -f -- "$merged"
}

__hist_sync() {
    local sig
    sig=$(__hist_sig)
    history -a
    if [[ $sig != "${__HIST_SIG:-}" ]]; then
        __hist_reload
    fi
    __HIST_SIG=$(__hist_sig)
}

hist-compact() {
    local tmp="${XDG_RUNTIME_DIR:-/tmp}/bash-history-compact-$$"
    history -a
    __hist_dedup < "$HISTFILE" > "$tmp" && cat -- "$tmp" > "$HISTFILE"
    rm -f -- "$tmp"
    __HIST_SIG=
}

# If no foreign host history files exist, avoid a redundant reload on prompt 1.
if compgen -G "$HISTDIR/*.history" | grep -qvF "$HISTFILE"; then
    __HIST_SIG=
else
    __HIST_SIG=$(__hist_sig)
fi

[[ ${PROMPT_COMMAND:-} == *__hist_sync* ]] || PROMPT_COMMAND="__hist_sync${PROMPT_COMMAND:+; $PROMPT_COMMAND}"

#------------------------------
# Aliases & Functions
#------------------------------
[[ -f "$HOME/.aliases" ]] && source "$HOME/.aliases"

mkcd() {
    mkdir -p -- "$1" && cd -P -- "$1"
}

#------------------------------
# fzf
#------------------------------
if command -v fzf >/dev/null 2>&1; then
    eval "$(fzf --bash)"
    export FZF_COMPLETION_TRIGGER='~~'
    export FZF_COMPLETION_OPTS='--border --info=inline'
    if command -v fd >/dev/null 2>&1; then
        _fzf_compgen_path() { fd --hidden --follow --exclude ".git" . "$1"; }
        _fzf_compgen_dir()  { fd --type d --hidden --follow --exclude ".git" . "$1"; }
    fi
fi

#------------------------------
# Prompt & Desktop helpers
#------------------------------
PS1='\[\e[0;34m\][\[\e[01;33m\]\u\[\e[0;31m\]@\[\e[01;33m\]\h\[\e[01;35m\] \W\[\e[0;36m\]]\[\e[m\] \$ '

toggle-theme() {
    local pointer="$HOME/.config/alacritty/active_theme.toml"
    local theme_dir="$HOME/.config/alacritty/themes/themes"
    local light="$theme_dir/modus_operandi.toml"
    local dark="$theme_dir/modus_vivendi.toml"
    local current
    current=$(gsettings get org.gnome.desktop.interface color-scheme)

    if [[ "$current" == *'prefer-dark'* ]]; then
        gsettings set org.gnome.desktop.interface color-scheme 'prefer-light'
        gsettings set org.gnome.desktop.interface gtk-theme 'Adwaita'
        ln -sf ~/.config/fuzzel/themes/light.ini ~/.config/fuzzel/fuzzel.ini
        ln -sf "$light" "$pointer"
    else
        gsettings set org.gnome.desktop.interface color-scheme 'prefer-dark'
        gsettings set org.gnome.desktop.interface gtk-theme 'Adwaita-dark'
        ln -sf ~/.config/fuzzel/themes/dark.ini ~/.config/fuzzel/fuzzel.ini
        ln -sf "$dark" "$pointer"
    fi
}

# opencode (auto-starts local llama-server if needed)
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
