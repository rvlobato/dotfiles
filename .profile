# ~/.profile: single source of truth for login environment variables.
# Sourced by POSIX login shells (sh -l, TRAMP tramp-own-remote-path) and by
# ~/.bash_profile for bash login shells (GDM/niri-session, SSH).

export XDG_CONFIG_HOME="$HOME/.config"
export XDG_DATA_HOME="$HOME/.local/share"
export XDG_CACHE_HOME="$HOME/.cache"

export XDG_DATA_DIRS="$XDG_DATA_HOME:$HOME/.local/share/flatpak/exports/share:/var/lib/flatpak/exports/share:/usr/local/share:/usr/share"

export BROWSER=firefox
export EDITOR=emacs
export VISUAL=emacs
export QT_QPA_PLATFORM=wayland
export ANKI_WAYLAND=1

export NPM_CONFIG_PREFIX="$HOME/.local/"

__path_prepend() {
    case ":$PATH:" in
        *":$1:"*) ;;
        *) PATH="$1${PATH:+:$PATH}" ;;
    esac
}
__path_append() {
    case ":$PATH:" in
        *":$1:"*) ;;
        *) PATH="${PATH:+$PATH:}$1" ;;
    esac
}

__path_prepend "$HOME/.cargo/bin"
__path_prepend "$HOME/.local/bin"
__path_prepend "$HOME/.local/share/flatpak/exports/bin"
__path_prepend "$HOME/.pixi/bin"
__path_prepend "$HOME/.juliaup/bin"
__path_prepend "$HOME/.opencode/bin"
__path_append  "$HOME/.local/python/bin"
export PATH
unset -f __path_prepend __path_append

export HOME_LORENE="$HOME/Tools/research/codes/numerical_relativity/Lorene"
export PLUTO_DIR="$HOME/Tools/research/codes/numerical_relativity/pluto/pluto-4.4-patch4/PLUTO"
export MESA_DIR="$HOME/Tools/research/codes/mesa/mesa-26.04.1"
export MESASDK_ROOT="$HOME/Tools/research/codes/mesa/mesasdk-26.6.1"
export CACTUS_DIR="$HOME/Tools/research/codes/einsteintoolkit/Cactus"
export SPECTRE_HOME="$HOME/Tools/research/codes/spectre"
export CHARM_ROOT="$HOME/Tools/research/codes/charm/multicore-linux-x86_64-gcc"
export AMREX_HOME="$HOME/Tools/research/codes/amrex-astro/amrex"
export MICROPHYSICS_HOME="$HOME/Tools/research/codes/amrex-astro/Microphysics"
export CASTRO_HOME="$HOME/Tools/research/codes/amrex-astro/Castro"
export MAESTROEX_HOME="$HOME/Tools/research/codes/amrex-astro/MAESTROeX"
export CORSIKA_DIR="$HOME/Tools/research/codes/corsika/corsika"
export SMASH_DIR="$HOME/Tools/research/codes/smash/smash-install/smash-3.4.2"
export GIBUU_DIR="$HOME/Tools/research/codes/gibuu/release"
export URQMD_DIR="$HOME/Tools/research/codes/urqmd/urqmd-4.0"
export JAM2_DIR="$HOME/Tools/research/codes/jam2/jam2-install"
export CLASS_DIR="$HOME/Tools/research/codes/class/class_public"

export MESON_BUILDDIR="$HOME/.local"
export AERIE_INSTALLATION_DIR="$HOME/Projects/SWGO/aerie"
export SPACK_PYTHON=/usr/bin/python3.12

if [ -z "${JULIA_NUM_THREADS:-}" ] && command -v lscpu >/dev/null 2>&1; then
    JULIA_NUM_THREADS=$(lscpu -b -p=Core,Socket | awk -F, '!/^#/ && !seen[$1,$2]++ {n++} END {print n+0}')
    [ "$JULIA_NUM_THREADS" -gt 0 ] && export JULIA_NUM_THREADS
fi
