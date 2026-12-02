export XDG_CONFIG_HOME="$HOME/.config"
export XDG_DATA_HOME="$HOME/.local/share"
export XDG_CACHE_HOME="$HOME/.cache"

export XDG_DATA_DIRS="$XDG_DATA_HOME:$HOME/.local/share/flatpak/exports/share:/var/lib/flatpak/exports/share:/usr/local/share:/usr/share"

export BROWSER=firefox
export EDITOR=emacs
export VISUAL=emacs
export QT_QPA_PLATFORM=wayland
export ANKI_WAYLAND=1

export NPM_CONFIG_PREFIX=$HOME/.local/

export PATH="$HOME/.pixi/bin:$HOME/.local/share/flatpak/exports/bin:$HOME/.local/bin:$HOME/.cargo/bin:${PATH}"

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

export JULIA_NUM_THREADS=$(lscpu -b -p=Core,Socket | grep -v '^#' | sort -u | wc -l)

[[ -f ~/.bashrc ]] && . ~/.bashrc

# >>> juliaup initialize >>>

# !! Contents within this block are managed by juliaup !!

case ":$PATH:" in
    *:"${HOME}/.juliaup/bin":*)
        ;;

    *)
        export PATH="${HOME}/.juliaup/bin"${PATH:+:${PATH}}
        ;;
esac
# Tab completion for juliaup and julia channel selection
[ -f "${HOME}/.julia/juliaup/completions/bash.sh" ] && source "${HOME}/.julia/juliaup/completions/bash.sh"

# <<< juliaup initialize <<<
