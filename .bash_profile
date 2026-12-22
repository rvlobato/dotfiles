# ~/.bash_profile: sourced by bash login shells.
# Environment variables live in ~/.profile so POSIX sh (TRAMP) and bash stay in sync.

[[ -f ~/.profile ]] && . ~/.profile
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
[[ $- == *i* && -f "${HOME}/.julia/juliaup/completions/bash.sh" ]] && source "${HOME}/.julia/juliaup/completions/bash.sh"

# <<< juliaup initialize <<<
