if [[ $INTELLIJ_ENVIRONMENT_READER ]]; then
    # to ignore config scan on intellij startup (have no impact on builtin intellij terminal)
    return
fi

# If you come from bash you might have to change your $PATH.
# export PATH=$HOME/bin:/usr/local/bin:$PATH

# Path to your oh-my-zsh installation.
export ZSH="$HOME/.oh-my-zsh"

# Set name of the theme to load --- if set to "random", it will
# load a random theme each time oh-my-zsh is loaded, in which case,
# to know which specific one was loaded, run: echo $RANDOM_THEME
# See https://github.com/ohmyzsh/ohmyzsh/wiki/Themes

#ZSH_THEME="robbyrussell"
ZSH_THEME="simple"

# Set list of themes to pick from when loading at random
# Setting this variable when ZSH_THEME=random will cause zsh to load
# a theme from this variable instead of looking in $ZSH/themes/
# If set to an empty array, this variable will have no effect.
# ZSH_THEME_RANDOM_CANDIDATES=( "robbyrussell" "agnoster" )

# Uncomment the following line to use case-sensitive completion.
# CASE_SENSITIVE="true"

# Uncomment the following line to use hyphen-insensitive completion.
# Case-sensitive completion must be off. _ and - will be interchangeable.
# HYPHEN_INSENSITIVE="true"

# Uncomment one of the following lines to change the auto-update behavior
# zstyle ':omz:update' mode disabled  # disable automatic updates
# zstyle ':omz:update' mode auto      # update automatically without asking
# zstyle ':omz:update' mode reminder  # just remind me to update when it's time

# Uncomment the following line to change how often to auto-update (in days).
# zstyle ':omz:update' frequency 13

# Uncomment the following line if pasting URLs and other text is messed up.
# DISABLE_MAGIC_FUNCTIONS="true"

# Uncomment the following line to disable colors in ls.
# DISABLE_LS_COLORS="true"

# Uncomment the following line to disable auto-setting terminal title.
# DISABLE_AUTO_TITLE="true"

# Uncomment the following line to enable command auto-correction.
# ENABLE_CORRECTION="true"

# Uncomment the following line to display red dots whilst waiting for completion.
# You can also set it to another string to have that shown instead of the default red dots.
# e.g. COMPLETION_WAITING_DOTS="%F{yellow}waiting...%f"
# Caution: this setting can cause issues with multiline prompts in zsh < 5.7.1 (see #5765)
# COMPLETION_WAITING_DOTS="true"

# Uncomment the following line if you want to disable marking untracked files
# under VCS as dirty. This makes repository status check for large repositories
# much, much faster.
# DISABLE_UNTRACKED_FILES_DIRTY="true"

# Uncomment the following line if you want to change the command execution time
# stamp shown in the history command output.
# You can set one of the optional three formats:
# "mm/dd/yyyy"|"dd.mm.yyyy"|"yyyy-mm-dd"
# or set a custom format using the strftime function format specifications,
# see 'man strftime' for details.
# HIST_STAMPS="mm/dd/yyyy"

# Would you like to use another custom folder than $ZSH/custom?
# ZSH_CUSTOM=/path/to/new-custom-folder

# Which plugins would you like to load?
# Standard plugins can be found in $ZSH/plugins/
# Custom plugins may be added to $ZSH_CUSTOM/plugins/
# Example format: plugins=(rails git textmate ruby lighthouse)
# Add wisely, as too many plugins slow down shell startup.
plugins=(
    # git  # 203 aliases + helpers, never used; costs ~20 ms (runs `git version`)
    vi-mode
    # sdk  # only `sdk` Tab completion; sdkman brings its own once `sdk` has run
    # tmux # aliases (ta, ts, tl, ...) and a `tmux` wrapper function, never used
    # mvn
    # kubectl
    # gradle
    #dotenv
    #zsh-autosuggestions
    zsh-syntax-highlighting
    #zsh-interactive-cd
)

# vi-mode
# https://github.com/ohmyzsh/ohmyzsh/blob/master/plugins/vi-mode/README.md
#VI_MODE_RESET_PROMPT_ON_MODE_CHANGE=true
VI_MODE_SET_CURSOR=true
MODE_INDICATOR="[%F{yellow}normal%f]"
#INSERT_MODE_INDICATOR="%F{yellow}INSERT%f"
VI_MODE_DISABLE_CLIPBOARD=false

## Text objects: quotes support
# autoload -U select-quoted
# zle -N select-quoted
# for m in visual viopp; do
#     for c in {a,i}{\',\",\`}; do
#         bindkey -M $m $c select-quoted
#     done
# done

# zsh-autosuggestions
# git clone https://github.com/zsh-users/zsh-autosuggestions ${ZSH_CUSTOM:-~/.oh-my-zsh/custom}/plugins/zsh-autosuggestions

# zsh-syntax-highlighting
# git clone https://github.com/zsh-users/zsh-syntax-highlighting.git ${ZSH_CUSTOM:-~/.oh-my-zsh/custom}/plugins/zsh-syntax-highlighting

ZSH_DISABLE_COMPFIX="true"

# ============================== PATH first
# Every change of PATH empties zsh's command hash table, and the next `$commands[...]` lookup reads all PATH
# directories again (~4-5 ms). oh-my-zsh, fzf, starship and zoxide all look commands up, so PATH is built
# completely here, before any of them: 14 ms per shell start compared to editing PATH in between.
typeset -U path fpath

# Linux only: on macOS `/home` is an automount point and every lookup below it costs ~30 ms
if [[ "$OSTYPE" == linux* ]] && command -v /home/linuxbrew/.linuxbrew/bin/brew >/dev/null 2>&1; then
    eval "$(/home/linuxbrew/.linuxbrew/bin/brew shellenv)"
    # echo "Homebrew is installed."
fi

source "$HOME/serhii.shell/scripts.sh" # isMacOs, used by variables.sh
source "$HOME/serhii.shell/variables.sh"
[ -s "$HOME/serhii.shell/work.sh" ] && source "$HOME/serhii.shell/work.sh"

#THIS MUST BE AT THE END OF THE FILE FOR SDKMAN TO WORK!!!
# (true for sdkman-init.sh, which is loaded on the first `sdk` call now; the block below only has to come after
# the other PATH changes above, so that the sdkman candidates stay first in PATH)
export SDKMAN_DIR="$HOME/.sdkman"
# [[ -s "$HOME/.sdkman/bin/sdkman-init.sh" ]] && source "$HOME/.sdkman/bin/sdkman-init.sh"

# sdkman-init.sh costs 170-400 ms per shell (it forks several processes per candidate).
# Export the same environment directly (<CANDIDATE>_HOME + PATH for every `current` candidate)
# and load sdkman itself on the first `sdk` call.
if [[ -s "$SDKMAN_DIR/bin/sdkman-init.sh" ]]; then
    export SDKMAN_CANDIDATES_DIR="$SDKMAN_DIR/candidates"
    for _sdk_dir in "$SDKMAN_CANDIDATES_DIR"/*/current(N); do
        export "${(U)_sdk_dir:h:t}_HOME=$_sdk_dir"
        if [[ -d "$_sdk_dir/bin" ]]; then
            path=("$_sdk_dir/bin" $path)
        else
            path=("$_sdk_dir" $path)
        fi
    done
    unset _sdk_dir

    function sdk() {
        unfunction sdk
        source "$SDKMAN_DIR/bin/sdkman-init.sh"
        sdk "$@"
    }
fi

# Keep one completion cache per fpath variant.
# `brew shellenv` exports FPATH, so nested shells, login shells and each terminal start with a different fpath.
# oh-my-zsh deletes the cache whenever the fpath stored in it differs, which costs a full `compinit` (4-6 s),
# and two shells with different fpath would do that to each other on every start.
ZSH_COMPDUMP="${XDG_CACHE_HOME:-$HOME/.cache}/zsh/zcompdump-${ZSH_VERSION}-${#fpath}-${#${(j.:.)fpath}}"
[[ -d "${ZSH_COMPDUMP:h}" ]] || mkdir -p "${ZSH_COMPDUMP:h}"

source "$ZSH/oh-my-zsh.sh"

# User configuration

# export MANPATH="/usr/local/man:$MANPATH"

# You may need to manually set your language environment
# export LANG=en_US.UTF-8

# Preferred editor for local and remote sessions
# if [[ -n $SSH_CONNECTION ]]; then
#   export EDITOR='vim'
# else
#   export EDITOR='mvim'
# fi

# Compilation flags
# export ARCHFLAGS="-arch x86_64"

# Set personal aliases, overriding those provided by oh-my-zsh libs,
# plugins, and themes. Aliases can be placed here, though oh-my-zsh
# users are encouraged to define aliases within the ZSH_CUSTOM folder.
# For a full list of active aliases, run `alias`.
#
# Example aliases
# alias zshconfig="mate ~/.zshrc"
# alias ohmyzsh="mate ~/.oh-my-zsh"

# ============================== Dependencies:
# https://formulae.brew.sh/formula/tldr
# https://github.com/junegunn/fzf
# https://github.com/alexpasmantier/television
# https://github.com/sharkdp/fd
# https://github.com/BurntSushi/ripgrep
# https://github.com/sharkdp/bat
# https://formulae.brew.sh/formula/tree
# https://github.com/eza-community/eza
# https://github.com/dalance/procs
# https://github.com/starship/starship
# https://github.com/fastfqetch-cli/fastfetch

# Source the output of a tool's shell-init command (`fzf --zsh`, `zoxide init zsh`, ...) from a cache file
# instead of running the tool in every new shell.
# The cache is rebuilt when it is missing, when the arguments given here changed, when the binary moved (brew
# upgrade), or when the binary or its directory is newer than the cache. The directory covers an upgrade at the
# same path: a release binary keeps its build date, which can be older than the cache.
# Usage: _cached_eval [-s <sed -E program>] <command> [args...]
#   -s  edit the tool's output once, when the cache is written
function _cached_eval() {
    local fix=""
    [[ "$1" == -s ]] && {
        fix="$2"
        shift 2
    }
    local bin="${commands[$1]:A}" cache="${XDG_CACHE_HOME:-$HOME/.cache}/zsh/init-$1.zsh" stamp=""
    [[ -n "$bin" ]] || return 1
    local want="# $bin ${*:2}${fix:+ | sed -E $fix}"
    [[ -r "$cache" ]] && IFS= read -r stamp <"$cache"
    if [[ "$stamp" != "$want" || "$bin" -nt "$cache" || "${bin:h}" -nt "$cache" ]]; then
        [[ -d "${cache:h}" ]] || mkdir -p "${cache:h}" 2>/dev/null
        # cache directory not writable: run the tool directly, as before
        [[ -w "${cache:h}" ]] || {
            eval "$("$@")"
            return
        }
        # the subshell keeps pipe_fail away from the options of this shell
        (
            setopt pipe_fail
            { print -r -- "$want" && "$@"; } | sed -E "$fix"
        ) >|"$cache.$$" && mv -f "$cache.$$" "$cache" || {
            rm -f "$cache.$$"
            eval "$("$@")"
            return
        }
    fi
    source "$cache"
}

# scripts.sh, variables.sh and work.sh are sourced above oh-my-zsh, see "PATH first"
source "$HOME/serhii.shell/aliases.sh"
source "$HOME/serhii.shell/fzf-git.sh"
source "$HOME/serhii.shell/fzf.scripts.sh"
# source "$HOME/serhii.shell/tv.scripts.sh"
source "$HOME/serhii.shell/tmux.scripts.sh"
[ -s "$HOME/serhii.shell/private.sh" ] && source "$HOME/serhii.shell/private.sh"

setopt no_beep

# if [[ -z "$MANUAL_RL" && ! -d "./.git" ]]; then
# also ignore iTerm.app, as I'm using it to pupup TUI proprams run on macos, like run btop on click icon in bar, need disable `fastfetch` to get rid conflicts with push commands from `osascript`
# disabled for now: fastfetch costs 250-500 ms on every shell start
# if [[ "$TERM_PROGRAM" != "iTerm.app" ]] && [[ -z "$MANUAL_RL" ]] && ! find_git_root; then
#     fastfetch
#     #colorscript random
# fi

# eval "$(starship init zsh)"
# _cached_eval starship init zsh --print-full-init
# -s: starship's script ends with PROMPT2="$(starship prompt --continuation)", one more starship process at every
#     shell start (~13 ms). Single-quoted, zsh runs it only when a continuation prompt is drawn (the same script
#     switches promptsubst on).
if _cached_eval -s "s/^PROMPT2=\"(.*)\"\$/PROMPT2='\\1'/" starship init zsh --print-full-init; then
    # The right prompt is one more starship process per prompt (~10 ms), also while starship.toml has no
    # right_format and it stays empty: keep RPROMPT only when it is configured.
    _starship_toml="${STARSHIP_CONFIG:-$HOME/.config/starship.toml}"
    [[ -r "$_starship_toml" && $'\n'"$(<"$_starship_toml")" == *$'\n'right_format* ]] || unset RPROMPT
    unset _starship_toml
fi

# init zoxide and replace cd to zoxide
# eval "$(zoxide init zsh)"
_cached_eval zoxide init zsh
#eval "$(zoxide init --cmd cd zsh)" # cd, cdi

# sdkman: see "PATH first" at the top

# Changing "find" to "fd" - commend when installing sdkman, or install from bash
#alias find="fd --color=always"
#alias cat='bat'

# slow, don't enable it, if you not need nvm, just install and export path
# export NVM_DIR="$HOME/.nvm"
# [ -s "$NVM_DIR/nvm.sh" ] && \. "$NVM_DIR/nvm.sh" # This loads nvm
# [ -s "$NVM_DIR/bash_completion" ] && \. "$NVM_DIR/bash_completion"  # This loads nvm bash_completion