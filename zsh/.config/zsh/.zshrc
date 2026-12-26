# Enable Powerlevel10k instant prompt. Should stay close to the top of ~/.config/zsh/.zshrc.
# Initialization code that may require console input (password prompts, [y/n]
# confirmations, etc.) must go above this block; everything else may go below.
# if [[ -r "${XDG_CACHE_HOME:-$HOME/.cache}/p10k-instant-prompt-${(%):-%n}.zsh" ]]; then
# 	source "${XDG_CACHE_HOME:-$HOME/.cache}/p10k-instant-prompt-${(%):-%n}.zsh"
# fi

export ZELLIJ_AUTO_ATTACH=false
export ZELLIJ_AUTO_EXIT=false
# Auto Start zellij
if [[ -z "$ZELLIJ" ]]; then
	if [[ "$ZELLIJ_AUTO_ATTACH" == "true" ]]; then
		zellij attach default -c
	fi

	if [[ "$ZELLIJ_AUTO_EXIT" == "true" ]]; then
		exit
	fi
fi

export ZPLUGINS="/usr/share/zsh/plugins"
source $ZPLUGINS/zsh-autocomplete/zsh-autocomplete.plugin.zsh
####### Options ###########-------------------------------------------------------------
# Changing/making/removing directory
# setopt AUTO_CD
setopt auto_pushd
setopt pushd_ignore_dups
setopt pushdminus
# setopt EXTENDED_GLOB
# Use modern file-locking mechanisms, for better safety & performance.
setopt HIST_FCNTL_LOCK
# Keep only the most recent copy of each duplicate entry in history.
setopt HIST_IGNORE_ALL_DUPS
# Auto-sync history between concurrent sessions.
setopt SHARE_HISTORY
# Sort numbers numerically, not lexicographically.
setopt NUMERIC_GLOB_SORT
# Don't let > silently overwrite files. To overwrite, use >! instead.
setopt NO_CLOBBER
# Treat comments pasted into the command line as comments, not code.
setopt INTERACTIVE_COMMENTS

####### exports ##########--------------------------------------------------------------
VISUAL="emacsclient -c -a ''"
EDITOR="emacsclient -t -a ''"
SUDO_EDITOR="emacsclient -t -a ''"
GIT_EDITOR='emacsclient -t -a '''
HISTFILE="$HOME/.zsh_history" # History filepath
SAVEHIST=$((100 * 1000))      # Use multiplication for readability.
HISTSIZE=$((1.2 * SAVEHIST))  # Zsh recommended value
HISTORY_IGNORE="(\&|[bf]g|c|clear|history|exit|q|pwd|* --help)"
# needed for emacs-lsp-booster
LSP_USE_PLISTS=true

LESS_TERMCAP_md="$(
	tput bold 2>/dev/null
	tput setaf 2 2>/dev/null
)"
LESS_TERMCAP_me="$(tput sgr0 2>/dev/null)"

# Safely apply -march=native only if supported
# export CFLAGS="-O2 -flto=auto -pipe"
# case "$(gcc -march=native -Q --help=target | grep march)" in
# *native*) CFLAGS+=" -march=native" ;;
# esac

path=(
	$HOME/go/bin(N-/)
	$HOME/.rustup/toolchains/*/bin(N-/)
	$HOME/.config/emacs/bin(N-/)
	$HOME/.cargo/bin/(N-/)
	$HOME/.local/bin(N-/)
	# $HOME/.config/zsh/shell-colorscripts/bin(N-/)
	$HOME/.dotnet/tools(N-/)
	$path
)
export PATH

fpath=(
	$ZDOTDIR/zfunc(N-/)
	$fpath
)
export FPATH
#
# colorscript random
###### Aliases #####------------------

# Cleanup orphaned packages
# alias cleanup="sudo pacman -Rsn $(pacman -Qtdq)"

# Get the error messages from journalctl
alias jctl="journalctl -p 3 -xb"

# Recent installed packages
alias rip="expac --timefmt='%Y-%m-%d %T' '%l\t%n %v' | sort | tail -200 | nl"
alias zshconf="$EDITOR $ZDOTDIR/.zshrc"
alias matrix='neo-matrix -D -s -m" WE RULE THE WORLD! FROM THE SHADOWS "'
alias printcolors='for i in {0..255}; do print -Pn "%K{$i}  %k%F{$i}${(l:3::0:)i}%f " ${${(M)$((i%6)):#3}:+$"\n"};done'
alias nvidia="sudo optirun -b none nvidia-settings -c :8" #
alias nv="envycontrol"
alias smi="sudo nvidia-smi"
alias lg="lazygit"
alias tl="erd -fI.H --long -yinverted -Cauto --dir-order=first --sort=name --no-git"
alias t="erd -flI.H -yinverted -Cauto --dir-order=first --sort=name --no-git"
alias c="clear"
alias q="exit"
alias v="nvim"
alias e="emacsclient -t -a ''"
alias ev="emacsclient -c -a ''"
alias sv="sudoedit"
alias vconf="cd ~/.config/nvim/ && nvim"
alias chadconf="cd ~/.dotfiles/XeroChad/ && nvim"
alias vd='deactivate'
alias stows='stow -vSt ~'
alias stowd='stow -vDt ~'
alias zel='zellij'
alias zeld='zellij attach default -c'
alias soz='source ~/.config/zsh/.zshrc'

alias -- -='cd -'
alias 1='cd -1'
alias 2='cd -2'
alias 3='cd -3'
alias 4='cd -4'
alias 5='cd -5'
alias 6='cd -6'
alias 7='cd -7'
alias 8='cd -8'
alias 9='cd -9'

# folders aliases
alias l="eza --long --grid --group-directories-first --git --header --icons --all"
alias lf="eza --grid --group-directories-first --git --header --icons --all"
alias docs="cd ~/Documents/"
alias data="cd /mnt/Data/"
alias apps="cd /mnt/Data/Apps/"
alias dotfiles="cd ~/.dotfiles/"

# yt-dlp aliases
alias ytv-720='noglob yt-dlp -f "bv*[height<=720]+ba/b[height<=720]"'
alias ytv-1080='noglob yt-dlp -f "bv*[height<=1080]+ba/b[height<=1080]"'
alias ytv-720-sub='noglob yt-dlp -f "bv*[height<=720]+ba/b[height<=720]" --sub-langs=eng --embed-subs'
alias ytv-1080-sub='noglob yt-dlp -f "bv*[height<=1080]+ba/b[height<=1080]" --sub-langs=eng --embed-subs'
alias ytp-720="noglob yt-dlp -f 'bv*[height=720]+ba/b[height<=720]' -o '//mnt//Data//Downloads//Youtube//%(playlist)s/%(playlist_index)s - %(title)s.%(ext)s'"
alias ytp-720-test="noglob yt-dlp -f 'bv*[height=720]+ba' -o '//mnt//Data//Downloads//Youtube//%(playlist)s/%(playlist_index)s - %(title)s.%(ext)s' --merge-outout-format mp4"
alias ytp-1080="noglob yt-dlp -f 'bv*[height=1080]+ba/b[height<=1080]' -o '//mnt//Data//Downloads//Youtube//%(playlist)s/%(playlist_index)s - %(title)s.%(ext)s'"
alias ytp-720-sub="noglob yt-dlp -f 'bv*[height=720]+ba/b[height<=720]' -o '//mnt//Data//Downloads//Youtube//%(playlist)s/%(playlist_index)s - %(title)s.%(ext)s' --sub-langs=eng --embed-subs"
alias ytp-1080-sub="noglob yt-dlp -f 'bv*[height=1080]+ba/b[height<=1080]' -o '//mnt//Data//Downloads//Youtube//%(playlist)s/%(playlist_index)s - %(title)s.%(ext)s' --sub-langs=eng --embed-subs"
alias yta-1080="noglob yt-dlp -f 'ba/b[height<=1080]' -x --audio-format mp3 --embed-thumbnail -o '//mnt//Data//Downloads//Music - %(title)s.%(ext)s'"

################# KEYBINDINGS #################################
bindkey -e

# Make sure that the terminal is in application mode when zle is active, since
# only then values from $terminfo are valid
if ((${+terminfo[smkx]})) && ((${+terminfo[rmkx]})); then
	function zle-line-init() {
		echoti smkx
	}
	function zle-line-finish() {
		echoti rmkx
	}
	zle -N zle-line-init
	zle -N zle-line-finish
fi

# [PageUp] - Up a line of history
if [[ -n "${terminfo[kpp]}" ]]; then
	bindkey "${terminfo[kpp]}" up-line-or-history
fi
# [PageDown] - Down a line of history
if [[ -n "${terminfo[knp]}" ]]; then
	bindkey "${terminfo[knp]}" down-line-or-history
fi

# [Home] - Go to beginning of line
if [[ -n "${terminfo[khome]}" ]]; then
	bindkey "${terminfo[khome]}" beginning-of-line
fi
# [End] - Go to end of line
if [[ -n "${terminfo[kend]}" ]]; then
	bindkey "${terminfo[kend]}" end-of-line
fi

# [Backspace] - delete backward
bindkey '^?' backward-delete-char
# [Delete] - delete forward
if [[ -n "${terminfo[kdch1]}" ]]; then
	bindkey "${terminfo[kdch1]}" delete-char
else
	bindkey "^[[3~" delete-char
	bindkey "^[3;5~" delete-char
fi

# [Ctrl-Delete] - delete whole forward-word
bindkey '^[[3;5~' kill-word
# [Ctrl-RightArrow] - move forward one word
bindkey '^[[1;5C' forward-word
# [Ctrl-LeftArrow] - move backward one word
bindkey '^[[1;5D' backward-word
# [Ctrl-RightArrow] - move forward one word
bindkey '^L' forward-word
# [Ctrl-LeftArrow] - move backward one word
bindkey '^H' backward-word
# [Ctrkl-Shift-k] - kill from cursor backwards
bindkey '7;6u' backward-kill-line
# [Space] - don't do history expansion
bindkey ' ' magic-space
# [Ctrl-Shift-l] clear screen
bindkey '8;6u' clear-screen

# Edit the current command line in $EDITOR
autoload -U edit-command-line
zle -N edit-command-line
bindkey '^[e' edit-command-line

################# FUNCTIONS ###################################

function acs() {
	(($+commands[python3])) || {
		echo "[error] No python executable detected"
		return
	}
	alias | python3 "$ZDOTDIR/cheatsheet.py" "$@"
}

function mkcd() {
	mkdir --parents "$1" && cd "$1"
}

function gi() {
	curl -sLw \"\\\n\" https://www.toptal.com/developers/gitignore/api/"$@"
}

function d() {
	if [[ -n $1 ]]; then
		dirs "$@"
	else
		dirs -v | head -n 15
	fi
}
compdef _dirs d
######## PLUGINS & THEMES #############--------------------------------------------------
# source /usr/share/zsh-theme-powerlevel10k/powerlevel10k.zsh-theme
source $ZPLUGINS/zsh-autosuggestions/zsh-autosuggestions.plugin.zsh
source $ZPLUGINS/zsh-history-substring-search/zsh-history-substring-search.zsh
source $ZPLUGINS/zsh-syntax-highlighting/zsh-syntax-highlighting.plugin.zsh
#
#
###############################################################
# eval "$(oh-my-posh init zsh --config $ZDOTDIR/xero.omp.json)"
eval "$(starship init zsh)"
eval "$(direnv hook zsh)"
eval "$(zoxide init zsh --cmd cd)"

# To customize prompt, run `p10k configure` or edit ~/.config/zsh/.p10k.zsh.
# [[ ! -f ~/.config/zsh/.p10k.zsh ]] || source ~/.config/zsh/.p10k.zsh
