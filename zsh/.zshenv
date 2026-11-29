# Read by every zsh (interactive, login, scripts, `ssh host cmd`): keep it fast, no output.
typeset -U path PATH
path=($HOME/.local/bin $HOME/.config/emacs/bin $HOME/go/bin $HOME/.npm-global/bin $path)
export PATH

export EDITOR='emacsclient -t --alternate-editor=""'
export VISUAL="$EDITOR"
export BAT_THEME=gruvbox-dark
