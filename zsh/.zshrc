# ── tmux: auto-attach in Ghostty and over SSH ────────────
if command -v tmux &>/dev/null && [[ -z $TMUX && -z $INSIDE_EMACS ]] \
   && [[ $TERM_PROGRAM == ghostty || -n $SSH_CONNECTION ]]; then
  if [[ -n $(tmux list-clients -t main 2>/dev/null) ]]; then
    tmux new-session            # main is already open elsewhere: start a fresh session
  else
    tmux new-session -A -s main # attach to main, or create it
  fi
fi

# ── History ──────────────────────────────────────────────
HISTFILE=~/.zsh_history
HISTSIZE=50000
SAVEHIST=50000
setopt HIST_IGNORE_ALL_DUPS HIST_IGNORE_SPACE HIST_REDUCE_BLANKS
setopt SHARE_HISTORY EXTENDED_HISTORY
setopt AUTO_CD INTERACTIVE_COMMENTS

# ── Completion ───────────────────────────────────────────
# zsh-completions (pacman) installs into /usr/share/zsh/site-functions, already on fpath
autoload -Uz compinit && compinit
zstyle ':completion:*' menu select
zstyle ':completion:*' matcher-list 'm:{a-z}={A-Z}'

# ── Vi mode ──────────────────────────────────────────────
bindkey -v
KEYTIMEOUT=1
bindkey '^A' beginning-of-line
bindkey '^E' end-of-line
bindkey '^?' backward-delete-char

function zle-keymap-select {
  if [[ ${KEYMAP} == vicmd ]]; then
    echo -ne '\e[2 q'   # block cursor = normal mode
  else
    echo -ne '\e[6 q'   # bar cursor = insert mode
  fi
}
zle -N zle-keymap-select

# ── Aliases ──────────────────────────────────────────────
if command -v eza &>/dev/null; then
  alias ls='eza --group-directories-first'
  alias ll='eza -lah --group-directories-first --git'
  alias la='eza -a --group-directories-first'
  alias lt='eza --tree --level=2'
elif [[ "$OSTYPE" == darwin* ]]; then
  alias ls='ls -G'; alias ll='ls -lahG'; alias la='ls -AG'
else
  alias ls='ls --color=auto'; alias ll='ls -lah --color=auto'; alias la='ls -A --color=auto'
fi
alias grep='grep --color=auto'
alias c='clear'
alias ..='cd ..'
alias ...='cd ../..'
alias gs='git status'
alias ga='git add'
alias gc='git commit'
alias gp='git push'
alias gl='git log --oneline --graph --decorate'
alias lg='lazygit'

# ── Emacs client ─────────────────────────────────────────
alias e='emacsclient -c --no-wait --alternate-editor=""'
alias et='emacsclient -t --alternate-editor=""'

# ── Secrets (not in git) ─────────────────────────────────
[[ -f ~/.secrets ]] && source ~/.secrets

# ── Tools ────────────────────────────────────────────────
command -v mise   &>/dev/null && eval "$(mise activate zsh)"
command -v zoxide &>/dev/null && eval "$(zoxide init zsh)"
if command -v fzf &>/dev/null; then
  source <(fzf --zsh)   # Ctrl+R history, Ctrl+T files, Alt+C cd
  export FZF_DEFAULT_OPTS="--height 40% --layout reverse --border \
    --color=bg+:#3c3836,bg:#282828,spinner:#fb4934,hl:#928374,fg:#ebdbb2,header:#928374 \
    --color=info:#8ec07c,pointer:#fb4934,marker:#fb4934,fg+:#ebdbb2,prompt:#fb4934,hl+:#fb4934"
fi

# ── Plugins (pacman on Linux, Homebrew on macOS) ─────────
for p in \
  /usr/share/zsh/plugins/zsh-autosuggestions/zsh-autosuggestions.zsh \
  /opt/homebrew/share/zsh-autosuggestions/zsh-autosuggestions.zsh; do
  [[ -f $p ]] && source $p && break
done
ZSH_AUTOSUGGEST_HIGHLIGHT_STYLE='fg=#928374'
ZSH_AUTOSUGGEST_STRATEGY=(history completion)
bindkey '^F' autosuggest-accept

# ── Prompt ───────────────────────────────────────────────
command -v starship &>/dev/null && eval "$(starship init zsh)"

# ── Syntax highlighting: must be sourced last ────────────
for p in \
  /usr/share/zsh/plugins/zsh-syntax-highlighting/zsh-syntax-highlighting.zsh \
  /opt/homebrew/share/zsh-syntax-highlighting/zsh-syntax-highlighting.zsh; do
  [[ -f $p ]] && source $p && break
done

# t <name>: attach to a tmux session, or create it (default: main)
t() { tmux new-session -A -s "${1:-main}"; }
