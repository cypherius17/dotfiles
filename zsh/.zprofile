# macOS: Homebrew (in .zprofile because macOS's path_helper reorders PATH for login shells)
[[ -x /opt/homebrew/bin/brew ]] && eval "$(/opt/homebrew/bin/brew shellenv)"
