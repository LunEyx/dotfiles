# Editor & tools
alias vim='nvim'
alias lg='lazygit'
alias ce='chezmoi edit'

# AI & clipboard helpers
alias '??'='agy --model "Gemini Helium (Low)" -p'
alias tcopy='tee /dev/tty | pbcopy'

# Modern ls replacements via eza
if (( $+commands[eza] )); then
  alias ls='eza --icons --group-directories-first'
  alias ll='eza -la --icons --git --group-directories-first'
  alias la='eza -a --icons --group-directories-first'
  alias lt='eza --tree --level=2 --icons --group-directories-first'
fi

# Yazi shell wrapper: cd into the directory where you quit yazi
if (( $+commands[yazi] )); then
  y() {
    local tmp cwd
    tmp="$(mktemp -t "yazi-cwd.XXXXXX")"
    yazi "$@" --cwd-file="$tmp"
    if cwd="$(command cat -- "$tmp")" && [[ -n "$cwd" && "$cwd" != "$PWD" ]]; then
      builtin cd -- "$cwd"
    fi
    rm -f -- "$tmp"
  }
fi

# Lazy macOS Keychain secret lookup: e.g. GEMINI_API_KEY="$(keychain-get GEMINI_API_KEY)" cmd
if [[ "$OSTYPE" == darwin* ]]; then
  keychain-get() {
    if [[ -z "${1:-}" ]]; then
      echo "Usage: keychain-get <service-name>" >&2
      return 1
    fi
    security find-generic-password -a "$USER" -s "$1" -w
  }
fi
