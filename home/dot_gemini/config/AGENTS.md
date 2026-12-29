# Environment & CLI Tools

- OS: macOS (Apple Silicon, Homebrew under `/opt/homebrew`).
- Runtimes (`node`, `pnpm`, `python`, `uv`) are managed by `mise` (no `nvm`/`pyenv`).
- Prefer `rg` and `fd` over `grep` and `find` in shell commands; `jq` and `gh` are available.
- Use plain non-interactive output (`git --no-pager`, `cat`, `ls`) rather than interactive/formatted wrappers (`delta`, `bat`, `eza`, `lazygit`, `yazi`, `fzf`).
- Personal dotfiles are managed with `chezmoi` (`~/.local/share/chezmoi`).
