# dotfiles

Personal macOS dotfiles managed with [chezmoi](https://www.chezmoi.io/).

## Stack

- **Shell:** Minimal Zsh (`ZDOTDIR=~/.config/zsh`) + [Sheldon](https://sheldon.cli.rs/) (`zsh-defer`, `fzf-tab`, `zsh-autosuggestions`, `fast-syntax-highlighting`) + [Starship](https://starship.rs/)
- **Runtime & Packages:** [mise](https://mise.jdx.dev/) + Homebrew (`~/.config/homebrew/Brewfile`, auto-synced via `run_onchange_after_` hook)
- **VCS:** Git (+ `git-delta`, `lazygit`, `diffview` mergetool) & [Jujutsu (`jj`)](https://jj-vcs.github.io/jj/)
- **CLI Toolkit:** `atuin`, `zoxide`, `fzf`, `fd`, `ripgrep`, `bat`, `eza`, `yazi`, `jq`, `fx`, `gh`
- **Scripts:** `~/.local/bin/agyp`, `~/.local/bin/rcopy`

## Bootstrap on a New Machine

```sh
sh -c "$(curl -fsLS get.chezmoi.io)" -- init --apply LunEyx
```

## Daily Workflow

```sh
chezmoi edit ~/.config/zsh/.zshrc   # Edit and auto-apply on save (alias: ce)
chezmoi diff                        # Preview pending changes
chezmoi apply                       # Apply source state to $HOME
chezmoi re-add                      # Sync manual edits from $HOME back into source
chezmoi cd                          # Jump into ~/.local/share/chezmoi to commit/push
sheldon lock --update               # Update Zsh plugins
```

## Secrets (macOS Keychain)

Store secrets in macOS Keychain rather than committing plaintext credentials:

```sh
security add-generic-password -a "$USER" -s "MY_API_KEY" -w
```

- **At runtime (preferred):** `MY_API_KEY="$(keychain-get MY_API_KEY)" some-command`
- **In chezmoi `.tmpl` files:** `{{ keyring "MY_API_KEY" .chezmoi.username }}`
