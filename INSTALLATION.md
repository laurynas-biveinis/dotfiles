# Installation

Shell startup configuration is provided for Zsh.

```sh
cd
git clone --recurse-submodules git@github.com:laurynas-biveinis/dotfiles.git
(cd dotfiles && \
    git remote add origin-ro https://github.com/laurynas-biveinis/dotfiles.git)
```

Create `~/.zshenv_private`, if needed for any environment variables whose names
or values should be private or just different between systems, i.e. `NAME`,
`ORGANIZATION`. Then `chmod 600` it.

Create `~/dotfiles/dotfiles/extra_modules` with extra modules to include, e.g.
"emacs nightly".

If "nightly" is one of those modules, `mkdir -p ~/Library/LaunchAgents`

If "wakatime" is enabled then, on macOS

```sh
brew install wakatime-cli
```

On Linux

```sh
pipx install wakatime
```

put .wakatime.cfg into $HOME, `chmod 600` it.

Create potentially-empty directories so that `stow` does not symlink them:

```sh
cd
mkdir -p .config/gh .config/git .gnupg usr usr/bin usr/src vilniusdb
chmod 700 .gnupg
```

Check that existing `~/.ssh/config`, `~/.zshenv`, `~/.zshrc` &
`~/.config/git/ignore` files are OK to overwrite, rm them, and
`cd ~/dotfiles && stow $(cat dotfiles/base_modules) $(cat dotfiles/extra_modules)`

If "emacs" is enabled in `dotfiles/extra_modules`, then

```sh
ln -sf $HOME/Documents/secrets.el $HOME/secrets.el
ln -sf $HOME/Documents/.hunspell_en_US $HOME/.hunspell_en_US
```

and put `authinfo.gpg` in $HOME. `chmod 600` it.

In Emacs, do `(all-the-icons-install-fonts)`.

If "gh" is enabled, then `gh auth login --git-protocol ssh`

If "nightly" is enabled, then `launchctl load ~/Library/LaunchAgents/nightly.plist`

Change shell:

```sh
chsh
```

log out, log in again.
