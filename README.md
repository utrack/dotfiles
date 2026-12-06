# dotfiles
My collection of dotfiles

Checkout to any folder and run `make`. It stows all packages into `$HOME` (see `.stowrc`) and runs the setup steps (`make stow`, `make setup`, `make unstow`).
Or use `stow` to enable configs you need:
```
stow i3
stow zsh
stow xresources
```
etc.
