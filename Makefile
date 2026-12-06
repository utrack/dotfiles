PACKAGES := bin dconf doomemacs git gtk i3 kde nnn nushell picom psd psql scripts starship tmux vim xcompose xresources zellij zsh

.PHONY: install stow unstow setup

install: stow setup

stow:
	stow $(PACKAGES)

unstow:
	stow -D $(PACKAGES)

setup:
	sh -c "$$(curl -Ls https://raw.githubusercontent.com/jarun/nnn/master/plugins/getplugs)"
	git submodule update --init --recursive
# make sure kde starts itself via the script (so i3 can start)
	kwriteconfig6 --file startkderc --group General --key systemdBoot false
