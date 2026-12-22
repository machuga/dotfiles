# Clear and set the path
export DOCKER_HOST=unix:///run/user/$(id -u)/podman/podman.sock # lazydocker stuff
export N_PREFIX=$HOME/.n

PATH=""
PATH=/usr/local/bin:/usr/local/sbin:/usr/bin:/bin:/usr/sbin:/sbin:.:/bin:$HOME/.local/bin:$HOME/bin:$HOME/.emacs.d/bin:$HOME/.config/emacs/bin
PATH=$N_PREFIX/bin:$PATH
PATH=$HOME/.rbenv/shims:$PATH # rbenv
PATH=$HOME/.cargo/bin:$PATH # cargo
export PATH=./bin:$PATH

# Not same as ZDOTDIR which was causing some headaches for me
export ZDIR=$HOME/.config/zsh
export HISTFILE=$HOME/.zsh_history
export TERMINAL=ghostty
export LANG="en_US.UTF-8"
export LC_ALL="en_US.UTF-8"
#. "$HOME/.cargo/env"
eval "$(rbenv init -)"
