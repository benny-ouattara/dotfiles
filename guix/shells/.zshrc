# /etc/profile is written for sh and runs `unset PATH'. In zsh that also
# unsets the `path' array, and exporting PATH again does not bring it back:
# oh-my-zsh's git plugin then fails with "bad math expression" at startup.
(( ${+path} )) || path=(${(s.:.)PATH})

# oh-my-zsh is not managed by Guix: install it once into ~/.oh-my-zsh.
export ZSH="$HOME/.oh-my-zsh"
# The prompt is starship (below), so no oh-my-zsh theme.
ZSH_THEME=""
plugins=(fzf git podman sudo tailscale aliases aws history)

export FZF_BASE=/home/ben/.guix-home/profile/bin/fzf
export FZF_DEFAULT_COMMAND='fd --type f --hidden --follow --exclude .git'
source $ZSH/oh-my-zsh.sh

export GPG_TTY=$(tty)
eval "$(direnv hook zsh)"
if [ -S $XDG_RUNTIME_DIR/ssh-agent/socket ]; then
    export SSH_AUTH_SOCK=$XDG_RUNTIME_DIR/ssh-agent/socket
    # Keys expire from the agent after 1h30 (home/config.scm); add them back
    # only when they are missing, not on every shell start.
    if ! ssh-add -l >/dev/null 2>&1; then
        ssh-add -q ~/.ssh/jazacash ~/.ssh/id_rsa
    fi
fi

# Gems installed with `gem install --user-install', whatever the Ruby version
path+=(~/.local/share/gem/ruby/*/bin(N))

export MANPAGER="bat -plman"

alias ls='eza'
alias less='bat'
alias tree='eza --long --tree'
alias reload='exec $SHELL -l'
alias us='up status'
alias ur='up system-reconfigure'
alias uh='up home-reconfigure'
alias guix-rm-cache="sudo rm -rf ~/.cache/guix/"
alias pc="podman-compose"
alias edit="emacsclient -t"
alias vim="nvim"
alias info="info --vi-keys"
# Reuse one session instead of leaving a randomly named one running per
# launch (same alias as on kite).
alias zj="zellij attach -c main"
alias claw-edit="emacs /home/openclaw/.openclaw"
alias tail-ollama="lnav ~/.local/state/log/ollama.logs"
alias tail-tailscale="TERM=xterm-256color sudo lnav /var/log/tailscaled.log"

if [ -f ~/Code/google-cloud-sdk/path.zsh.inc ]; then
    source ~/Code/google-cloud-sdk/path.zsh.inc
fi

oc-podman() {
    sudo -i -u openclaw podman "$@"
}

oc-setup() {
    sudo -i -u openclaw /home/openclaw/run-openclaw-podman.sh launch setup
}

# The CLI runs from the image the gateway container is running, so the two are
# always the same version (the image is pinned in the openclaw service).
_oc_image() {
    sudo -i -u openclaw podman container inspect openclaw --format '{{.ImageName}}'
}

openclaw() {
    sudo -i -u openclaw podman run -it --rm \
        --name openclaw-cli \
        --network container:openclaw \
        --userns keep-id \
        -v "/home/openclaw/.openclaw:/home/node/.openclaw:rw,z" \
        "$(_oc_image)" \
        openclaw "$@"
}

openclaw-onboard() {
    sudo -i -u openclaw podman run -it --rm \
        --name openclaw-cli \
        --userns keep-id \
        -v "/home/openclaw/.openclaw:/home/node/.openclaw:rw,z" \
        "$(_oc_image)" \
    node dist/index.js onboard 
}

oc-cli-shell() {
    sudo -i -u openclaw podman run -it --rm \
        --name openclaw-cli \
        --network container:openclaw \
        --userns keep-id \
        -v "/home/openclaw/.openclaw:/home/node/.openclaw:rw,z" \
        "$(_oc_image)" \
        /bin/sh
}

oc-gateway-shell() {
    sudo -i -u openclaw podman exec -it openclaw /bin/sh
}

# Simple completion for the up command
_up() {
    local makefile="$HOME/Code/dotfiles/guix/Makefile"
    reply=($(grep -oE '^[a-zA-Z_-]+:' "$makefile" | sed 's/://'))
}
compctl -K _up up

# Prompt colors follow the desktop theme (guix/scripts/theme-switch)
if [[ -f ~/.config/theme/current/starship.toml ]]; then
    export STARSHIP_CONFIG=~/.config/theme/current/starship.toml
else
    export STARSHIP_CONFIG=~/Code/dotfiles/starship.toml
fi
eval "$(starship init zsh)"
eval "$(zoxide init zsh)"

alias ff='fzf --preview "bat --color=always {}"'
alias c='claude'
alias cx='claude --dangerously-skip-permissions'
