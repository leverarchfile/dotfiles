#!/bin/sh

alias cl="clear"
alias grep="ugrep --color=auto"
alias l="eza -la --color=auto --group-directories-first"
alias ls="ls --color=auto -h"
alias lt="eza --tree --level=2 --git -a"
alias ltree="eza --tree --level=2 --long --git -a"
alias ..="cd .."

alias sync-server="ssh -L 9988:localhost:8384 server"
alias sync-remote="ssh -L 9987:localhost:8384 jenasoffice"

alias tr="trash"
alias trr="trash restore"
alias tu="trash restore -r 0" # restore last trashed item

alias ga="cd ~/archive"
alias gb="cd ~/dotfiles/local/bin"
alias gc="cd ~/.config"
alias gd="cd ~/downloads"
alias g.="cd ~/dotfiles/config"
alias gf="cd ~/documents"
alias go="cd ~/org"
alias gp="cd ~/pictures"
alias gs="cd ~/pictures/screenshots"
alias gt="cd ~/.local/share/Trash/files"

# fj commands are run as: fj --host http://git.leverarchfile.org
# and adds one command that fj doesn't have:
#   fj collab REPO ACCOUNT        give ACCOUNT pull and push access to leo/REPO
#   fj collab REPO ACCOUNT read   give ACCOUNT pull-only access
#   e.g. fj collab my-repo dave
function fj {
  if [[ $1 == collab ]]; then
    curl -fsS -X PUT \
      -H "Authorization: token $(pass show forgejo-token | head -n1)" \
      -H "Content-Type: application/json" \
      -d "{\"permission\":\"${4:-write}\"}" \
      "http://git.leverarchfile.org/api/v1/repos/leo/$2/collaborators/$3" \
    && echo "added $3 to leo/$2 (${4:-write})"
  else
    command fj --host http://git.leverarchfile.org "$@"
  fi
}

