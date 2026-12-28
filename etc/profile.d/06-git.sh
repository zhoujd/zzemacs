### Git functions

# Add git prompt to PS1
gitprompt() {
    # we pass 2 parameters to __git_ps1 as pre and post which are strings.
    export PROMPT_COMMAND='__git_ps1 "\u@\h:\W" "\\\$ "'

    # if .git-prompt.sh exists, set options and execute it
    if [ -f ~/.git-prompt.sh ]; then
        GIT_PS1_SHOWDIRTYSTATE=true
        GIT_PS1_SHOWSTASHSTATE=true
        GIT_PS1_SHOWUNTRACKEDFILES=true
        GIT_PS1_SHOWUPSTREAM="auto"
        GIT_PS1_HIDE_IF_PWD_IGNORED=true
        GIT_PS1_SHOWCOLORHINTS=true
        . ~/.git-prompt.sh
    fi
}

# Jump to a worktree by matching branch or folder name
wtcd() {
    dir=$(git worktree list | grep "$1" | head -n 1 | awk '{print $1}')
    if [ -n "$dir" ] && [ -d "$dir" ]; then
        cd "$dir" || return
    else
        echo "Worktree matching '$1' not found" >&2
        return 1
    fi
}

# Create a sibling worktree + branch and immediately cd into it
wtgo() {
    git wta "$1" "$2" && wtcd "$1"
}

# Remove a worktree by name and delete its local branch
wtrm() {
    dir=$(git worktree list | grep "$1" | head -n 1 | awk '{print $1}')
    branch=$(git worktree list | grep "$1" | head -n 1 | sed -n 's/.*\[\(.*\)\].*/\1/p')
    if [ -n "$dir" ]; then
        git worktree remove "$dir" && [ -n "$branch" ] && git branch -d "$branch"
    else
        echo "Worktree matching '$1' not found" >&2
        return 1
    fi
}
