set -gx LANG en_GB.UTF-8
set -gx LC_ALL en_GB.UTF-8
set -gx LC_CTYPE en_GB.UTF-8

# Dark/light theme detection
if is-dark-theme
    set -gx __IS_DARK_THEME 1
else
    set -gx __IS_DARK_THEME 0
end

# FZF
set -gx FZF_CTRL_T_COMMAND 'fd --no-ignore --hidden --type f'
set -gx FZF_DEFAULT_COMMAND "rg --files --no-ignore --hidden --follow -g '!{.git,venv,node_modules}/*' 2>/dev/null"
if test "$__IS_DARK_THEME" = 1
    set -gx FZF_DEFAULT_OPTS '--tiebreak begin --ansi --no-mouse --tabstop 4 --inline-info --color dark'
else
    set -gx FZF_DEFAULT_OPTS '--tiebreak begin --ansi --no-mouse --tabstop 4 --inline-info --color light'
end

set -gx GNUPGHOME $HOME/.gnupg
set -gx JQ_COLORS '1;30:0;37:0;37:0;37:0;32:1;37:1;37'
set -gx XDG_CACHE_HOME $HOME/.cache
set -gx XDG_CONFIG_HOME $HOME/.config
set -gx XDG_DATA_HOME $HOME/.local/share
set -gx XDG_STATE_HOME $HOME/.local/state
set -gx OPENSPEC_TELEMETRY 0

if test "$__IS_DARK_THEME" = 1
    set -gx BAT_CONFIG_PATH $HOME/.config/bat/dark/config
    set -gx GLAMOUR_STYLE dark
    set -gx K9S_SKIN catppuccin-macchiato
else
    set -gx BAT_CONFIG_PATH $HOME/.config/bat/light/config
    set -gx GLAMOUR_STYLE light
    set -gx K9S_SKIN catppuccin-latte
end

set -gx PAGER bat
set -gx PYTHONUNBUFFERED 1
set -gx MANPAGER "nvim +Man!"
set -gx MANPATH /opt/homebrew/share/man $MANPATH

set -gx BUILD_PREFIX $HOME/.local
set -gx GOPATH $HOME/dev/gocode
set -gx REVIEW_BASE main
set -gx SESSION_BACKEND tmux
set -gx NIXPKGS_ALLOW_UNFREE 1
set -gx NTFY_TOPIC simonrw-notify
set -gx NTFY_DEFAULT_TOPIC $NTFY_TOPIC
set -gx NODE_PATH $HOME/.npm-packages/lib/node_modules
set -gx NODE_COMPILE_CACHE $HOME/.cache/nodejs-compile-cache
set -gx PYTHONPYCACHEPREFIX $HOME/.python-cache
set -gx EDITOR nvim
set -gx MISE_PIPX_UVX true
set -gx HOMEBREW_NO_ANALYTICS 1
set -gx HOMEBREW_NO_AUTO_UPDATE 1
set -gx CLAUDE_CODE_NO_FLICKER 1
set -gx CLAUDE_MONITOR_URL https://csm.tortoise-bearded.ts.net

# PATH (highest priority first)
fish_add_path /opt/homebrew/opt/gnu-sed/libexec/gnubin
fish_add_path $BUILD_PREFIX/bin
fish_add_path $HOME/.bin
fish_add_path $HOME/.local/share/bob/nvim-bin
fish_add_path "$HOME/Library/Application Support/bob/nvim-bin"
fish_add_path /usr/local/bin
fish_add_path $HOME/.cargo/bin
fish_add_path $HOME/bin
fish_add_path $GOPATH/bin
fish_add_path $HOME/.npm-packages/bin
fish_add_path /opt/homebrew/bin
fish_add_path /opt/homebrew/sbin
fish_add_path --append $HOME/Applications/PyCharm.app/Contents/MacOS
fish_add_path --append /opt/homebrew/opt/grep/libexec/gnubin
fish_add_path --append /opt/homebrew/opt/curl/bin
fish_add_path --append /opt/homebrew/opt/make/libexec/gnubin
fish_add_path --append /opt/homebrew/opt/coreutils/libexec/gnubin
fish_add_path --append /opt/homebrew/opt/sqlite/bin
fish_add_path --append $HOME/.rd/bin
fish_add_path --append $HOME/.config/emacs/bin
fish_add_path --append $HOME/.antigravity/antigravity/bin

# Disable 1Password biometric unlock over SSH
if set -q SSH_CONNECTION
    set -gx OP_BIOMETRIC_UNLOCK_ENABLED false
end

# GPG TTY
if isatty
    set -gx GPG_TTY (tty)
end

# SSH agent
function __fish_load_ssh_agent_env
    test -f ~/.ssh/agent.fish; or return 1
    source ~/.ssh/agent.fish
    set -q SSH_AGENT_PID; and kill -0 $SSH_AGENT_PID 2>/dev/null
end

function __fish_start_ssh_agent
    mkdir -p ~/.ssh/agent
    ssh-agent -c | string replace 'setenv' 'set -gx' | string replace ';' '' | source
    set -l statuses $pipestatus
    test $statuses[1] -eq 0; and test $statuses[-1] -eq 0; or return 1
    printf "set -gx SSH_AUTH_SOCK %s\nset -gx SSH_AGENT_PID %s\n" $SSH_AUTH_SOCK $SSH_AGENT_PID >~/.ssh/agent.fish
end

if test (uname -s) = Darwin
    # Share the GUI agent rather than starting another one when switching shells.
    if test -S "$HOME/.ssh/macos-agent.sock"
        set -gx SSH_AUTH_SOCK "$HOME/.ssh/macos-agent.sock"
        set -e SSH_AGENT_PID
    end
else if not __fish_load_ssh_agent_env
    __fish_start_ssh_agent
    set -e SSH_AUTH_SOCK SSH_AGENT_PID
end

function ssh-add-all
    find -L ~/.ssh -type f -name "id_*" -and -not -name "*.pub" | xargs ssh-add
end
