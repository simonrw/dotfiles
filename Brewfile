require_relative("brew_helpers")

# Taps

tap "coreykaylor/tap", trusted: { formulae: ["coreykaylor/tap/diffbandit"] }
tap "cormacrelf/tap", trusted: { formulae: ["cormacrelf/tap/dark-notify"] }
tap "cue-labs/tap", trusted: { casks: ["cue-labs/tap/cue"] }
tap "docker/tap", trusted: { casks: ["docker/tap/sbx"] }
tap "gammons/tap", trusted: { casks: ["gammons/tap/slk"] }
tap "hammerspoon/tap", trusted: { casks: ["hammerspoon/tap/hammerspoon2"] }
tap "railwaycat/emacsmacport", trusted: { casks: ["railwaycat/emacsmacport/emacs-mac"] }
tap "simonrw/tap", trusted: true

# Brews

brew "atuin"
brew "autoconf"
brew "automake"
brew "awscli"
brew "bacon"
brew "bash"
brew "bat"
brew "bob"
brew "cargo-nextest"
brew "cfitsio"
brew "cmake"
brew "colima" if Helpers.docker_emulator == 'colima'
brew "container"
brew "coreutils"
brew "coreykaylor/tap/diffbandit"
brew "cormacrelf/tap/dark-notify"
brew "curl"
brew "delta"
brew "dive"
brew "docker-buildx" if Helpers.docker_emulator == 'colima'
brew "docker-compose" if Helpers.docker_emulator == 'colima'
brew "docker-credential-helper" if Helpers.docker_emulator == 'colima'
brew "docker" if Helpers.docker_emulator == 'colima'
brew "duckdb"
brew "dumbpipe"
brew "dust"
brew "e2fsprogs"
brew "eza"
brew "fd"
brew "ffmpeg"
brew "fish"
brew "fx"
brew "fzf"
brew "gawk"
brew "gh"
brew "git-absorb"
brew "git-lfs"
brew "git"
brew "gitleaks"
brew "gnu-sed"
brew "go"
brew "gpg"
brew "graphviz"
brew "grep"
brew "helix"
brew "herdr"
brew "hey"
brew "htop"
brew "hyperfine"
brew "imagemagick"
brew "ispell"
brew "jjui"
brew "jless"
brew "jq"
brew "jujutsu"
brew "lazygit"
brew "lima"
brew "lua"
brew "luajit"
brew "make"
brew "mas"
brew "mise"
brew "mkcert"
brew "mosh"
brew "ncdu"
brew "node_exporter"
brew "node"
brew "nono"
brew "openssh"
brew "pandoc"
brew "pkg-config"
brew "pnpm"
brew "pstree"
brew "python"
brew "qemu"
brew "reattach-to-user-namespace"
brew "ripgrep"
brew "rsync"
brew "sqlite3"
brew "tmux"
brew "tokei"
brew "tree-sitter-cli"
brew "universal-ctags"
brew "usage"
brew "uv"
brew "viddy"
brew "watchexec"
brew "weave"
brew "worktrunk"
brew "xcodegen" if not Helpers.is_work
brew "xh"
brew "yt-dlp"
brew "zsh"


# for localStack

brew "aws-sam-cli"
brew "bitwarden-cli"
brew "snappy"

# Casks

## music

cask "ableton-live-lite" if Helpers.hostname == "mm"
cask "focusrite-control-2" if not Helpers.is_work

## other

cask "1password-cli"
cask "1password"
cask "blender"
cask "cue-labs/tap/cue"
cask "daisydisk"
cask "discord" if not Helpers.is_work
cask "docker-desktop" if Helpers.docker_emulator == "docker-desktop"
cask "docker/tap/sbx"
cask "dotnet-sdk"  if not Helpers.is_work # for godot-mono
cask "firefox"
cask "fluidvoice"
cask "font-jetbrains-mono-nerd-font"
cask "gammons/tap/slk"
cask "ghostty"
cask "gimp"
cask "godot-mono" if not Helpers.is_work
cask "google-drive" if Helpers.is_work
cask "hammerspoon/tap/hammerspoon2"
cask "helium-browser"
cask "iina"
cask "inkscape"
cask "karabiner-elements"
cask "linear"
cask "mitmproxy"
cask "ngrok"
cask "notion" if Helpers.is_work
cask "obs"
cask "obsidian"
cask "ollama-app"
cask "photocraft"
cask "pocket-casts"
cask "railwaycat/emacsmacport/emacs-mac"
cask "reaper" if not Helpers.is_work
cask "shotcut"
cask "slack"
cask "steam" if not Helpers.is_work
cask "t3-code@nightly"
cask "tailscale-app"
cask "todoist-app" if Helpers.is_work
cask "utm"
cask "visual-studio-code"
cask "vorssaint"
cask "wacom-tablet" if not Helpers.hostname == "mba"
cask "whatsapp"
cask "zed-delta" if not Helpers.is_work
cask "zed"
cask "zoom"

# for LocalStack

cask "clockify" if Helpers.is_work
cask "session-manager-plugin" if Helpers.is_work
