#!/usr/bin/env bash
#
################################################################################
#
# Of the theme that I have declared to you, I will now that ye make in harmony
# together a Great Music. And since I have kindled you with the Flame
# Imperishable, ye shall show forth your powers in adorning this theme, each
# with his own thoughts and devices, if he will. But I will sit and hearken,
# and be glad that through you great beauty has been wakened into song.
#
#   — Eru Ilúvatar, The Silmarillion
#
################################################################################
#
# Bootstrap script for ~/.config
#
# A declarative system for bootstrapping macOS (and potentially Linux) with:
# - Homebrew package management
# - macOS defaults configuration
# - Shell setup (fish)
# - Window manager configuration (yabai + skhd)
# - Development tools (git, ssh, gpg)
# - Emacs configuration
#
################################################################################

set -euo pipefail

#
# OS Detection
#

KERNEL_NAME=$(uname -s | tr '[:upper:]' '[:lower:]')
KERNEL_RELEASE=$(uname -r | tr '[:upper:]' '[:lower:]')
OS_NAME="unknown"
OS_VERSION="unknown"

case $KERNEL_NAME in
  darwin)
    OS_NAME=macos
    OS_VERSION=$(sw_vers -productVersion)
    ;;
  linux)
    case $KERNEL_RELEASE in
      *arch*|*coreos*)
        OS_NAME="arch"
        ;;
    esac
    ;;
  *)
    ;;
esac

#
# User & Paths
#

if [ -z "${USER:-}" ]; then
  USER=$(whoami)
fi

export XDG_CONFIG_HOME="${XDG_CONFIG_HOME:-$HOME/.config}"
export XDG_DATA_HOME="${XDG_DATA_HOME:-$HOME/.local/share}"
export XDG_CACHE_HOME="${XDG_CACHE_HOME:-$HOME/.cache}"

# Resolve the real location of this script even when invoked directly
# (readlink on a non-symlink prints nothing, which used to leave SCRIPT_DIR
# pointing at the caller's cwd).
ERU_SOURCE="${BASH_SOURCE[0]}"
if [[ -L "$ERU_SOURCE" ]]; then
  ERU_SOURCE="$(readlink "$ERU_SOURCE")"
fi
SCRIPT_DIR="$(cd "$(dirname "$ERU_SOURCE")" && pwd)"
mkdir -p "$HOME/.local/bin"

# Checkout of this repo. On macOS it is $XDG_CONFIG_HOME itself; on a Coder
# box ~/.config already belongs to other tools, so the repo lives elsewhere
# (~/.environment) and repo files are found relative to the script.
ERU_HOME="$SCRIPT_DIR"

# Private counterpart of this repo. Optional: everything works without it,
# machines with access get private bits (Claude CLAUDE.md, auto-memory).
PRIVATE_CONFIG_HOME="${PRIVATE_CONFIG_HOME:-$HOME/.config-private}"
PRIVATE_CONFIG_REPO="${PRIVATE_CONFIG_REPO:-git@github.com:d12frosted/environment-private.git}"

# yabai is built from source: upstream (asmvik/yabai) has no macOS 27 support
# and is no longer maintained. The fork carries the scripting addition offsets
# for macOS 27. Installed outside of Homebrew, so the sudoers entry pins a
# stable path.
YABAI_REPO="${YABAI_REPO:-https://github.com/AhsanFazal/yabai.git}"
YABAI_SRC="${YABAI_SRC:-$HOME/Developer/yabai}"
YABAI_BIN="/usr/local/bin/yabai"

#
# Logging Functions
#

RED='\033[0;31m'
GREEN='\033[0;32m'
BLUE='\033[0;34m'
YELLOW='\033[1;33m'
GRAY='\033[0;37m'
RESET='\033[0m'

function log() {
  echo -e "$*"
}

function error() {
  echo -e "${RED}✗ $*${RESET}" >&2
}

function success() {
  echo -e "${GREEN}✓ $*${RESET}"
}

function info() {
  echo -e "${BLUE}→ $*${RESET}"
}

function warn() {
  echo -e "${YELLOW}⚠ $*${RESET}"
}

function task_start() {
  local task=$1
  local description=${2:-$task}
  if [[ "$DRY_RUN" == "true" ]]; then
    log "${BLUE}[DRY RUN] $description${RESET}"
  else
    log "${BLUE}▶ $description${RESET}"
  fi
}

function task_complete() {
  local task=$1
  local description=${2:-$task}
  if [[ "$DRY_RUN" != "true" ]]; then
    success "$description"
  fi
}

function task_skip() {
  local reason=$1
  log "${GRAY}⊘ Skipped: $reason${RESET}"
}

function show_greeting() {
  cat << 'EOF'

            ╭────────────────────────────────────────────────╮
            │                                                │
            │        ⟡  The Ainulindalë Begins  ⟡            │
            │                                                │
            │     "In the beginning Eru, the One, who in     │
            │      the Elvish tongue is named Ilúvatar,      │
            │       made the Ainur of his thought..."        │
            │                                                │
            ╰────────────────────────────────────────────────╯

                        ✦       ✦       ✦
                    ✦       ⟡       ⟡       ✦
                        ⟡   Theme of   ⟡
                    ✦       ⟡       ⟡       ✦
                        ✦       ✦       ✦

          Shaping your environment with harmony and purpose...

EOF
}

function show_farewell() {
  cat << 'EOF'

                        ✦       ✦       ✦
                              ⟡   ⟡
                    "And great beauty has been
                       wakened into song."
                              ⟡   ⟡
                        ✦       ✦       ✦

EOF
}

#
# Helper Functions
#

function fail() {
  error "$1"
  exit 1
}

function check_command() {
  local cmd=$1
  local error_msg=${2:-"$cmd is not installed"}

  if ! command -v "$cmd" &> /dev/null; then
    if [[ "${DRY_RUN:-false}" == "true" ]]; then
      warn "$error_msg (skipping check in dry-run mode)"
      return 1
    elif [[ "${FORCE:-false}" == "true" ]]; then
      warn "$error_msg (continuing due to --force)"
      return 1
    else
      fail "$error_msg"
    fi
  fi
  return 0
}

function is_macos() {
  [[ "$OS_NAME" == "macos" ]]
}

function is_linux() {
  [[ "$KERNEL_NAME" == "linux" ]]
}

# Coder workspace (the Coder agent sets CODER=true in every session)
function is_coder() {
  [[ "${CODER:-}" == "true" ]]
}

function check_homebrew() {
  command -v brew &> /dev/null
}

# Create a symlink from source to target
# Usage: create_symlink source target [no_backup]
# If no_backup is "true", existing files are removed without backup
function create_symlink() {
  local source=$1
  local target=$2
  local no_backup=${3:-false}

  # Check if source exists
  if [[ ! -e "$source" ]]; then
    info "Skipping $target (source not found: $source)"
    return 0
  fi

  # Create target directory if needed
  local target_dir
  target_dir=$(dirname "$target")
  if [[ ! -d "$target_dir" ]]; then
    info "Creating directory: $target_dir"
    if [[ "$DRY_RUN" != "true" ]]; then
      mkdir -p "$target_dir"
    fi
  fi

  # Check if it's already the correct symlink
  if [[ -L "$target" ]] && [[ "$(readlink "$target")" == "$source" ]]; then
    info "Symlink already exists: $target → $source"
    return 0
  fi

  # Handle existing target
  if [[ -e "$target" || -L "$target" ]]; then
    if [[ "$no_backup" == "true" ]]; then
      info "Removing existing $target"
      if [[ "$DRY_RUN" != "true" ]]; then
        rm -f "$target"
      fi
    else
      local backup
      backup="${target}.backup.$(date +%Y%m%d_%H%M%S)"
      warn "Backing up existing $target to $backup"
      if [[ "$DRY_RUN" != "true" ]]; then
        mv "$target" "$backup"
      fi
    fi
  fi

  # Create symlink
  info "Creating symlink: $target → $source"
  if [[ "$DRY_RUN" != "true" ]]; then
    if ln -sf "$source" "$target"; then
      success "Created symlink: $target"
    else
      warn "Failed to create symlink: $target"
      return 1
    fi
  fi
}

# Claude Code names a project after its path, with every non-alphanumeric
# character replaced by '-'.
function claude_project_slug() {
  printf '%s' "$1" | sed 's/[^A-Za-z0-9]/-/g'
}

# Merge the Claude settings we own (environment-private
# claude/settings.coder.json) into ~/.claude/settings.json. Used where the
# settings file can't be a symlink: on a Coder box other tools keep their
# own hooks in it.
function merge_claude_settings() {
  local overlay="$PRIVATE_CONFIG_HOME/claude/settings.coder.json"
  local target="$HOME/.claude/settings.json"

  if [[ ! -f "$overlay" ]]; then
    info "No Claude settings overlay at $overlay"
    return 0
  fi
  if ! command -v jq &> /dev/null; then
    warn "jq is not installed; skipping Claude settings merge"
    return 0
  fi
  if [[ -L "$target" ]]; then
    warn "$target is a symlink; not merging into it"
    return 0
  fi

  local merged
  merged=$(mktemp)
  if [[ -f "$target" ]]; then
    jq -s '.[0] * .[1]' "$target" "$overlay" > "$merged"
  else
    jq '.' "$overlay" > "$merged"
  fi

  if [[ -f "$target" ]] && cmp -s "$merged" "$target"; then
    info "Claude settings already up to date"
  elif [[ "$DRY_RUN" == "true" ]]; then
    info "Would merge $overlay into $target"
  else
    mkdir -p "$(dirname "$target")"
    if [[ -f "$target" ]]; then
      cp "$target" "${target}.backup.$(date +%Y%m%d_%H%M%S)"
    fi
    cat "$merged" > "$target"
    success "Merged Claude settings from $overlay"
  fi
  rm -f "$merged"
}

# Run bin/private-sync every 30 minutes from cron (Linux has no launchd;
# Coder boxes have no systemd user session either).
function install_private_sync_cron() {
  if ! command -v crontab &> /dev/null; then
    warn "crontab is not available; private-sync will only run with eru"
    return 0
  fi

  local marker="# eru:private-sync"
  local log_dir="$XDG_DATA_HOME/private-sync"
  local line="*/30 * * * * PATH=/usr/local/bin:/usr/bin:/bin HOME=$HOME $ERU_HOME/bin/private-sync >>$log_dir/cron.log 2>&1 $marker"
  local current
  current=$(crontab -l 2>/dev/null || true)

  if grep -qxF "$line" <<< "$current"; then
    info "private-sync cron job already installed"
    return 0
  fi

  info "Installing private-sync cron job..."
  if [[ "$DRY_RUN" != "true" ]]; then
    mkdir -p "$log_dir"
    { grep -vF "$marker" <<< "$current" || true; echo "$line"; } | crontab -
    success "Installed private-sync cron job"
  fi
}

#
# Lock File Management
#

LOCK_FILE="$XDG_CACHE_HOME/eru/eru.lock"

function acquire_lock() {
  if [ -f "$LOCK_FILE" ]; then
    fail "Eru is already running. If this is an error, delete $LOCK_FILE"
  fi

  mkdir -p "$(dirname "$LOCK_FILE")"
  touch "$LOCK_FILE"
}

function release_lock() {
  rm -f "$LOCK_FILE"
}

trap release_lock INT TERM EXIT

#
# Task: Homebrew
#

function task_homebrew() {
  task_start "homebrew" "Setting up Homebrew"

  if ! is_macos; then
    task_skip "Not on macOS"
    return 0
  fi

  if check_homebrew; then
    if [[ "$ACTION" == "upgrade" ]]; then
      info "Updating Homebrew..."
      if [[ "$DRY_RUN" != "true" ]]; then
        if ! brew update; then
          fail "Failed to update Homebrew"
        fi
      fi
    else
      info "Homebrew already installed at $(command -v brew)"
    fi
  else
    info "Installing Homebrew..."
    if [[ "$DRY_RUN" != "true" ]]; then
      if ! /bin/bash -c "$(curl -fsSL https://raw.githubusercontent.com/Homebrew/install/HEAD/install.sh)"; then
        fail "Failed to install Homebrew"
      fi

      # Add to PATH for this session
      if [[ -f "/opt/homebrew/bin/brew" ]]; then
        eval "$(/opt/homebrew/bin/brew shellenv)"
      fi
    fi
  fi

  task_complete "homebrew" "Homebrew ready"
}

#
# Task: Packages
#

# Coder workspaces run Ubuntu without Homebrew, and the image already has
# the dev tools; the only things missing there are fish and starship.
# Ubuntu ships fish 3, so it comes from the fish PPA to match the fish 4
# from Homebrew. Ubuntu has no starship package, so its latest release
# binary comes straight from GitHub into ~/.local/bin (starship.rs, where
# the official installer lives, is not reachable from Coder boxes).
FISH_PPA="ppa:fish-shell/release-4"

function install_coder_starship() {
  if command -v starship &> /dev/null && [[ "$ACTION" != "upgrade" ]]; then
    info "starship is already installed"
    return 0
  fi

  local url
  url="https://github.com/starship/starship/releases/latest/download/starship-$(uname -m)-unknown-linux-musl.tar.gz"
  info "Installing starship into $HOME/.local/bin..."
  if [[ "$DRY_RUN" != "true" ]]; then
    mkdir -p "$HOME/.local/bin"
    if ! curl -fsSL "$url" | tar -xz -C "$HOME/.local/bin" starship; then
      fail "Failed to install starship from $url"
    fi
  fi
}

function install_coder_packages() {
  install_coder_starship

  if grep -rqs "fish-shell/release-4" /etc/apt/sources.list /etc/apt/sources.list.d/; then
    info "fish PPA is already added"
  else
    info "Adding $FISH_PPA..."
    if [[ "$DRY_RUN" != "true" ]]; then
      if ! sudo add-apt-repository -y "$FISH_PPA"; then
        fail "Failed to add $FISH_PPA"
      fi
    fi
  fi

  local fish_major=""
  if command -v fish &> /dev/null; then
    fish_major=$(fish --version | sed -E 's/[^0-9]*([0-9]+).*/\1/')
  fi
  if [[ -n "$fish_major" && "$fish_major" -ge 4 && "$ACTION" != "upgrade" ]]; then
    info "fish $fish_major is already installed"
    return 0
  fi

  info "Installing fish from $FISH_PPA..."
  if [[ "$DRY_RUN" != "true" ]]; then
    if ! { sudo apt-get update -qq && sudo apt-get install -y fish; }; then
      fail "Failed to install fish"
    fi
  fi
}

function task_packages() {
  local action_label="Installing"
  [[ "$ACTION" == "upgrade" ]] && action_label="Upgrading"
  task_start "packages" "$action_label packages"

  if is_coder; then
    install_coder_packages
    task_complete "packages" "Packages ready"
    return 0
  fi

  if ! is_macos; then
    task_skip "Not on macOS (Homebrew only)"
    return 0
  fi

  if ! check_homebrew; then
    if [[ "${DRY_RUN:-false}" == "true" ]]; then
      warn "Homebrew not installed (skipping check in dry-run mode)"
    else
      fail "Homebrew not installed. Run: $0 install homebrew"
    fi
  fi

  local brewfiles=()

  # Common Brewfile
  if [[ -f "$SCRIPT_DIR/brew/Brewfile" ]]; then
    brewfiles+=("$SCRIPT_DIR/brew/Brewfile")
  fi

  # User-specific Brewfile
  if [[ -f "$SCRIPT_DIR/brew/$USER.Brewfile" ]]; then
    brewfiles+=("$SCRIPT_DIR/brew/$USER.Brewfile")
  fi

  # Hostname-specific Brewfile
  local hostname
  hostname=$(hostname -s)
  if [[ -f "$SCRIPT_DIR/brew/$hostname.Brewfile" ]]; then
    brewfiles+=("$SCRIPT_DIR/brew/$hostname.Brewfile")
  fi

  if [[ ${#brewfiles[@]} -eq 0 ]]; then
    warn "No Brewfiles found in $SCRIPT_DIR/brew/"
    return 0
  fi

  # Upgrade all installed packages when running upgrade action
  if [[ "$ACTION" == "upgrade" ]]; then
    info "Upgrading all packages..."
    if [[ "$DRY_RUN" != "true" ]]; then
      brew upgrade
    fi
  fi

  for brewfile in "${brewfiles[@]}"; do
    info "Processing $(basename "$brewfile")..."
    if [[ "$DRY_RUN" != "true" ]]; then
      local effective_brewfile="$brewfile"
      local tmp_brewfile=""

      # FORMULA_ONLY restricts installation to taps and formulae (skipping
      # casks, mas, etc). The `--formula` switch was removed from
      # `brew bundle install`, so filter the Brewfile to formula entries
      # instead.
      if [[ "${FORMULA_ONLY:-false}" == "true" ]]; then
        tmp_brewfile=$(mktemp)
        grep -E '^[[:space:]]*(tap|brew)[[:space:]]' "$brewfile" > "$tmp_brewfile" || true
        effective_brewfile="$tmp_brewfile"
      fi

      # Homebrew refuses to load formulae/casks from non-official taps unless
      # they are explicitly trusted (when HOMEBREW_REQUIRE_TAP_TRUST is set, as
      # it is on CI runners). Trust every tap this Brewfile declares before
      # bundling. Safe to run before the taps exist, and a no-op on Homebrew
      # versions that predate `brew trust`.
      if brew trust --help &> /dev/null; then
        local tap_name=""
        while IFS= read -r tap_name; do
          [[ -n "$tap_name" ]] && brew trust --tap "$tap_name" > /dev/null
        done < <(sed -nE 's/^[[:space:]]*tap[[:space:]]+"([^"]+)".*/\1/p' "$brewfile")
      fi

      local bundle_args=("--file=$effective_brewfile")
      [[ -n "${FORCE:-}" ]] && bundle_args+=("--no-upgrade")

      if ! brew bundle "${bundle_args[@]}"; then
        [[ -n "$tmp_brewfile" ]] && rm -f "$tmp_brewfile"
        fail "Failed to install packages from $(basename "$brewfile")"
      fi
      [[ -n "$tmp_brewfile" ]] && rm -f "$tmp_brewfile"
    fi
  done

  # claude-code
  if command -v claude &> /dev/null; then
    info "Claude is already installed"
  else
    info "Installing Claude"
    if [[ "$DRY_RUN" != "true" ]]; then
      curl -fsSL https://claude.ai/install.sh | bash
    fi
  fi

  # npm global packages
  if command -v npm &> /dev/null; then
    info "Installing global npm packages..."
    if [[ "$DRY_RUN" != "true" ]]; then
      npm i -g @agentclientprotocol/claude-agent-acp
      npm i -g @openai/codex
      npm i -g agent-browser
      agent-browser install
    fi
  else
    info "npm not available (install node via brew if needed)"
  fi

  # go packages
  if command -v go &> /dev/null; then
    info "Installing Go packages..."
    if [[ "$DRY_RUN" != "true" ]]; then
      GOBIN="$HOME/.local/bin" go install github.com/d12frosted/gitpulse@latest
    fi
  else
    info "go not available (install go via brew if needed)"
  fi

  # bun
  #
  # eru runs under bash, where ~/.bun/bin is not on PATH (fish/config.fish adds
  # it), so probe the binary directly instead of relying on `command -v`.
  #
  # The official installer appends its own "# bun" PATH block to
  # ~/.config/fish/config.fish -- which is this repository -- unless it can
  # already find bun on PATH once the binary is in place. fish/config.fish
  # exports BUN_INSTALL and adds it to PATH already, so pre-seed PATH here to
  # take the installer's early-exit path and leave the repo clean.
  #
  # Fetched from bun.com, bun's current primary domain; bun.sh serves the same
  # script but is unreachable from some networks.
  local bun_install="${BUN_INSTALL:-$HOME/.bun}"
  if [[ -x "$bun_install/bin/bun" ]] || command -v bun &> /dev/null; then
    info "bun is already installed"
  else
    info "Installing bun..."
    if [[ "$DRY_RUN" != "true" ]]; then
      local bun_installer=""
      if bun_installer=$(curl -fsSL https://bun.com/install); then
        BUN_INSTALL="$bun_install" PATH="$bun_install/bin:$PATH" \
          bash -c "$bun_installer" || warn "Failed to install bun"
      else
        warn "Failed to download the bun installer"
      fi
    fi
  fi

  local complete_label="installed"
  [[ "$ACTION" == "upgrade" ]] && complete_label="upgraded"
  task_complete "packages" "Packages $complete_label"
}

#
# Task: macOS Defaults
#

function task_macos() {
  task_start "macos" "Configuring macOS defaults"

  if ! is_macos; then
    task_skip "Not on macOS"
    return 0
  fi

  local defaults_script="$XDG_CONFIG_HOME/macos/defaults.sh"

  if [[ ! -f "$defaults_script" ]]; then
    warn "No defaults script found at $defaults_script"
    return 0
  fi

  info "Running macOS defaults configuration..."
  if [[ "$DRY_RUN" != "true" ]]; then
    if ! bash "$defaults_script"; then
      fail "Failed to apply macOS defaults"
    fi
  fi

  task_complete "macos" "macOS defaults configured"
}

#
# Task: Shell Setup
#

# On a Coder box the login shell stays bash: Coder, IDEs and the Claude app
# run their commands through it, and those commands are written for bash.
# Interactive bash hands over to fish instead, unless bash was started to
# run a command (-c), its parent is fish (typing `bash` in fish should give
# bash), or fish is missing.
BASHRC_FISH_BLOCK=$(cat << 'EOF'
# eru:fish start
if [[ $- == *i* && -z "${BASH_EXECUTION_STRING:-}" ]] && command -v fish &> /dev/null &&
  [[ "$(ps -o comm= -p "$PPID" 2> /dev/null)" != "fish" ]]; then
  if shopt -q login_shell; then exec fish --login; else exec fish; fi
fi
# eru:fish end
EOF
)

# Tools keep appending to ~/.bashrc, and anything after `exec fish` never
# runs, so the block is moved back to the end whenever it isn't last.
function install_bashrc_fish() {
  local bashrc="$HOME/.bashrc"
  local current=""
  [[ -f "$bashrc" ]] && current=$(< "$bashrc")

  if [[ "$current" == *"$BASHRC_FISH_BLOCK" ]]; then
    info "fish already starts from interactive bash"
    return 0
  fi
  if [[ "$DRY_RUN" == "true" ]]; then
    info "Would start fish from interactive bash ($bashrc)"
    return 0
  fi

  local rest
  rest=$(sed '/^# eru:fish start$/,/^# eru:fish end$/d' <<< "$current")
  [[ -f "$bashrc" ]] && cp "$bashrc" "${bashrc}.backup.$(date +%Y%m%d_%H%M%S)"
  printf '%s\n\n%s\n' "$rest" "$BASHRC_FISH_BLOCK" > "$bashrc"
  success "fish now starts from interactive bash ($bashrc)"
}

function task_shell() {
  task_start "shell" "Setting up fish shell"

  check_command fish "fish not installed. Run: $0 install packages"

  if is_coder; then
    install_bashrc_fish
  else
    set_default_shell_fish
  fi

  # sync and apply tinty
  if command -v tinty &> /dev/null; then
    tinty sync
    tinty apply base16-chinoiserie
  else
    info "tinty is not installed; skipping the colour theme"
  fi

  task_complete "shell" "Shell configured"
}

function set_default_shell_fish() {
  local fish_path
  fish_path=$(command -v fish)

  # Check if fish is the default shell
  if [[ "$SHELL" != "$fish_path" ]]; then
    info "Setting fish as default shell..."

    # Ensure fish is in /etc/shells
    if ! grep -q "$fish_path" /etc/shells; then
      if [[ "$DRY_RUN" != "true" ]]; then
        if ! echo "$fish_path" | sudo tee -a /etc/shells > /dev/null; then
          fail "Failed to add fish to /etc/shells"
        fi
      fi
    fi

    # Change default shell
    if [[ "$DRY_RUN" != "true" ]]; then
      if ! sudo chsh -s "$fish_path" "$USER"; then
        fail "Failed to change default shell to fish"
      fi
      success "Default shell changed to fish (restart terminal to take effect)"
    fi
  else
    info "Fish is already the default shell"
  fi
}

#
# Task: Window Manager (yabai + skhd)
#

# Build yabai from $YABAI_REPO and install it to $YABAI_BIN. Clones on first
# run and pulls on upgrade. The build is reproducible, so an unchanged checkout
# produces the same binary and the install is skipped: a new binary resets the
# Accessibility grant and the sudoers hash.
function install_yabai() {
  info "Building yabai from $YABAI_REPO..."
  if [[ "$DRY_RUN" == "true" ]]; then
    return 0
  fi

  if [[ ! -d "$YABAI_SRC/.git" ]]; then
    mkdir -p "$(dirname "$YABAI_SRC")"
    git clone "$YABAI_REPO" "$YABAI_SRC" || fail "Failed to clone $YABAI_REPO"
  elif [[ "$ACTION" == "upgrade" ]]; then
    git -C "$YABAI_SRC" pull --ff-only || fail "Failed to update $YABAI_SRC"
  fi

  # Same steps as the Homebrew formula's HEAD build.
  make -C "$YABAI_SRC" -j1 install > /dev/null || fail "Failed to build yabai"
  codesign -fs - "$YABAI_SRC/bin/yabai" || fail "Failed to sign yabai"

  if cmp -s "$YABAI_SRC/bin/yabai" "$YABAI_BIN"; then
    info "yabai is up to date ($("$YABAI_BIN" --version))"
    return 0
  fi

  info "Installing yabai to $YABAI_BIN..."
  sudo install -m 755 -o root -g wheel "$YABAI_SRC/bin/yabai" "$YABAI_BIN" ||
    fail "Failed to install yabai"
  # Drop the old scripting addition; yabairc loads the new one on start.
  sudo "$YABAI_BIN" --uninstall-sa || true
  warn "New yabai binary: grant Accessibility to $YABAI_BIN in System Settings"
}

function task_wm() {
  task_start "wm" "Configuring window manager"

  if ! is_macos; then
    task_skip "Not on macOS"
    return 0
  fi

  check_command skhd "skhd not installed. Run: $0 install packages"

  install_yabai

  # Configure yabai sudoers
  info "Configuring yabai sudoers..."
  if [[ "$DRY_RUN" != "true" ]]; then
    local yabai_hash sudoers_tmp
    yabai_hash=$(shasum -a 256 "$YABAI_BIN" | cut -d " " -f 1)
    sudoers_tmp=$(mktemp)
    echo "$(whoami) ALL=(root) NOPASSWD: sha256:$yabai_hash $YABAI_BIN --load-sa" > "$sudoers_tmp"
    if ! sudo visudo -cqf "$sudoers_tmp" ||
      ! sudo install -m 440 -o root -g wheel "$sudoers_tmp" /private/etc/sudoers.d/yabai; then
      rm -f "$sudoers_tmp"
      fail "Failed to configure yabai sudoers"
    fi
    rm -f "$sudoers_tmp"

    info "Restarting yabai..."
    "$YABAI_BIN" --stop-service || true
    if ! "$YABAI_BIN" --start-service; then
      fail "Failed to start yabai service"
    fi
  fi

  # Configure skhd
  info "Configuring skhd..."
  local plist_path="$HOME/Library/LaunchAgents/com.koekeishiya.skhd.plist"

  if [[ -f "$plist_path" ]] && grep -q '<key>SHELL</key>' "$plist_path"; then
    info "skhd already configured"
    if [[ "$DRY_RUN" != "true" ]]; then
      if ! skhd --restart-service; then
        fail "Failed to restart skhd service"
      fi
    fi
  else
    info "Patching skhd plist..."
    if [[ "$DRY_RUN" != "true" ]]; then
      skhd --stop-service || true
      skhd --uninstall-service || true
      if ! skhd --install-service; then
        fail "Failed to install skhd service"
      fi
      if ! /usr/libexec/PlistBuddy -c 'add :EnvironmentVariables:SHELL string /bin/sh' "$plist_path"; then
        fail "Failed to patch skhd plist"
      fi
      if ! skhd --start-service; then
        fail "Failed to start skhd service"
      fi
    fi
  fi

  info "Patching skhd PATH"
  if [[ "$DRY_RUN" != "true" ]]; then
    skhd --stop-service || true
    if ! /usr/libexec/PlistBuddy -c "add :EnvironmentVariables:PATH string $PATH" "$plist_path" 2>/dev/null; then
      if ! /usr/libexec/PlistBuddy -c "Set :EnvironmentVariables:PATH $PATH" "$plist_path"; then
        fail "Failed to patch skhd plist"
      fi
    fi
    if ! skhd --start-service; then
        fail "Failed to start skhd service"
      fi
  fi

  task_complete "wm" "Window manager configured"
}

#
# Task: Development Tools
#

function task_devtools() {
  task_start "devtools" "Setting up development tools"

  # SSH key generation
  if [[ ! -f "$HOME/.ssh/id_ed25519" ]]; then
    info "Generating SSH key..."
    if [[ "$DRY_RUN" != "true" ]]; then
      mkdir -p "$HOME/.ssh"
      if ! ssh-keygen -t ed25519 -C "${USER}@$(hostname)" -f "$HOME/.ssh/id_ed25519" -N ""; then
        fail "Failed to generate SSH key"
      fi
      success "SSH key generated at $HOME/.ssh/id_ed25519"
      warn "Add your SSH public key to GitHub/GitLab:"
      cat "$HOME/.ssh/id_ed25519.pub"
    fi
  else
    info "SSH key already exists"
  fi

  # GPG permissions fix
  if [[ -d "$HOME/.gnupg" ]]; then
    info "Fixing GPG permissions..."
    if [[ "$DRY_RUN" != "true" ]]; then
      if ! chown -R "$(whoami)" "$HOME/.gnupg/"; then
        warn "Failed to change ownership of GPG directory"
      fi
      if ! find "$HOME/.gnupg" -type f -exec chmod 600 {} \;; then
        warn "Failed to fix GPG file permissions"
      fi
      if ! find "$HOME/.gnupg" -type d -exec chmod 700 {} \;; then
        warn "Failed to fix GPG directory permissions"
      fi
    fi
  fi

  task_complete "devtools" "Development tools configured"
}

#
# Task: Private configuration
#

function task_private() {
  task_start "private" "Syncing private configuration"

  # Clone the private repo if it is not there yet. Missing access is fine:
  # the machine simply runs without private bits.
  if [[ ! -d "$PRIVATE_CONFIG_HOME/.git" ]]; then
    info "Cloning $PRIVATE_CONFIG_REPO to $PRIVATE_CONFIG_HOME..."
    if [[ "$DRY_RUN" != "true" ]]; then
      if ! git clone "$PRIVATE_CONFIG_REPO" "$PRIVATE_CONFIG_HOME"; then
        task_skip "private config is not available (no access to $PRIVATE_CONFIG_REPO)"
        return 0
      fi
    fi
  fi

  # The actual sync (pull, adopt Claude memory, commit, push, link) lives
  # in bin/private-sync so the launchd service (io.d12frosted.private-sync),
  # eru and manual runs all share one implementation.
  if [[ "$DRY_RUN" == "true" ]]; then
    info "Would run bin/private-sync"
  elif ! "$SCRIPT_DIR/bin/private-sync"; then
    warn "Private sync failed; check output above"
  fi

  task_complete "private" "Private configuration synced"
}

#
# Task: Symlinks
#

# Local Claude project slug for a home-relative memory dir name in the
# private repo (@home--config -> -Users-borysb--config). Keep in sync with
# bin/private-sync.
function claude_memory_slug() {
  local home_slug
  home_slug=$(claude_project_slug "$HOME")
  case "$1" in
    @home) echo "$home_slug" ;;
    @home-*) echo "$home_slug${1#@home}" ;;
    *) echo "$1" ;;
  esac
}

function task_symlinks() {
  task_start "symlinks" "Creating symlinks"

  # GnuPG configuration symlinks
  # GnuPG doesn't support XDG_CONFIG_HOME, so we symlink from ~/.config/gnupg to ~/.gnupg
  if [[ -d "$XDG_CONFIG_HOME/gnupg" ]]; then
    info "Setting up GnuPG symlinks..."

    # Symlink all files from ~/.config/gnupg to ~/.gnupg
    # Skip .example files and README.md - only symlink actual configs
    for config_file in "$XDG_CONFIG_HOME/gnupg"/*; do
      if [[ -f "$config_file" ]]; then
        local filename
        filename=$(basename "$config_file")

        # Skip example files and READMEs
        if [[ "$filename" == *.example ]] || [[ "$filename" == "README.md" ]]; then
          continue
        fi

        create_symlink "$config_file" "$HOME/.gnupg/$filename"
      fi
    done

    # Fix GnuPG permissions after creating symlinks
    if [[ -d "$HOME/.gnupg" ]] && [[ "$DRY_RUN" != "true" ]]; then
      info "Fixing GnuPG permissions..."
      if ! chown -R "$(whoami)" "$HOME/.gnupg/" 2>/dev/null; then
        warn "Failed to change ownership of GPG directory (may be normal)"
      fi
      if ! find "$HOME/.gnupg" -type f -exec chmod 600 {} \; 2>/dev/null; then
        warn "Failed to fix GPG file permissions"
      fi
      if ! find "$HOME/.gnupg" -type d -exec chmod 700 {} \; 2>/dev/null; then
        warn "Failed to fix GPG directory permissions"
      fi
    fi
  else
    info "No GnuPG config found at $XDG_CONFIG_HOME/gnupg"
  fi

  # SSH configuration symlinks
  # SSH can use ~/.ssh but we keep configs in ~/.config/ssh for consistency
  if [[ -d "$XDG_CONFIG_HOME/ssh" ]]; then
    info "Setting up SSH symlinks..."

    # Symlink SSH config files (skip .example files and READMEs)
    for ssh_file in "$XDG_CONFIG_HOME/ssh"/*; do
      if [[ -f "$ssh_file" ]]; then
        local filename
        filename=$(basename "$ssh_file")

        # Skip example files and READMEs
        if [[ "$filename" == *.example ]] || [[ "$filename" == "README.md" ]]; then
          continue
        fi

        create_symlink "$ssh_file" "$HOME/.ssh/$filename"
      fi
    done

    # Fix SSH file permissions (SSH requires strict permissions)
    if [[ "$DRY_RUN" != "true" ]]; then
      info "Fixing SSH permissions..."
      # Config file must be 600 (rw-------)
      if [[ -f "$XDG_CONFIG_HOME/ssh/config" ]]; then
        chmod 600 "$XDG_CONFIG_HOME/ssh/config" 2>/dev/null || true
      fi
      # Private keys must be 600
      find "$XDG_CONFIG_HOME/ssh" -type f -name "id_*" ! -name "*.pub" -exec chmod 600 {} \; 2>/dev/null || true
      # Public keys can be 644 (rw-r--r--)
      find "$XDG_CONFIG_HOME/ssh" -type f -name "*.pub" -exec chmod 644 {} \; 2>/dev/null || true
    fi
  else
    info "No SSH config found at $XDG_CONFIG_HOME/ssh"
  fi

  # symlink eru.sh to eru
  create_symlink "$ERU_HOME/eru.sh" "$HOME/.local/bin/eru"

  # Where the repo is not ~/.config itself (Coder), fish and starship find
  # their config through links
  if [[ "$ERU_HOME" != "$XDG_CONFIG_HOME" ]]; then
    create_symlink "$ERU_HOME/fish" "$XDG_CONFIG_HOME/fish"
    create_symlink "$ERU_HOME/starship.toml" "$XDG_CONFIG_HOME/starship.toml"
  fi

  # Claude Code settings live in the private repo, because they name private
  # projects. On a Coder box the file also carries other tools' hooks, so only
  # the keys we own are merged in (see merge_claude_settings).
  if is_coder; then
    merge_claude_settings
  elif [[ -f "$PRIVATE_CONFIG_HOME/claude/settings.json" ]]; then
    create_symlink "$PRIVATE_CONFIG_HOME/claude/settings.json" "$HOME/.claude/settings.json"
  fi

  # Private Claude Code configuration (see task_private)
  if [[ -f "$PRIVATE_CONFIG_HOME/claude/CLAUDE.md" ]]; then
    create_symlink "$PRIVATE_CONFIG_HOME/claude/CLAUDE.md" "$HOME/.claude/CLAUDE.md"
  fi
  if [[ -d "$PRIVATE_CONFIG_HOME/claude/rules" ]]; then
    create_symlink "$PRIVATE_CONFIG_HOME/claude/rules" "$HOME/.claude/rules"
  fi
  if [[ -d "$PRIVATE_CONFIG_HOME/claude/skills" ]]; then
    for skill_dir in "$PRIVATE_CONFIG_HOME/claude/skills"/*/; do
      [[ -d "$skill_dir" ]] || continue
      create_symlink "${skill_dir%/}" "$HOME/.claude/skills/$(basename "${skill_dir%/}")"
    done
  fi

  # Memory is stored under home-relative names (@home--config) and linked
  # under this machine's slug; anything else (compat aliases for machines on
  # an older private-sync, absolute paths outside a home) belongs to a
  # specific machine and stays in the repo only.
  local home_slug
  home_slug=$(claude_project_slug "$HOME")
  if [[ -d "$PRIVATE_CONFIG_HOME/claude/memory" ]]; then
    for memory_dir in "$PRIVATE_CONFIG_HOME/claude/memory"/*/; do
      [[ -d "$memory_dir" ]] && [[ ! -L "${memory_dir%/}" ]] || continue
      local slug
      [[ "$(basename "${memory_dir%/}")" == @home* ]] || continue
      slug=$(claude_memory_slug "$(basename "${memory_dir%/}")")
      create_symlink "${memory_dir%/}" "$HOME/.claude/projects/$slug/memory"
    done
  fi

  # Shared memory: several project slugs see one dir (see the aliases file)
  local aliases="$PRIVATE_CONFIG_HOME/claude/memory-shared/aliases"
  if [[ -f "$aliases" ]]; then
    local alias_slug alias_name
    while read -r alias_slug alias_name; do
      [[ -z "$alias_slug" || "$alias_slug" == \#* ]] && continue
      alias_slug=$(claude_memory_slug "$alias_slug")
      [[ "$alias_slug" == "$home_slug"* ]] || continue
      create_symlink "$PRIVATE_CONFIG_HOME/claude/memory-shared/$alias_name" \
        "$HOME/.claude/projects/$alias_slug/memory"
    done < "$aliases"
  fi

  task_complete "symlinks" "Symlinks created"
}

#
# Task: Services (launchd)
#

function render_plist() {
  sed "s|__HOME__|$HOME|g" "$1"
}

# Value of the <string> following <key>$2</key> in rendered plist text $1.
function plist_string() {
  printf '%s\n' "$1" | grep -A1 "<key>$2</key>" | grep '<string>' |
    sed 's|.*<string>\(.*\)</string>.*|\1|' | head -1
}

function task_services() {
  task_start "services" "Setting up background services"

  # Linux has no launchd; the only service we need there is private-sync
  if is_linux; then
    if [[ -d "$PRIVATE_CONFIG_HOME/.git" ]]; then
      install_private_sync_cron
    else
      info "No private config at $PRIVATE_CONFIG_HOME; nothing to schedule"
    fi
    task_complete "services" "Cron services configured"
    return 0
  fi

  if ! is_macos; then
    task_skip "Not on macOS"
    return 0
  fi

  local launchd_dir="$ERU_HOME/launchd"
  local agents_dir="$HOME/Library/LaunchAgents"

  if [[ ! -d "$launchd_dir" ]]; then
    info "No launchd config directory at $launchd_dir"
    return 0
  fi

  mkdir -p "$agents_dir"

  for plist in "$launchd_dir"/*.plist; do
    [[ -f "$plist" ]] || continue

    local plist_name
    plist_name=$(basename "$plist")
    local label="${plist_name%.plist}"
    local target="$agents_dir/$plist_name"

    info "Processing $plist_name..."

    # launchd does not expand variables, so plists use a __HOME__
    # placeholder that is rendered for the current user at install time.
    local rendered
    rendered=$(render_plist "$plist")

    # Services whose WorkingDirectory is missing (e.g. no ~/vulpea on this
    # machine) would only crash-loop; skip them and unload any old copy.
    local work_dir
    work_dir=$(plist_string "$rendered" WorkingDirectory)
    if [[ -n "$work_dir" ]] && [[ ! -d "$work_dir" ]]; then
      info "Skipping $label (no $work_dir)"
      if [[ "$DRY_RUN" != "true" ]] && [[ -e "$target" || -L "$target" ]]; then
        launchctl unload "$target" 2>/dev/null || true
        rm -f "$target"
      fi
      continue
    fi

    # Create log directory if StandardOutPath/StandardErrorPath reference it
    local log_dir
    log_dir=$(dirname "$(plist_string "$rendered" StandardOutPath)")
    if [[ -n "$log_dir" ]] && [[ ! -d "$log_dir" ]]; then
      info "Creating log directory: $log_dir"
      if [[ "$DRY_RUN" != "true" ]]; then
        mkdir -p "$log_dir"
      fi
    fi

    # Unload existing service before modifying symlink
    if [[ "$DRY_RUN" != "true" ]]; then
      launchctl unload "$target" 2>/dev/null || true
    fi

    # Write the rendered copy (a symlink would carry the placeholder)
    if [[ "$DRY_RUN" != "true" ]]; then
      rm -f "$target"
      printf '%s\n' "$rendered" >"$target"
    fi

    # Load service
    if [[ "$DRY_RUN" != "true" ]]; then
      if launchctl load "$target"; then
        success "Loaded $label"
      else
        warn "Failed to load $label"
      fi
    fi
  done

  task_complete "services" "Launchd services configured"
}

#
# Task: Coder
#

# Register $1 as an alias of shared memory dir $2 (see private-sync) and
# link it. The aliases file is committed by the next private-sync.
function register_memory_alias() {
  local slug=$1
  local name=$2
  local aliases="$PRIVATE_CONFIG_HOME/claude/memory-shared/aliases"

  [[ -d "$PRIVATE_CONFIG_HOME/claude/memory-shared/$name" ]] || return 0
  if ! grep -q "^$slug " "$aliases" 2>/dev/null; then
    info "Registering memory alias: $slug -> $name"
    if [[ "$DRY_RUN" != "true" ]]; then
      echo "$slug $name" >> "$aliases"
    fi
  fi
  create_symlink "$PRIVATE_CONFIG_HOME/claude/memory-shared/$name" \
    "$HOME/.claude/projects/$slug/memory"
}

# Warn (never fail) when something a Coder session needs is missing
function coder_check() {
  local what=$1
  shift
  if "$@" &> /dev/null; then
    success "$what"
  else
    warn "$what: not ready"
  fi
}

function task_coder() {
  task_start "coder" "Setting up the Coder workspace"

  if ! is_coder; then
    task_skip "Not a Coder workspace"
    return 0
  fi

  # The box's own git identity is the work one; commits to these repos
  # should carry the identity from git/config. Coder also exports
  # GIT_AUTHOR_*/GIT_COMMITTER_* into interactive sessions, which win over
  # repo config, so this covers cron (private-sync); commits made by hand
  # in a session need those variables overridden.
  # Git aliases are shared with macOS, where git/config includes them. The
  # rest of git/config (identity, signing) doesn't belong in this box's
  # global config, so only the aliases file is included there.
  local git_aliases="$ERU_HOME/git/aliases"
  if git config --global --get-all include.path 2> /dev/null | grep -qxF "$git_aliases"; then
    info "Git aliases are already included in ~/.gitconfig"
  elif [[ "$DRY_RUN" == "true" ]]; then
    info "Would include $git_aliases in ~/.gitconfig"
  else
    git config --global --add include.path "$git_aliases"
    success "Included $git_aliases in ~/.gitconfig"
  fi

  local git_name git_email repo
  git_name=$(git config -f "$ERU_HOME/git/config" user.name || true)
  git_email=$(git config -f "$ERU_HOME/git/config" user.email || true)
  for repo in "$ERU_HOME" "$PRIVATE_CONFIG_HOME"; do
    [[ -d "$repo/.git" && -n "$git_email" ]] || continue
    if [[ "$DRY_RUN" != "true" ]]; then
      git -C "$repo" config user.name "$git_name"
      git -C "$repo" config user.email "$git_email"
    fi
  done

  # Cron can't use the git SSH helper Coder injects into sessions (its path
  # changes on every agent start), so private-sync pushes over HTTPS with
  # the token gh keeps on disk
  local gh_bin
  gh_bin=$(command -v gh || true)
  if [[ -d "$PRIVATE_CONFIG_HOME/.git" && -n "$gh_bin" ]]; then
    local https_url
    https_url=$(sed -E 's#^git@github.com:#https://github.com/#' <<< "$PRIVATE_CONFIG_REPO")
    info "Pointing $PRIVATE_CONFIG_HOME at $https_url with gh credentials..."
    if [[ "$DRY_RUN" != "true" ]]; then
      git -C "$PRIVATE_CONFIG_HOME" remote set-url origin "$https_url"
      git -C "$PRIVATE_CONFIG_HOME" config --unset-all credential.https://github.com.helper || true
      git -C "$PRIVATE_CONFIG_HOME" config --add credential.https://github.com.helper ""
      git -C "$PRIVATE_CONFIG_HOME" config --add credential.https://github.com.helper "!$gh_bin auth git-credential"
    fi
  fi

  # ~/work: where Claude.app sessions run (see environment-private coder/work)
  local work_dir="$HOME/work"
  local private_work="$PRIVATE_CONFIG_HOME/coder/work"
  if [[ -d "$private_work" ]]; then
    create_symlink "$private_work/CLAUDE.md" "$work_dir/CLAUDE.md"
    local brief
    for brief in "$private_work/leads"/*.md; do
      [[ -f "$brief" ]] || continue
      create_symlink "$brief" "$work_dir/leads/$(basename "$brief")"
    done
  fi

  # Project checkouts and work-specific checks live in the private repo; the
  # script is sourced so it can use the helpers above (create_symlink,
  # register_memory_alias, coder_check, info/warn, DRY_RUN)
  local private_setup="$PRIVATE_CONFIG_HOME/coder/setup.sh"
  if [[ -f "$private_setup" ]]; then
    info "Running $private_setup..."
    # shellcheck source=/dev/null
    source "$private_setup"
  fi

  # Things Claude sessions on this box rely on
  coder_check "gh is logged in" gh auth status
  coder_check "claude is logged in" claude auth status
  coder_check "uv is installed" command -v uv
  coder_check "bun is installed" command -v bun

  task_complete "coder" "Coder workspace ready"
}

#
# Task: Emacs
#

function task_emacs() {
  task_start "emacs" "Setting up Emacs"

  if is_coder; then
    task_skip "Not wanted on Coder"
    return 0
  fi

  check_command emacs "Emacs not installed. Run: $0 install packages"

  local emacs_dir="$XDG_CONFIG_HOME/emacs"

  if [[ -f "$emacs_dir/setup.sh" ]]; then
    info "Running Emacs setup script..."
    if [[ "$DRY_RUN" != "true" ]]; then
      cd "$emacs_dir"
      # Pass subtasks if any were specified, otherwise run default (install)
      if [[ ${#EMACS_SUBTASKS[@]} -gt 0 ]]; then
        if ! bash setup.sh "${EMACS_SUBTASKS[@]}"; then
          fail "Failed to run Emacs setup script"
        fi
      else
        if ! bash setup.sh; then
          fail "Failed to run Emacs setup script"
        fi
      fi
    fi
  else
    warn "No Emacs setup script found at $emacs_dir/setup.sh"
  fi

  task_complete "emacs" "Emacs configured"
}

################################################################################
#
# Doctor Functions
#
################################################################################

DOCTOR_ISSUES=0

function doctor_issue() {
  local message=$1
  warn "  ✗ $message"
  DOCTOR_ISSUES=$((DOCTOR_ISSUES + 1))
}

function doctor_ok() {
  local message=$1
  success "  ✓ $message"
}

#
# Doctor: Brew
#
function doctor_brew() {
  info "Checking Homebrew packages..."

  if ! check_homebrew; then
    doctor_issue "Homebrew is not installed"
    return 1
  fi

  # Collect all packages from Brewfiles
  local brewfiles=()
  [[ -f "$SCRIPT_DIR/brew/Brewfile" ]] && brewfiles+=("$SCRIPT_DIR/brew/Brewfile")
  [[ -f "$SCRIPT_DIR/brew/$USER.Brewfile" ]] && brewfiles+=("$SCRIPT_DIR/brew/$USER.Brewfile")
  local hostname
  hostname=$(hostname -s)
  [[ -f "$SCRIPT_DIR/brew/$hostname.Brewfile" ]] && brewfiles+=("$SCRIPT_DIR/brew/$hostname.Brewfile")

  # Extract package names from Brewfiles (brew and cask)
  local brewfile_packages=()
  for brewfile in "${brewfiles[@]}"; do
    while IFS= read -r line; do
      # Match: brew "package" or brew "package", args: [...]
      if [[ $line =~ ^brew[[:space:]]+\"([^\"]+)\" ]]; then
        local pkg_name="${BASH_REMATCH[1]}"
        # Extract formula name from tap path (e.g., "tap/repo/formula@ver" -> "formula@ver")
        pkg_name="${pkg_name##*/}"
        brewfile_packages+=("$pkg_name")
      fi
      # Match: cask "package"
      if [[ $line =~ ^cask[[:space:]]+\"([^\"]+)\" ]]; then
        brewfile_packages+=("${BASH_REMATCH[1]}")
      fi
    done < "$brewfile"
  done

  # Get installed top-level packages (leaves = not dependencies)
  local installed_leaves
  installed_leaves=$(brew leaves)

  # Get installed casks
  local installed_casks
  installed_casks=$(brew list --cask 2>/dev/null)

  # Find orphan formulae (installed but not in Brewfile)
  local orphan_formulae=()
  while IFS= read -r pkg; do
    [[ -z "$pkg" ]] && continue
    # Extract formula name from tap path for comparison
    local pkg_name="${pkg##*/}"
    local found=false
    for bp in "${brewfile_packages[@]}"; do
      if [[ "$pkg_name" == "$bp" ]]; then
        found=true
        break
      fi
    done
    if [[ "$found" == "false" ]]; then
      orphan_formulae+=("$pkg")
    fi
  done <<< "$installed_leaves"

  # Find orphan casks
  local orphan_casks=()
  while IFS= read -r pkg; do
    [[ -z "$pkg" ]] && continue
    local found=false
    for bp in "${brewfile_packages[@]}"; do
      if [[ "$pkg" == "$bp" ]]; then
        found=true
        break
      fi
    done
    if [[ "$found" == "false" ]]; then
      orphan_casks+=("$pkg")
    fi
  done <<< "$installed_casks"

  # Report
  if [[ ${#orphan_formulae[@]} -eq 0 ]] && [[ ${#orphan_casks[@]} -eq 0 ]]; then
    doctor_ok "All installed packages are in Brewfiles"
  else
    if [[ ${#orphan_formulae[@]} -gt 0 ]]; then
      doctor_issue "Orphan formulae (not in Brewfile):"
      for pkg in "${orphan_formulae[@]}"; do
        log "      brew \"$pkg\""
      done
    fi
    if [[ ${#orphan_casks[@]} -gt 0 ]]; then
      doctor_issue "Orphan casks (not in Brewfile):"
      for pkg in "${orphan_casks[@]}"; do
        log "      cask \"$pkg\""
      done
    fi
  fi
}

#
# Doctor: Shell
#
function doctor_shell() {
  info "Checking shell configuration..."

  local fish_path
  fish_path=$(command -v fish 2>/dev/null)

  if [[ -z "$fish_path" ]]; then
    doctor_issue "Fish shell is not installed"
    return 1
  fi

  # On Coder fish starts from interactive bash (see install_bashrc_fish)
  if is_coder; then
    if [[ "$(cat "$HOME/.bashrc" 2> /dev/null)" == *"$BASHRC_FISH_BLOCK" ]]; then
      doctor_ok "fish starts from interactive bash"
    else
      doctor_issue "fish doesn't start from interactive bash (missing or not last in ~/.bashrc)"
    fi
    if [[ -L "$XDG_CONFIG_HOME/fish" && "$(readlink "$XDG_CONFIG_HOME/fish")" == "$ERU_HOME/fish" ]]; then
      doctor_ok "\$XDG_CONFIG_HOME/fish → $ERU_HOME/fish"
    else
      doctor_issue "\$XDG_CONFIG_HOME/fish is not symlinked to $ERU_HOME/fish"
    fi
    if command -v starship &> /dev/null; then
      doctor_ok "starship is installed"
    else
      doctor_issue "starship is not installed (fish falls back to its default prompt)"
    fi
    if [[ -L "$XDG_CONFIG_HOME/starship.toml" && "$(readlink "$XDG_CONFIG_HOME/starship.toml")" == "$ERU_HOME/starship.toml" ]]; then
      doctor_ok "\$XDG_CONFIG_HOME/starship.toml → $ERU_HOME/starship.toml"
    else
      doctor_issue "\$XDG_CONFIG_HOME/starship.toml is not symlinked to $ERU_HOME/starship.toml"
    fi
    return 0
  fi

  # Check if fish is in /etc/shells
  if grep -q "^$fish_path$" /etc/shells 2>/dev/null; then
    doctor_ok "Fish is in /etc/shells"
  else
    doctor_issue "Fish is not in /etc/shells"
  fi

  # Check if fish is the default shell
  local current_shell
  current_shell=$(dscl . -read ~/ UserShell 2>/dev/null | awk '{print $2}')
  if [[ "$current_shell" == "$fish_path" ]]; then
    doctor_ok "Fish is the default shell"
  else
    doctor_issue "Default shell is $current_shell (expected $fish_path)"
  fi
}

#
# Doctor: Window Manager
#
function doctor_wm() {
  info "Checking window manager..."

  if ! is_macos; then
    info "  Skipping (not on macOS)"
    return 0
  fi

  # Check yabai
  if command -v yabai &>/dev/null; then
    if [[ "$(command -v yabai)" != "$YABAI_BIN" ]]; then
      doctor_issue "yabai resolves to $(command -v yabai), expected $YABAI_BIN (Homebrew yabai shadows the fork build?)"
    fi
    if pgrep -x yabai &>/dev/null; then
      doctor_ok "yabai is running"
    else
      doctor_issue "yabai is installed but not running"
    fi
  else
    doctor_issue "yabai is not installed"
  fi

  # Check skhd
  if command -v skhd &>/dev/null; then
    if pgrep -x skhd &>/dev/null; then
      doctor_ok "skhd is running"
    else
      doctor_issue "skhd is installed but not running"
    fi
  else
    doctor_issue "skhd is not installed"
  fi
}

#
# Doctor: Symlinks
#
function doctor_symlinks() {
  info "Checking symlinks..."

  # Check GnuPG symlinks
  if [[ -d "$XDG_CONFIG_HOME/gnupg" ]]; then
    for config_file in "$XDG_CONFIG_HOME/gnupg"/*; do
      if [[ -f "$config_file" ]]; then
        local filename
        filename=$(basename "$config_file")

        # Skip example files and READMEs
        [[ "$filename" == *.example ]] && continue
        [[ "$filename" == "README.md" ]] && continue

        local target="$HOME/.gnupg/$filename"
        if [[ -L "$target" ]] && [[ "$(readlink "$target")" == "$config_file" ]]; then
          doctor_ok "\$HOME/.gnupg/$filename → $config_file"
        else
          doctor_issue "\$HOME/.gnupg/$filename is not symlinked correctly"
        fi
      fi
    done
  fi

  # Check SSH config symlink
  local ssh_source="$XDG_CONFIG_HOME/ssh/config"
  local ssh_target="$HOME/.ssh/config"
  if [[ -f "$ssh_source" ]]; then
    if [[ -L "$ssh_target" ]] && [[ "$(readlink "$ssh_target")" == "$ssh_source" ]]; then
      doctor_ok "\$HOME/.ssh/config → $ssh_source"
    else
      doctor_issue "\$HOME/.ssh/config is not symlinked correctly"
    fi
  fi

  # Check private Claude config symlinks
  if [[ -f "$PRIVATE_CONFIG_HOME/claude/CLAUDE.md" ]]; then
    local claude_md="$HOME/.claude/CLAUDE.md"
    if [[ -L "$claude_md" ]] && [[ "$(readlink "$claude_md")" == "$PRIVATE_CONFIG_HOME/claude/CLAUDE.md" ]]; then
      doctor_ok "\$HOME/.claude/CLAUDE.md → private config"
    else
      doctor_issue "\$HOME/.claude/CLAUDE.md is not symlinked to private config"
    fi
  fi
  # An app that replaces the settings file drops the link, and the changes
  # then stay on this machine
  if ! is_coder && [[ -f "$PRIVATE_CONFIG_HOME/claude/settings.json" ]]; then
    if [[ "$(readlink "$HOME/.claude/settings.json")" == "$PRIVATE_CONFIG_HOME/claude/settings.json" ]]; then
      doctor_ok "\$HOME/.claude/settings.json → private config"
    else
      doctor_issue "\$HOME/.claude/settings.json is not symlinked to private config"
    fi
  fi
  if [[ -d "$PRIVATE_CONFIG_HOME/claude/rules" ]]; then
    if [[ "$(readlink "$HOME/.claude/rules")" == "$PRIVATE_CONFIG_HOME/claude/rules" ]]; then
      doctor_ok "\$HOME/.claude/rules → private config"
    else
      doctor_issue "\$HOME/.claude/rules is not symlinked to private config"
    fi
  fi
  if [[ -d "$PRIVATE_CONFIG_HOME/claude/memory" ]]; then
    for memory_dir in "$PRIVATE_CONFIG_HOME/claude/memory"/*/; do
      [[ -d "$memory_dir" ]] && [[ ! -L "${memory_dir%/}" ]] || continue
      [[ "$(basename "${memory_dir%/}")" == @home* ]] || continue
      local slug memory_target
      slug=$(claude_memory_slug "$(basename "${memory_dir%/}")")
      # Throwaway memory is never linked by bin/private-sync
      case "$slug" in -tmp-* | -private-tmp-* | -private-var-folders-* | *scratch*) continue ;; esac
      memory_target="$HOME/.claude/projects/$slug/memory"
      if [[ -L "$memory_target" ]] && [[ "$(readlink "$memory_target")" == "${memory_dir%/}" ]]; then
        doctor_ok "claude memory: $slug"
      else
        doctor_issue "claude memory is not linked: $slug"
      fi
    done
  fi
  if [[ -d "$HOME/.claude/projects" ]]; then
    for project_dir in "$HOME/.claude/projects"/*/; do
      local local_memory="${project_dir%/}/memory"
      if [[ -d "$local_memory" ]] && [[ ! -L "$local_memory" ]]; then
        doctor_issue "claude memory not adopted into private config: $(basename "${project_dir%/}") (run: eru install private symlinks)"
      fi
    done
  fi
}

#
# Doctor: Services
#
function doctor_services() {
  info "Checking launchd services..."

  if ! is_macos; then
    info "  Skipping (not on macOS)"
    return 0
  fi

  local launchd_dir="$XDG_CONFIG_HOME/launchd"

  if [[ ! -d "$launchd_dir" ]]; then
    info "  No launchd config directory"
    return 0
  fi

  for plist in "$launchd_dir"/*.plist; do
    [[ -f "$plist" ]] || continue

    local plist_name
    plist_name=$(basename "$plist")
    local label="${plist_name%.plist}"
    local target="$HOME/Library/LaunchAgents/$plist_name"

    local rendered work_dir
    rendered=$(render_plist "$plist")
    work_dir=$(plist_string "$rendered" WorkingDirectory)
    if [[ -n "$work_dir" ]] && [[ ! -d "$work_dir" ]]; then
      info "  Skipping $label (no $work_dir)"
      continue
    fi

    # Check installed copy matches the rendered plist
    if [[ -f "$target" ]] && [[ ! -L "$target" ]] &&
       [[ "$(cat "$target")" == "$rendered" ]]; then
      doctor_ok "$plist_name installed"
    else
      doctor_issue "$plist_name not installed or outdated in LaunchAgents"
    fi

    # Check if loaded
    if launchctl list | grep -q "^[0-9-]*[[:space:]]*[0-9-]*[[:space:]]*$label$"; then
      doctor_ok "$label is loaded"
    else
      doctor_issue "$label is not loaded"
    fi
  done
}

#
# Doctor: Emacs
#
function doctor_emacs() {
  info "Checking Emacs..."

  if is_coder; then
    info "Emacs is not wanted on Coder"
    return 0
  fi

  if ! command -v emacs &>/dev/null; then
    doctor_issue "Emacs is not installed"
    return 1
  fi

  doctor_ok "Emacs is installed"

  local emacs_dir="$XDG_CONFIG_HOME/emacs"
  if [[ ! -d "$emacs_dir" ]]; then
    doctor_issue "Emacs config directory not found: $emacs_dir"
    return 1
  fi

  # Check if eldev is available
  if ! command -v eldev &>/dev/null; then
    doctor_issue "eldev is not installed (needed for linting)"
    return 1
  fi

  doctor_ok "eldev is installed"

  # Run eldev lint
  info "Running eldev lint..."
  pushd "$emacs_dir" > /dev/null || return 1
  if eldev lint 2>&1; then
    doctor_ok "eldev lint passed"
  else
    doctor_issue "eldev lint found issues"
  fi
  popd > /dev/null || return 1
}

#
# Doctor: Main
#
function run_doctor() {
  local checks=("$@")

  # Default to all checks if none specified
  if [[ ${#checks[@]} -eq 0 ]]; then
    checks=(brew shell wm symlinks services emacs)
  fi

  DOCTOR_ISSUES=0

  log "━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━"
  info "Running doctor checks: ${checks[*]}"
  log "━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━"
  log ""

  for check in "${checks[@]}"; do
    case "$check" in
      brew) doctor_brew ;;
      shell) doctor_shell ;;
      wm) doctor_wm ;;
      symlinks) doctor_symlinks ;;
      services) doctor_services ;;
      emacs) doctor_emacs ;;
      *)
        warn "Unknown doctor check: $check"
        ;;
    esac
    log ""
  done

  log "━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━"
  if [[ $DOCTOR_ISSUES -eq 0 ]]; then
    success "All checks passed!"
  else
    warn "Found $DOCTOR_ISSUES issue(s)"
  fi
  log "━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━"

  return $DOCTOR_ISSUES
}

#
# Task Registry
#

# Check if a task name is valid
function is_valid_task() {
  case "$1" in
    homebrew|packages|macos|shell|wm|devtools|private|symlinks|services|coder|emacs)
      return 0
      ;;
    *)
      return 1
      ;;
  esac
}

# Get the function name for a task
function get_task_function() {
  case "$1" in
    homebrew) echo "task_homebrew" ;;
    packages) echo "task_packages" ;;
    macos) echo "task_macos" ;;
    shell) echo "task_shell" ;;
    wm) echo "task_wm" ;;
    devtools) echo "task_devtools" ;;
    private) echo "task_private" ;;
    symlinks) echo "task_symlinks" ;;
    services) echo "task_services" ;;
    coder) echo "task_coder" ;;
    emacs) echo "task_emacs" ;;
    *) return 1 ;;
  esac
}

# Default task order for full installation
DEFAULT_TASKS=(homebrew packages macos shell wm devtools private symlinks services coder emacs)

#
# Main Execution
#

function show_usage() {
  cat << EOF
Usage: $0 <action> [tasks...] [options]

Actions:
  install           Run installation tasks
  upgrade           Run upgrade tasks
  doctor            Run health checks

Tasks for install/upgrade (run all if none specified):
  homebrew          Install/update Homebrew
  packages          Install packages from Brewfiles (fish from apt on Coder)
  macos             Configure macOS defaults
  shell             Set up fish shell (started from bash on Coder)
  wm                Configure yabai + skhd
  devtools          Set up git, ssh, gpg
  private           Sync private config (clone environment-private, adopt Claude memory)
  symlinks          Create symlinks
  services          Set up launchd services (cron for private-sync on Linux)
  coder             Set up a Coder workspace (~/work, private setup, checks)
  emacs             Set up Emacs (supports emacs:subtask syntax)

Checks for doctor (run all if none specified):
  brew              Check for orphan packages not in Brewfiles
  shell             Verify fish is the default shell (started from bash on Coder)
  wm                Check yabai/skhd are running
  symlinks          Verify symlinks are correct
  services          Check launchd services are loaded
  emacs             Run eldev lint

Options:
  --dry-run         Show what would be done without doing it
  --force           Skip dependency checks
  -h, --help        Show this help

Examples:
  $0 install                    # Full installation
  $0 install packages wm        # Just packages and window manager
  $0 upgrade packages           # Upgrade packages only
  $0 install emacs:config       # Run specific Emacs subtask
  $0 install --dry-run          # See what would happen
  $0 doctor                     # Run all health checks
  $0 doctor brew                # Check only brew packages

EOF
}

function main() {
  # Parse action
  ACTION=${1:-}
  case "$ACTION" in
    install|upgrade)
      shift
      ;;
    doctor)
      shift
      # Collect doctor checks
      local doctor_checks=()
      while [[ $# -gt 0 ]]; do
        case "$1" in
          -h|--help)
            show_usage
            exit 0
            ;;
          brew|shell|wm|symlinks|services|emacs)
            doctor_checks+=("$1")
            shift
            ;;
          *)
            error "Unknown doctor check: $1"
            show_usage
            exit 1
            ;;
        esac
      done
      show_greeting
      run_doctor ${doctor_checks[@]+"${doctor_checks[@]}"}
      exit $?
      ;;
    -h|--help|help)
      show_usage
      exit 0
      ;;
    "")
      error "No action specified"
      show_usage
      exit 1
      ;;
    *)
      error "Unknown action: $ACTION"
      show_usage
      exit 1
      ;;
  esac

  # Parse options and tasks
  DRY_RUN=false
  FORCE=false
  SELECTED_TASKS=()
  EMACS_SUBTASKS=()

  while [[ $# -gt 0 ]]; do
    case "$1" in
      --dry-run)
        DRY_RUN=true
        shift
        ;;
      --force)
        FORCE=true
        shift
        ;;
      -h|--help)
        show_usage
        exit 0
        ;;
      emacs:*)
        SELECTED_TASKS+=(emacs)
        EMACS_SUBTASKS+=("${1#emacs:}")
        shift
        ;;
      *)
        if is_valid_task "$1"; then
          SELECTED_TASKS+=("$1")
        else
          error "Unknown task: $1"
          show_usage
          exit 1
        fi
        shift
        ;;
    esac
  done

  # Use default tasks if none specified
  if [[ ${#SELECTED_TASKS[@]} -eq 0 ]]; then
    SELECTED_TASKS=("${DEFAULT_TASKS[@]}")
  fi

  # Show greeting
  show_greeting

  # Show configuration
  log "━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━"
  info "Bootstrap Configuration"
  log "━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━"
  log "  Action:       $ACTION"
  log "  OS:           $OS_NAME $OS_VERSION"
  log "  User:         $USER"
  log "  Hostname:     $(hostname -s)"
  log "  Tasks:        ${SELECTED_TASKS[*]}"
  if [[ ${#EMACS_SUBTASKS[@]} -gt 0 ]]; then
    log "  Emacs:        ${EMACS_SUBTASKS[*]}"
  fi
  if [[ "$DRY_RUN" == "true" ]]; then
    log "  Mode:         ${YELLOW}DRY RUN${RESET}"
  fi
  log "━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━"
  log ""

  # Acquire lock
  if [[ "$DRY_RUN" != "true" ]]; then
    acquire_lock
  fi

  # Run tasks
  local failed_tasks=()
  local completed_tasks=()

  for task in "${SELECTED_TASKS[@]}"; do
    if ! "$(get_task_function "$task")"; then
      failed_tasks+=("$task")
    else
      completed_tasks+=("$task")
    fi
    log ""
  done

  # Summary
  log "━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━"
  info "Summary"
  log "━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━"

  if [[ ${#completed_tasks[@]} -gt 0 ]]; then
    success "Completed: ${completed_tasks[*]}"
  fi

  if [[ ${#failed_tasks[@]} -gt 0 ]]; then
    error "Failed: ${failed_tasks[*]}"
    exit 1
  fi

  if [[ "$DRY_RUN" == "true" ]]; then
    log ""
    info "This was a dry run. Run without --dry-run to apply changes."
  fi

  show_farewell
  success "The theme is complete!"
}

main "$@"
