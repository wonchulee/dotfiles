#!/usr/bin/env bash
# setup_common.sh — shared setup: symlinks, tools, git config

set -euo pipefail

DOTFILES_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"

# shellcheck source=scripts/setup_claude.sh
source "$DOTFILES_DIR/scripts/setup_claude.sh"

# -- symlinks --------------------------------------------------------------
is_lazyvim_configured() {
  local lazy_config="$HOME/.config/nvim/lua/config/lazy.lua"

  [ -f "$lazy_config" ] && grep -q 'LazyVim/LazyVim' "$lazy_config"
}

backup_if_exists() {
  local path="$1"

  if [ -e "$path" ] || [ -L "$path" ]; then
    local backup="${path}.bak"
    if [ -e "$backup" ] || [ -L "$backup" ]; then
      backup="${path}.bak.$(date +%Y%m%d%H%M%S)"
    fi

    log_warn "backing up $path -> $backup"
    mv "$path" "$backup"
  fi
}

setup_lazyvim() {
  log_info "=== Configuring LazyVim ==="

  if is_lazyvim_configured; then
    log_info "LazyVim already configured"
    return
  fi

  # Follow LazyVim's installation guidance: back up any existing Neovim
  # config/data/state/cache before installing a LazyVim-based config.
  backup_if_exists "$HOME/.config/nvim"
  backup_if_exists "$HOME/.local/share/nvim"
  backup_if_exists "$HOME/.local/state/nvim"
  backup_if_exists "$HOME/.cache/nvim"

  ensure_symlink "$DOTFILES_DIR/nvim" "$HOME/.config/nvim"
}

setup_symlinks() {
  log_info "=== Creating symlinks ==="

  ensure_symlink "$DOTFILES_DIR/tmux/.tmux.conf"         "$HOME/.tmux.conf"
  ensure_symlink "$DOTFILES_DIR/fish/config.fish"        "$HOME/.config/fish/config.fish"
  ensure_symlink "$DOTFILES_DIR/fish/fish_plugins"       "$HOME/.config/fish/fish_plugins"
  ensure_symlink "$DOTFILES_DIR/alacritty/alacritty.toml" "$HOME/.config/alacritty/alacritty.toml"
  ensure_symlink "$DOTFILES_DIR/ghostty/config.ghostty"  "$HOME/.config/ghostty/config.ghostty"
  ensure_symlink "$DOTFILES_DIR/bash/.bashrc"            "$HOME/.bashrc"
  setup_lazyvim
  ensure_symlink "$DOTFILES_DIR/cargo/config.toml"       "$HOME/.cargo/config.toml"
}

# -- agent-config ----------------------------------------------------------
setup_agent_config() {
  log_info "=== Setting up agent-config ==="

  local agent_config_dir
  agent_config_dir="$(dirname "$DOTFILES_DIR")/agent-config"

  if [ -d "$agent_config_dir/.git" ]; then
    log_info "agent-config already present: $agent_config_dir"
  else
    log_info "Cloning agent-config to $agent_config_dir..."
    if ! git clone --recurse-submodules \
      git@github.com:wonchulee/agent-config.git "$agent_config_dir"; then
      log_warn "Failed to clone agent-config (check SSH access); skipping"
      return 0
    fi
  fi

  log_info "Syncing agent-config submodules..."
  git -C "$agent_config_dir" submodule update --init --recursive \
    || log_warn "Failed to init agent-config submodules"

  local bridge_dir="$agent_config_dir/extensions/pi-claude-bridge"
  if [ -f "$bridge_dir/package.json" ]; then
    if has_command npm; then
      log_info "Installing pi-claude-bridge npm dependencies..."
      (cd "$bridge_dir" && npm install) \
        || log_warn "npm install failed in pi-claude-bridge"
    else
      log_warn "npm not found; skipping pi-claude-bridge dependency install"
    fi
  fi

  setup_agent_config_symlinks "$agent_config_dir"
}

# -- agent-config symlinks -------------------------------------------------
setup_agent_config_symlinks() {
  local agent_config_dir="$1"

  log_info "Linking pi/claude config from agent-config..."

  ensure_symlink "$agent_config_dir/pi-agent/AGENTS.md"     "$HOME/.pi/agent/AGENTS.md"
  ensure_symlink "$agent_config_dir/pi-agent/models.json"   "$HOME/.pi/agent/models.json"
  ensure_symlink "$agent_config_dir/pi-agent/settings.json" "$HOME/.pi/agent/settings.json"
  ensure_symlink "$agent_config_dir/extensions"            "$HOME/.pi/agent/extensions"
  ensure_symlink "$agent_config_dir/themes"                "$HOME/.pi/agent/themes"
  ensure_symlink "$agent_config_dir/skills"                "$HOME/.claude/skills"
}

# -- pi --------------------------------------------------------------------
install_pi() {
  if has_command pi; then
    log_info "pi already installed: $(pi --version 2>/dev/null || echo installed)"
    return
  fi

  log_info "Installing pi..."
  curl -fsSL https://pi.dev/install.sh | sh
}

# -- language/package-manager helpers --------------------------------------
load_cargo_env() {
  if [ -f "$HOME/.cargo/env" ]; then
    # shellcheck source=/dev/null
    source "$HOME/.cargo/env"
  fi
}

load_volta_env() {
  export VOLTA_HOME="$HOME/.volta"
  export PATH="$VOLTA_HOME/bin:$PATH"
}

load_go_env() {
  export PATH="$HOME/.local/go/bin:$HOME/go/bin:$PATH"
}

install_neovim_linux() {
  if [ "$(uname -s)" != "Linux" ]; then
    log_warn "Neovim tarball install is only supported on Linux"
    return 0
  fi

  if [ "$(uname -m)" != "x86_64" ]; then
    log_error "Unsupported Neovim tarball architecture: $(uname -m)"
    return 1
  fi

  local archive install_dir tmpdir url
  archive="nvim-linux-x86_64.tar.gz"
  install_dir="/opt/nvim-linux-x86_64"
  url="https://github.com/neovim/neovim/releases/latest/download/${archive}"
  tmpdir="$(mktemp -d)"

  log_info "Installing latest Neovim to ${install_dir}..."
  (
    cd "$tmpdir"
    curl -LO "$url"
  )
  sudo rm -rf "$install_dir"
  sudo tar -C /opt -xzf "$tmpdir/$archive"
  rm -rf "$tmpdir"
}

ensure_go() {
  load_go_env

  if has_command go; then
    log_info "go already installed: $(go version)"
    return
  fi

  local os arch version archive url tmpdir
  os="$(uname -s | tr '[:upper:]' '[:lower:]')"
  case "$(uname -m)" in
    x86_64|amd64) arch="amd64" ;;
    aarch64|arm64) arch="arm64" ;;
    *)
      log_error "Unsupported Go architecture: $(uname -m)"
      return 1
      ;;
  esac

  version="$(curl -fsSL 'https://go.dev/VERSION?m=text' | head -n 1)"
  if [ -z "$version" ]; then
    log_error "Failed to resolve latest Go version"
    return 1
  fi

  archive="${version}.${os}-${arch}.tar.gz"
  url="https://go.dev/dl/${archive}"
  tmpdir="$(mktemp -d)"

  log_info "Installing Go ${version}..."
  curl -fsSL "$url" -o "$tmpdir/$archive"
  rm -rf "$HOME/.local/go"
  mkdir -p "$HOME/.local"
  tar -C "$HOME/.local" -xzf "$tmpdir/$archive"
  rm -rf "$tmpdir"

  load_go_env
}

ensure_volta() {
  load_volta_env

  if ! has_command volta; then
    log_info "Installing volta..."
    curl -fsSL https://get.volta.sh | bash
    load_volta_env
  else
    log_info "volta already installed"
  fi
}

install_node_with_volta() {
  ensure_volta

  if ! has_command volta; then
    log_error "volta is not available after installation"
    return 1
  fi

  if volta list node 2>/dev/null | grep -q '^default node'; then
    log_info "volta: node already installed"
  else
    log_info "volta: installing node..."
    volta install node
  fi
}

ensure_rustup() {
  if ! has_command rustup; then
    log_info "Installing rustup..."
    curl --proto '=https' --tlsv1.2 -sSf https://sh.rustup.rs | sh -s -- -y
  else
    log_info "rustup already installed"
  fi

  load_cargo_env
}

ensure_cargo_binstall() {
  ensure_rustup

  if ! has_command cargo; then
    log_error "cargo is not available after rustup installation"
    return 1
  fi

  if has_command cargo-binstall || cargo binstall --version >/dev/null 2>&1; then
    log_info "cargo-binstall already installed"
    return
  fi

  log_info "Installing cargo-binstall..."
  curl -fsSL \
    https://raw.githubusercontent.com/cargo-bins/cargo-binstall/main/install-from-binstall-release.sh \
    | bash
  load_cargo_env

  if ! has_command cargo-binstall && ! cargo binstall --version >/dev/null 2>&1; then
    log_error "cargo-binstall is not available after installation"
    return 1
  fi
}

install_cargo_packages() {
  ensure_cargo_binstall

  # Format: cargo-package:command-to-check
  local cargo_pkgs=(
    eza:eza
    ripgrep:rg
    alacritty:alacritty
    sccache:sccache
    bat:bat
    fd-find:fd
  )

  local spec pkg cmd
  for spec in "${cargo_pkgs[@]}"; do
    pkg="${spec%%:*}"
    cmd="${spec##*:}"

    if has_command "$cmd"; then
      log_info "cargo: $pkg already installed"
    else
      log_info "cargo: installing $pkg binary..."
      cargo binstall -y "$pkg"
    fi
  done
}

install_go_packages() {
  ensure_go

  if ! has_command go; then
    log_error "go is not available after installation"
    return 1
  fi

  # Format: command:go-install-target
  local go_pkgs=(
    lazygit:github.com/jesseduffield/lazygit@latest
  )

  local spec cmd target
  for spec in "${go_pkgs[@]}"; do
    cmd="${spec%%:*}"
    target="${spec#*:}"

    if has_command "$cmd"; then
      log_info "go: $cmd already installed"
    else
      log_info "go: installing $cmd..."
      go install "$target"
    fi
  done
}

# -- tools -----------------------------------------------------------------
setup_tools() {
  log_info "=== Installing tools ==="

  # tpm (tmux plugin manager)
  local tpm_dir="$HOME/.tmux/plugins/tpm"
  if [ ! -d "$tpm_dir" ]; then
    log_info "Installing tpm..."
    git clone https://github.com/tmux-plugins/tpm "$tpm_dir"
  else
    log_info "tpm already installed"
  fi

  if has_command tmux && [ -f "$HOME/.tmux.conf" ]; then
    log_info "Installing tmux plugins..."
    "$tpm_dir/bin/install_plugins"

    if tmux list-sessions &>/dev/null; then
      log_info "Reloading tmux configuration..."
      tmux source-file "$HOME/.tmux.conf"
    fi
  else
    log_warn "tmux or ~/.tmux.conf not found; skipping tmux plugin installation"
  fi

  install_node_with_volta
  install_pi
  setup_agent_config
  install_cargo_packages
  install_go_packages

  # starship
  if ! has_command starship; then
    log_info "Installing starship..."
    curl -fsSL https://starship.rs/install.sh | sh -s -- -y
  else
    log_info "starship already installed"
  fi

  # Claude Code
  install_claude_code
  print_claude_plugins_hint

  # git config
  log_info "Setting git config..."
  git config --global core.editor nvim
}
