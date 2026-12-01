#!/usr/bin/env bash
# setup_macos.sh — macOS-specific setup

set -euo pipefail

# -- packages --------------------------------------------------------------
setup_packages() {
  log_info "=== Installing macOS packages ==="

  export NONINTERACTIVE=1
  export HOMEBREW_NO_ENV_HINTS=1
  export HOMEBREW_NO_INSTALL_CLEANUP=1

  if ! has_command brew; then
    log_info "Homebrew not found. Installing..."
    /bin/bash -c "$(curl -fsSL https://raw.githubusercontent.com/Homebrew/install/HEAD/install.sh)"
    eval "$(/opt/homebrew/bin/brew shellenv)"
  fi

  local packages=(fish fzf shellcheck shfmt jq aspell go gh tmux bat eza ripgrep neovim fd lazygit sccache terminal-notifier)
  for pkg in "${packages[@]}"; do
    if brew list "$pkg" &>/dev/null; then
      log_info "brew: $pkg already installed"
    else
      log_info "brew: installing $pkg..."
      brew install "$pkg"
    fi
  done

  # casks (apps, fonts)
  local casks=(ghostty iterm2 font-blex-mono-nerd-font font-ibm-plex-sans-kr)
  for cask in "${casks[@]}"; do
    if brew list --cask "$cask" &>/dev/null; then
      log_info "brew cask: $cask already installed"
    else
      log_info "brew cask: installing $cask..."
      brew install --cask "$cask"
    fi
  done

  # register fish as login shell
  local fish_path
  fish_path="$(which fish)"
  if ! grep -qF "$fish_path" /etc/shells; then
    log_info "Registering fish in /etc/shells..."
    echo "$fish_path" | sudo tee -a /etc/shells
  else
    log_info "fish already in /etc/shells"
  fi
}

# -- iTerm2 ----------------------------------------------------------------
# Dynamic Profile GUID in iterm2/profiles.json
ITERM2_PROFILE_GUID="1620EF63-A527-429A-B228-6353B07F3C36"

setup_iterm2() {
  log_info "=== Configuring iTerm2 ==="

  ensure_symlink "$DOTFILES_DIR/iterm2/profiles.json" \
    "$HOME/Library/Application Support/iTerm2/DynamicProfiles/dotfiles.json"

  # iTerm2 overwrites its preferences on quit, so changes made while it is
  # running may be lost.
  if pgrep -xq iTerm2; then
    log_warn "iTerm2 is running; quit it and re-run to make sure defaults stick"
  fi

  local domain=com.googlecode.iterm2
  defaults write "$domain" "Default Bookmark Guid" -string "$ITERM2_PROFILE_GUID"
  defaults write "$domain" AllowClipboardAccess -bool true
  defaults write "$domain" ApplePressAndHoldEnabled -bool false
  defaults write "$domain" TabStyleWithAutomaticOption -int 1
  # right click: context menu, middle click: paste from clipboard,
  # three-finger swipe: switch tabs (left/right) and windows (up/down)
  defaults write "$domain" PointerActions '{
    "Button,1,1,," = { Action = kContextMenuPointerAction; };
    "Button,2,1,," = { Action = kPasteFromClipboardPointerAction; };
    "Gesture,ThreeFingerSwipeLeft,," = { Action = kPrevTabPointerAction; };
    "Gesture,ThreeFingerSwipeRight,," = { Action = kNextTabPointerAction; };
    "Gesture,ThreeFingerSwipeUp,," = { Action = kNextWindowPointerAction; };
    "Gesture,ThreeFingerSwipeDown,," = { Action = kPrevWindowPointerAction; };
  }'
}

# -- macOS-only symlinks ---------------------------------------------------
setup_symlinks_macos() {
  log_info "=== Creating macOS-specific symlinks ==="

  # Ghostty also loads this file after ~/.config/ghostty/config.ghostty, so a
  # non-empty copy here would override the dotfiles config.
  local ghostty_app_config="$HOME/Library/Application Support/com.mitchellh.ghostty/config.ghostty"
  if [ -s "$ghostty_app_config" ]; then
    log_warn "Ghostty config also exists at $ghostty_app_config; it overrides the dotfiles config"
  fi

  setup_iterm2
}

# shellcheck source=scripts/setup_claude.sh
source "$DOTFILES_DIR/scripts/setup_claude.sh"
