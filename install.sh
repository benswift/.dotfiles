#!/usr/bin/env bash
#
# Bootstrap dotfiles on a new machine
# Usage: curl -fsSL https://raw.githubusercontent.com/benswift/.dotfiles/main/install.sh | bash
#
set -euo pipefail

DOTFILES_REPO="${DOTFILES_REPO:-https://github.com/benswift/.dotfiles.git}"
DOTFILES_DIR="${DOTFILES_DIR:-$HOME/.dotfiles}"

RED='\033[0;31m'
GREEN='\033[0;32m'
YELLOW='\033[1;33m'
NC='\033[0m'

info() { echo -e "${GREEN}[info]${NC} $1"; }
warn() { echo -e "${YELLOW}[warn]${NC} $1"; }
error() { echo -e "${RED}[error]${NC} $1" >&2; }

command_exists() { command -v "$1" &>/dev/null; }

detect_platform() {
    case "$(uname -s)" in
    Darwin) echo "macos" ;;
    Linux) echo "linux" ;;
    *) echo "unknown" ;;
    esac
}

install_homebrew() {
    if command_exists brew; then
        info "Homebrew already installed"
        return
    fi

    info "Installing Homebrew..."
    /bin/bash -c "$(curl -fsSL https://raw.githubusercontent.com/Homebrew/install/HEAD/install.sh)"

    # Set up brew for this session
    if [[ -f /opt/homebrew/bin/brew ]]; then
        eval "$(/opt/homebrew/bin/brew shellenv)"
    fi
}

install_mise() {
    if command_exists mise; then
        info "mise already installed"
        return
    fi

    info "Installing mise..."
    curl -fsSL https://mise.run | sh

    # Add mise to path for this session
    export PATH="$HOME/.local/bin:$PATH"

    if ! command_exists mise; then
        error "mise installation failed"
        exit 1
    fi
}

# launchd-run caps each job's run with GNU timeout, which macOS doesn't ship.
install_coreutils() {
    if command_exists timeout || command_exists gtimeout; then
        return
    fi
    info "Installing coreutils..."
    brew install coreutils
}

# mosh: mitigates high-latency SSH (predictive echo, frame sync, roaming).
# No prebuilt binaries exist, so it can't come from mise --- platform package
# manager on both OSes (installs both the client and mosh-server).
install_mosh() {
    if command_exists mosh; then
        info "mosh already installed"
        return
    fi

    info "Installing mosh..."
    if [[ "$platform" == "macos" ]]; then
        brew install mosh
    elif command_exists apt-get; then
        sudo apt-get install -y mosh
    elif command_exists dnf; then
        sudo dnf install -y mosh
    else
        warn "no known package manager --- install mosh manually"
    fi
}

clone_dotfiles() {
    if [[ -d "$DOTFILES_DIR" ]]; then
        info "Dotfiles already exist at $DOTFILES_DIR"
        info "Pulling latest changes..."
        git -C "$DOTFILES_DIR" pull --rebase || warn "Could not pull latest (maybe local changes?)"
    else
        info "Cloning dotfiles to $DOTFILES_DIR..."
        git clone "$DOTFILES_REPO" "$DOTFILES_DIR"
    fi
}

apply_dotfiles() {
    info "Linking config, installing tools and running the builds..."
    # Shims, so each tool `mise install` adds is on PATH for the steps that
    # follow it, here and in `dotfiles apply`.
    export PATH="$HOME/.local/share/mise/shims:$PATH"
    # bin/dotfiles is a uv script, and uv comes from the mise config this very
    # step links into place, so borrow one for the first run. --no-jobs: the
    # jobs wait for the first `dotfiles update`, which brings the private
    # overlay they run from.
    mise exec uv@latest -- "$DOTFILES_DIR/bin/dotfiles" apply --no-jobs ||
        warn "some steps failed --- see the marks above, then run 'dotfiles apply'"
}

setup_previewers() {
    info "Installing yazi plugins..."
    # piper.yazi, pinned in yazi/package.toml; yazi/yazi.toml routes previews
    # through it into bin/ts-cat
    ya pkg install || warn "ya pkg install failed --- yazi previews will use the built-in previewer"
}

install_claude() {
    if command_exists claude; then
        info "Claude Code already installed"
        return
    fi

    info "Installing Claude Code..."
    curl -fsSL https://claude.ai/install.sh | bash
}

install_agent_skills() {
    mkdir -p "$HOME/.agents"

    info "Installing agent-browser skill..."
    # mise exec rather than bare npx: in this non-interactive shell mise's
    # activation hook never fires, so mise-managed node isn't on PATH yet
    # --global --agent --yes answer the three prompts (scope, agents, confirm):
    # without them the CLI refuses to run off a terminal, and installs nothing.
    # "universal" is ~/.agents/skills, the directory Codex reads.
    mise exec -- npx --yes skills add vercel-labs/agent-browser \
        --global --agent universal --yes
}

main() {
    echo ""
    echo "╔═══════════════════════════════════════╗"
    echo "║       Dotfiles Bootstrap Script       ║"
    echo "╚═══════════════════════════════════════╝"
    echo ""

    local platform
    platform=$(detect_platform)
    info "Detected platform: $platform"

    if [[ "$platform" == "unknown" ]]; then
        error "Unsupported platform: $(uname -s)"
        exit 1
    fi

    # Check for required tools
    if ! command_exists git; then
        error "git is required but not installed"
        exit 1
    fi

    if ! command_exists curl; then
        error "curl is required but not installed"
        exit 1
    fi

    if [[ "$platform" == "macos" ]]; then
        install_homebrew
        install_coreutils
    fi
    install_mosh
    install_mise
    clone_dotfiles
    # Before apply, whose agent config sync registers plugins with it.
    install_claude
    apply_dotfiles
    setup_previewers
    install_agent_skills

    echo ""
    info "Bootstrap complete!"
    echo ""
    echo "Next steps:"
    echo "  1. Restart your shell or run: source ~/.zshrc"
    echo "  2. Add this machine's ssh key to GitHub (gitconfig rewrites github"
    echo "     https URLs to ssh), then run 'dotfiles update': it clones the"
    echo "     private overlay and starts this host's jobs"
    echo "  3. Run 'dotfiles doctor' to verify setup"
    if [[ "$platform" == "macos" ]]; then
        echo "  4. Install additional tools as needed with 'brew install' or 'mise use'"
    else
        echo "  4. Install additional tools as needed with your package manager or 'mise use'"
    fi
    echo ""
}

main "$@"
