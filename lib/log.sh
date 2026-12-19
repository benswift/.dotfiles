# shellcheck shell=bash
# shellcheck disable=SC2034  # colours are consumed by sourcing scripts
#
# Shared colour codes and logging helpers for the dotfiles scripts.
# install.sh deliberately does NOT source this --- it runs via curl | bash
# before the repo exists, so it keeps its own copy.

# Colour only on a terminal, so logs and captured output stay plain text.
if [[ -t 1 && -z "${NO_COLOR:-}" ]]; then
    RED='\033[0;31m'
    GREEN='\033[0;32m'
    YELLOW='\033[1;33m'
    CYAN='\033[0;36m'
    NC='\033[0m'
else
    RED='' GREEN='' YELLOW='' CYAN='' NC=''
fi

info() { echo -e "${GREEN}[info]${NC} $1"; }
warn() { echo -e "${YELLOW}[warn]${NC} $1"; }
error() { echo -e "${RED}[error]${NC} $1" >&2; }
