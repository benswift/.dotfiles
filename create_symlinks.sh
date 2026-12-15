#!/usr/bin/env bash

set -euo pipefail

# Configuration
DOTFILES_DIR="${DOTFILES_DIR:-$HOME/.dotfiles}"
DRY_RUN="${DRY_RUN:-false}"

source "$DOTFILES_DIR/lib/log.sh"
source "$DOTFILES_DIR/lib/symlink-manifest.sh"

# Helper function to create symlinks with error handling
create_symlink() {
    local source_path="$1"
    local target="$2"
    local parent_dir

    # Check if source exists
    if [[ ! -e "$source_path" ]]; then
        echo -e "${RED}✗ Source not found: $source_path${NC}"
        return 1
    fi

    # Create parent directory if needed
    parent_dir="$(dirname "$target")"
    if [[ ! -d "$parent_dir" ]]; then
        if [[ "$DRY_RUN" == "true" ]]; then
            echo -e "${YELLOW}[DRY RUN] Would create directory: $parent_dir${NC}"
        else
            mkdir -p "$parent_dir"
        fi
    fi

    # Check if target exists and is not a symlink
    if [[ -e "$target" && ! -L "$target" ]]; then
        echo -e "${RED}✗ Target exists and is not a symlink: $target${NC}"
        echo "  Consider backing up and removing it first"
        return 1
    fi

    # Create the symlink
    if [[ "$DRY_RUN" == "true" ]]; then
        echo -e "${YELLOW}[DRY RUN] Would link: $target -> $source_path${NC}"
    else
        ln -sfn "$source_path" "$target"
        echo -e "${GREEN}✓ Linked: $target -> $source_path${NC}"
    fi
}

create_symlink_with_backup() {
    local source_path="$1"
    local target="$2"
    local timestamp

    if [[ -e "$target" && ! -L "$target" ]]; then
        if cmp -s "$source_path" "$target"; then
            if [[ "$DRY_RUN" == "true" ]]; then
                echo -e "${YELLOW}[DRY RUN] Would replace identical file with symlink: $target${NC}"
            else
                rm "$target"
            fi
        else
            timestamp="$(date +%Y%m%d%H%M%S)"
            if [[ "$DRY_RUN" == "true" ]]; then
                echo -e "${YELLOW}[DRY RUN] Would back up existing file: $target -> $target.backup.$timestamp${NC}"
            else
                mv "$target" "$target.backup.$timestamp"
            fi
        fi
    fi

    create_symlink "$source_path" "$target"
}

merge_json() {
    local source_path="$1"
    local target="$2"
    local tmp

    if ! command -v jq &>/dev/null; then
        echo -e "${YELLOW}⚠ jq not installed, skipped merge: $target${NC}"
        return 0
    fi
    if [[ "$DRY_RUN" == "true" ]]; then
        echo -e "${YELLOW}[DRY RUN] Would merge $source_path into $target${NC}"
        return 0
    fi

    mkdir -p "$(dirname "$target")"
    tmp="$(mktemp "$target.XXXXXX")"
    settings_merge "$source_path" "$target" >"$tmp" || {
        rm -f "$tmp"
        echo -e "${RED}✗ Merge failed: $target${NC}"
        return 1
    }
    chmod 600 "$tmp"
    if [[ -f "$target" && ! -L "$target" ]] && cmp -s "$tmp" "$target"; then
        rm "$tmp"
        echo -e "${GREEN}✓ In sync: $target${NC}"
    else
        mv -f "$tmp" "$target"
        echo -e "${GREEN}✓ Merged: $source_path -> $target${NC}"
    fi
}

# Remove the links an earlier run made whose entries have since left the
# manifest: a retired config's, or a unit's on a host that no longer gets it.
# The state file lists what the last run linked, so only this script's own
# links are candidates, and one is removed only while it still points into
# this repo.
prune_stale_links() {
    local state="${XDG_STATE_HOME:-$HOME/.local/state}/dotfiles/links"
    local wanted=$'\n' entry link
    for entry in "${SYMLINK_MANIFEST[@]}" "${SYMLINK_MANIFEST_WITH_BACKUP[@]}"; do
        wanted+="$(manifest_target "$entry")"$'\n'
    done
    if [[ -f "$state" ]]; then
        while IFS= read -r link; do
            [[ "$wanted" == *$'\n'"$link"$'\n'* ]] && continue
            [[ -L "$link" && "$(readlink "$link")" == "$DOTFILES_DIR"/* ]] || continue
            if [[ "$DRY_RUN" == "true" ]]; then
                echo -e "${YELLOW}[DRY RUN] Would remove stale link: $link${NC}"
            else
                rm "$link"
                rmdir "$(dirname "$link")" 2>/dev/null || true
                echo -e "${GREEN}✓ Removed stale link: $link${NC}"
            fi
        done <"$state"
    fi
    [[ "$DRY_RUN" == "true" ]] && return 0
    mkdir -p "$(dirname "$state")"
    printf '%s' "${wanted#$'\n'}" >"$state"
}

main() {
    echo "Setting up dotfiles symlinks..."
    echo "Dotfiles directory: $DOTFILES_DIR"

    if [[ "$DRY_RUN" == "true" ]]; then
        echo -e "${YELLOW}Running in DRY RUN mode - no changes will be made${NC}"
    fi

    local entry

    echo -e "\nLinking manifest entries..."
    # A conflicting target is reported and skipped rather than aborting the
    # run, so one stray file doesn't leave every later link unmade.
    local failed=0
    for entry in "${SYMLINK_MANIFEST[@]}"; do
        create_symlink "$(manifest_source "$entry")" "$(manifest_target "$entry")" || failed=$((failed + 1))
    done

    echo -e "\nLinking tool-rewritten configs (with backup)..."
    for entry in "${SYMLINK_MANIFEST_WITH_BACKUP[@]}"; do
        create_symlink_with_backup "$(manifest_source "$entry")" "$(manifest_target "$entry")" || failed=$((failed + 1))
    done

    echo -e "\nMerging tool-rewritten settings..."
    for entry in "${JSON_MERGE_MANIFEST[@]}"; do
        merge_json "$(manifest_source "$entry")" "$(manifest_target "$entry")" || failed=$((failed + 1))
    done

    echo -e "\nPruning stale links..."
    prune_stale_links

    if ((failed)); then
        echo -e "\n${RED}✗ $failed entries failed (see above)${NC}"
        return 1
    fi
    echo -e "\n${GREEN}Done!${NC}"
}

# Parse command-line arguments
while [[ $# -gt 0 ]]; do
    case "$1" in
    --dry-run | -n)
        DRY_RUN=true
        shift
        ;;
    --help | -h)
        echo "Usage: $0 [OPTIONS]"
        echo ""
        echo "Options:"
        echo "  -n, --dry-run    Show what would be done without making changes"
        echo "  -h, --help       Show this help message"
        echo ""
        echo "Environment variables:"
        echo "  DOTFILES_DIR     Set the dotfiles directory (default: ~/.dotfiles)"
        echo "  DRY_RUN          Set to 'true' for dry run mode"
        exit 0
        ;;
    *)
        echo "Unknown option: $1"
        echo "Use --help for usage information"
        exit 1
        ;;
    esac
done

main
