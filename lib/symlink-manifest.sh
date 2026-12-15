# shellcheck shell=bash
# shellcheck disable=SC2034  # the manifest arrays are consumed by sourcing scripts
#
# Single source of truth for every symlink this repo installs, and for the
# jobs each host runs (HOST_JOBS, below). Sourced by create_symlinks.sh (which
# creates the links) and bin/dotfiles (whose `jobs` enables the jobs and whose
# doctor verifies both) --- add new links and jobs here and all three stay in
# sync.
#
# Entries are "repo-relative-source:target"; a leading ~ in the target is
# expanded to $HOME by the consumer. Sources may be files or directories.
#
# Not listed here: ~/.agents/skills. bin/sync-agent-config populates it per-skill
# from the ben marketplace clone (which doesn't exist until claude has run),
# while preserving skills installed independently by other tools.
#
# The private overlay (lib/private.sh) appends its own links and jobs, from
# private/manifest.sh, sourced at the end of this file.

SYMLINK_MANIFEST=(
    # home directory dotfiles
    "Rprofile:~/.Rprofile"
    "gitattributes:~/.gitattributes"
    "gitconfig:~/.gitconfig"
    "gitignore:~/.gitignore"
    "zprofile:~/.zprofile"
    "zshenv:~/.zshenv"
    "zshrc:~/.zshrc"
    # ssh
    "ssh_config:~/.ssh/config"
    # AI agents
    "claude/CLAUDE.md:~/.claude/CLAUDE.md"
    "claude/CLAUDE.md:~/.codex/AGENTS.md"
    "claude/CLAUDE.md:~/.gemini/AGENTS.md"
    "antigravity/hooks.json:~/.gemini/config/hooks.json"
    "agent-run/profiles.toml:~/.config/agent-run/profiles.toml"
    # tools
    "mise/config.toml:~/.config/mise/config.toml"
    "rex/init.lua:~/.config/rex/init.lua"
    "wiz-tui/config.toml:~/.config/wiz-tui/config.toml"
    # yazi: linked file-by-file rather than as a directory, because
    # ~/.config/yazi/plugins is owned by `ya pkg`
    "yazi/yazi.toml:~/.config/yazi/yazi.toml"
    # systemd user units (linked individually because
    # ~/.config/systemd/user/ holds units from several repos). Linked on
    # every Linux host; HOST_JOBS says which host enables which.
    "systemd/user/ship-claude-logs.service:~/.config/systemd/user/ship-claude-logs.service"
    "systemd/user/ship-claude-logs.timer:~/.config/systemd/user/ship-claude-logs.timer"
    "systemd/user/ingest-claude-logs.service:~/.config/systemd/user/ingest-claude-logs.service"
    "systemd/user/ingest-claude-logs.timer:~/.config/systemd/user/ingest-claude-logs.timer"
    # wiz-due: the scheduler for every registered vault's workflows
    "systemd/user/wiz-due.service:~/.config/systemd/user/wiz-due.service"
    "systemd/user/wiz-due.timer:~/.config/systemd/user/wiz-due.timer"
    # unit-oncall: template units, instanced by any timer that wants a failure
    # to reach the anu vault. Never enabled themselves --- a job opts in with
    # OnFailure=unit-oncall@%n.service / OnSuccess=unit-oncall-clear@%n.service
    "systemd/user/unit-oncall@.service:~/.config/systemd/user/unit-oncall@.service"
    "systemd/user/unit-oncall-clear@.service:~/.config/systemd/user/unit-oncall-clear@.service"
    # for headless Linux hosts (see its header)
    "systemd/user/portal-headless.service:~/.config/systemd/user/portal-headless.service"
    # Rex server for thin-client use from daysy
    "systemd/user/rex.service:~/.config/systemd/user/rex.service"
    # oncall drop-ins for units that other repos own: linked file-by-file
    # because the .d/ dirs also hold machine-local overrides
    "systemd/user/aps-scrape.service.d/oncall.conf:~/.config/systemd/user/aps-scrape.service.d/oncall.conf"
    "systemd/user/ooc-find-gigs.service.d/oncall.conf:~/.config/systemd/user/ooc-find-gigs.service.d/oncall.conf"
    "systemd/user/ooc-verify-gigs.service.d/oncall.conf:~/.config/systemd/user/ooc-verify-gigs.service.d/oncall.conf"
    "systemd/user/peculiar-interests.service.d/oncall.conf:~/.config/systemd/user/peculiar-interests.service.d/oncall.conf"
    # whole-directory configs
    "ghostty:~/.config/ghostty"
    "helix:~/.config/helix"
    "mitos:~/.config/mitos"
)

# Targets that tools rewrite in place (so a real file may already exist
# there): back up the existing file before linking.
SYMLINK_MANIFEST_WITH_BACKUP=(
    # Hook definitions are portable; Codex stores their machine-local trust
    # hashes separately in ~/.codex/config.toml.
    "codex/hooks.json:~/.codex/hooks.json"
    # `ya pkg add` rewrites this to record each plugin's rev and hash
    "yazi/package.toml:~/.config/yazi/package.toml"
)

# Settings files a tool rewrites as you use it (`/model`, plugin installs, a
# replaced symlink): merged, not linked, so tool writes never dirty the repo.
# The repo file is the enforced layer and an optional sibling
# `<name>.seed.json` the seed layer; lib/settings-merge.jq says what each owns.
JSON_MERGE_MANIFEST=(
    "claude/settings.json:~/.claude/settings.json"
    "antigravity/settings.json:~/.gemini/antigravity-cli/settings.json"
)

# The jobs this host runs: on Linux the systemd user units to enable, on macOS
# the launchd plists (repo-relative) to install in ~/Library/LaunchAgents.
# `dotfiles jobs` applies the list and `dotfiles doctor` checks it both ways: a
# listed job that isn't running here, and one running here that isn't listed.
HOST_JOBS=()
case "$(uname -s)" in
# Every host runs the scheduler (a workflow's host: decides where it runs) and
# ships its session logs to weddle, which a Mac does from push-to-weddle.
Linux) HOST_JOBS+=(wiz-due.timer ship-claude-logs.timer) ;;
Darwin) HOST_JOBS+=(launchd/com.benswift.wiz-due.plist launchd/com.benswift.push-to-weddle.plist) ;;
esac
case "$(hostname -s)" in
weddle) HOST_JOBS+=(ingest-claude-logs.timer portal-headless.service rex.service) ;;
esac

# Expand a manifest entry into its two parts. Usage:
#   manifest_source "entry"  -> absolute path into the repo
#   manifest_target "entry"  -> absolute path with ~ expanded
manifest_source() { echo "$DOTFILES_DIR/${1%%:*}"; }
manifest_target() {
    local t="${1##*:}"
    echo "${t/#\~/$HOME}"
}

# Print the result of merging a JSON_MERGE_MANIFEST source's layers into the
# live file at target (absent or a symlink counts as empty). Needs jq.
settings_merge() {
    local source_path="$1" target="$2" live='{}'
    local seed="${source_path%.json}.seed.json"
    local seed_args=(--argjson seed '[]')
    [[ -f "$seed" ]] && seed_args=(--slurpfile seed "$seed")
    [[ -f "$target" && ! -L "$target" ]] && live="$(<"$target")"
    [[ -n "${live//[[:space:]]/}" ]] || live='{}'
    jq -f "$DOTFILES_DIR/lib/settings-merge.jq" \
        --slurpfile enforced "$source_path" "${seed_args[@]}" <<<"$live"
}

if [[ -f "$DOTFILES_DIR/private/manifest.sh" ]]; then
    # shellcheck disable=SC1091  # the private overlay's, absent in public CI
    source "$DOTFILES_DIR/private/manifest.sh"
fi

# systemd units are Linux's; a Mac's jobs are the plists in launchd/.
if [[ "$(uname -s)" != Linux ]]; then
    _linux_only=()
    for _entry in "${SYMLINK_MANIFEST[@]}"; do
        [[ "${_entry##*:}" == \~/.config/systemd/* ]] || _linux_only+=("$_entry")
    done
    SYMLINK_MANIFEST=("${_linux_only[@]}")
    unset _linux_only _entry
fi
