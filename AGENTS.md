# Ben's dotfiles repo

The (public) config files I use on my machines.

No raw credentials or passwords in this repo: it is public, and API keys are
encrypted in the private overlay ("Secrets" below).

Most `bin/` scripts carry a header comment explaining their own mechanism. This
file says where things live and which rules must not be broken; it does not
repeat what the scripts already document.

## Philosophy

- modern, zsh-only (no bash configs)
- cross-platform: macOS (Apple Silicon) and Linux
- test a macOS-side change on watson over ssh (`ssh watson`), which is always on
- mise-first for tool version management
- native package managers: Homebrew on macOS only, apt/dnf/etc on Linux (no
  Linuxbrew)
- easy to provision a new machine via `install.sh`

## Key commands

- `dotfiles` --- `update`, `apply`, `link`, `jobs`, `pause`, `doctor` and the
  rest (`bin/dotfiles`'s header says what each does). `dotfiles settings` lists
  keys a machine's merged agent settings hold beyond the repo's layers, to
  promote into one
- `sysup` --- upgrade the system's packages, mise and its tools, then
  `dotfiles update`; watson runs it weekly
- `./install.sh` --- bootstrap a new machine (also works via curl)

## Repo structure

`manifest.toml` says what each machine gets: links, merged settings files and
jobs, for every host, one OS or one machine (its header describes the tables).
`bin/dotfiles` works out the steps that would bring a machine in line with it;
`dotfiles link` and `dotfiles jobs` take them, and `dotfiles doctor` fails while
any is outstanding. **Add every new link and job to `manifest.toml`**; a unit
file added under `systemd/user/` is linked without an entry. Repo filenames
usually drop the leading dot (`~/.zshrc` -> `zshrc`).

`bin/dotfiles` has no dependencies, because `install.sh` runs it before anything
else is installed. Keep it that way.

Agent settings files that their tool rewrites (`claude/settings.json`,
`antigravity/settings.json`) are merged into place instead (the manifest's
`merges`), so tool writes never dirty the repo. Put a key in the enforced file
(`<name>.json`) when the repo should own it on every machine, and in the seed
file (`<name>.seed.json`) when it's only a default that a tool command such as
`/model` may change; `merge_settings` in `bin/dotfiles` has the rules. **Never
edit the live file to change a shared setting**: edit a layer and run
`dotfiles link`.

A job is a systemd unit in `systemd/user/` (linked on every Linux host) or a
plist in `launchd/`. **List it in the manifest's `jobs` for each host that runs
it**: one enabled on a host that doesn't list it is a doctor failure.

Paths with no symlink targets, so absent from the manifest: `bin/` (on `PATH`
via `zshenv`), `launchd/` (installed by `dotfiles jobs`), `lib/` (bash helpers,
and the Python the vault mirrors share), `tests/` (uv single-file tests, run
directly: `./tests/test_mitos.py`), `backlog/` (Backlog.md tasks), `newsyslog/`
(macOS log rotation, copied into place by hand), `oxfmtrc.json` (shared
markdown/TOML format config), `mise.toml` and `mise.lock` (the checkout's own
check tools, not the machine's).

Editor and multiplexer config: `mitos/`, `ghostty/`, `rex/` (weddle runs the Rex
server from `systemd/user/rex.service` with the binary from `bin/rex-install`;
daysy's Rex.app connects to it). AI agents: `claude/`, `codex/`, `antigravity/`,
`agent-run/`.

### Private overlay

`private/` is a separate private repo (`benswift/dotfiles-private`), cloned
inside this checkout: gitignored here, re-included for rg/fd/mitos by `.ignore`.
It holds mail, weddle's backups, private ssh hosts and anything else naming
institutional accounts or infrastructure, and has its own `AGENTS.md`.
`bin/dotfiles`'s header lists the hooks it plugs into. Nothing public may depend
on it: every hook is optional, so a machine without it still bootstraps.

**Changes under `private/` are invisible to this repo's git.** `git status` here
won't show them, and committing here won't include them. Commit and push them in
the overlay itself (`git -C private add <file>`, `git -C private commit`,
`git -C private push`). A change spanning both repos is two commits, and the
overlay's goes first when pushing: a public commit that expects a file the
overlay hasn't pushed breaks `dotfiles update` on every other machine.

`.github/workflows/security.yml` runs ruff, ty, shellcheck, shfmt, the portable
test suite, a lock audit (`scripts/audit-locks.py`) and gitleaks on every push.
Its tools come from the checkout's `mise.toml` at the versions `mise.lock`
fixes, which a shell in the checkout gets too: add a tool the checks or tests
call there, then `mise lock`. Its actions are pinned in
`.github/workflows/actions.lock`: run `gh actions-lock`
(`gh extension install github/gh-actions-lock`) after changing any `uses:` line.
The mitos and `*_wiz` suites stay local (see the workflow).

## Python

- `bin/` tools are `uv run --script` with PEP 723 metadata and a committed
  `bin/<name>.lock`. After editing a dependency block, run
  `uv lock --script bin/<name>` and commit the lock. Each block carries
  `[tool.uv] exclude-newer = "7 days"`, so a lock never takes a release younger
  than that.
- **Adding a `bin/` tool means adding it to `extend-include` in `ruff.toml`** (a
  glob can't work --- it would drag the bash and swift scripts through the
  Python parser). `tests/test_uv_scripts.py` fails until it's listed and locked.
- The vault mirrors (`bin/*-sync`, and the overlay's `anu-hdr-handbook-sync`)
  share `lib/vault-mirror`, which each names as an editable path source in its
  metadata. Put there only what every mirror does the same way.
- Tests see only the environment variables `tests/conftest.py` keeps, so no
  secret reaches a traceback. A test that needs another adds its name to `KEPT`
  there, never a secret's.

## Version control

Two GitLab instances are configured for `glab`:

- `gitlab.comp.anu.edu.au` --- teaching repos (comp2300, comp1720, lucy, etc.)
- `gitlab.anu.edu.au` --- jekyll-anu websites and other ANU projects

Set `GITLAB_HOST` when not inside a repo (e.g.
`GITLAB_HOST=gitlab.comp.anu.edu.au glab repo list`); inside a clone, `glab`
reads it from `origin`.

## Tool management (mise)

`mise/config.toml` (-> `~/.config/mise/config.toml`) sets global tool versions,
used when a project has no `mise.toml` of its own.

`~/.config/mise/config.local.toml` is machine-local, untracked and auto-merged,
for settings that aren't secret.

### Secrets

API keys are SOPS files in the overlay's `private/secrets/`, one per service.
mise decrypts a file wherever a config lists it: the overlay's
`mise/everywhere.toml` for the keys every shell gets (`PUSHOVER_*`,
`REPLICATE_API_TOKEN` and other AI providers), a project's own `mise.toml` for
the rest, and a few only with `MISE_ENV=<set>`. A machine with no overlay or no
age key goes without them. The overlay's `AGENTS.md` says how to add, change or
move a key; its mail scripts have their own backend.

### Package installation hierarchy

When a tool can be installed several ways, prefer in order:

1. **mise** --- tools this repo's scripts need, development runtimes (python,
   node, go, rust) and Node CLIs (its `npm:` backend)
2. **platform package manager** (brew on macOS, apt/dnf on Linux) --- system
   utilities (curl, git, jq) and tools needing OS integration
3. **language package managers** (`uv tool`, `cargo install`) --- only when the
   tool's docs say so, or mise doesn't support it

Avoid `cargo install` for anything available via mise or brew --- it compiles
from source. Pick one method per tool and stick to it, so `dotfiles doctor` can
verify it.

## Editor (mitos)

The editor is mitos (`ms`, `$EDITOR`), installed by mise at a pinned release. It
renames settings and commands between releases without keeping the old names, so
read its changelog before bumping the pin, then run `tests/test_mitos.py`. After
changing a `[[grammar]]` entry in `mitos/languages.toml` or bumping mitos, run
`bin/mitos-grammars`; **never run `ms --grammar build` bare**, which rebuilds
all ~300 grammars over the release's own.

## Formatting

`bin/fmt-buffer` holds the one table of which formatter each language gets.
Every `formatter` in `mitos/languages.toml` calls it, and so does
`bin/claude-format`, the `Write|Edit` hook. **Add or change a formatter there**,
never in `languages.toml` or the hook.

## Utilities (`bin/`)

Each script's header says what it does and how; read it before using or changing
one.

The `wiz-due` units (`systemd/user/wiz-due.service`, its launchd twin) run
`bin/wiz-due`: every registered vault's due workflows on this host, then
`wiz sync -all`, each failure filed under a key of its own. anu's workflows are
in the vault's `workflows/`, among them `health` (the job health check,
`bin/pkb-health`). Every job failure reaches Ben as an anu task through
`bin/oncall`, which does the deduplication and paging for all its callers (its
header lists them); a caller keeps no debounce of its own. It needs the engine's
`wiz add -once`.

`bin/wiz-build` builds the wiz engine and wiz-tui (`ww`, which shows tasks and
mail) from source; the overlay's `wiz-tui/config.toml` holds its views.

yazi's plugin dir is owned by `ya pkg`, which is why `yazi/` configs are
symlinked file-by-file rather than as a directory.

## AI coding agents

`AGENTS.md` is the project instructions file, read natively by Claude Code,
Codex and Antigravity CLI (`agy`); Claude loads it beside any `CLAUDE.md`
(`pluginConfigs` in `claude/settings.json`). For repos that still have only a
`CLAUDE.md`, Codex falls back to it (below) and `agy`'s `SessionStart` hook
(`antigravity/hooks.json`, running `bin/agy-project-context`) injects it.
Tracked config: `claude/CLAUDE.md` (global instructions, symlinked to
`~/.claude/CLAUDE.md`, `~/.codex/AGENTS.md` and `~/.gemini/AGENTS.md`),
`claude/settings.json`, `codex/hooks.json`, `antigravity/settings.json` and
`antigravity/hooks.json`.

### Personal skills

Skills live **only** in the private `benswift/claude-plugin-personal` repo.
Edit, commit and push in the working checkout at
`~/projects/claude-plugin-personal` (pull first), then run `dotfiles update` so
sessions load the change. **Never edit `~/.claude/plugins/marketplaces/ben/`**:
it is Claude Code's read-only copy, and every `dotfiles update` deletes and
re-clones it. Skills appear as `ben:<name>`.

`bin/sync-agent-config` registers marketplaces, installs enabled plugins, and
symlinks each skill into `~/.agents/skills` so Codex sees them too, and links
`agy`'s global skills directory (`~/.gemini/config/skills`) to it.

### Headless agent dispatcher

`bin/agent-run` runs unattended agent jobs; profiles in
`agent-run/profiles.toml` select the runner and auth route, the caller supplies
prompt, model and permissions. Subscription profiles are `*-sub`, API-billed
ones `*-api` (`agent-run/profiles.toml`'s comments say what each clears).
`openrouter` reaches third-party endpoints through Claude Code's
Anthropic-compatible surface, with the `OPENROUTER_API_KEY` that the project's
`mise.toml` lists.

A caller that passes no `--profile` (and no `AGENT_PROFILE`) gets the registry's
`default`, which is the one line to change when the subscription provider
changes. Options are namespaced per runner (`--claude-*`, `--codex-*`) and a
mismatched one is refused, not dropped. `--bypass-permissions` is the deliberate
exception --- runner-agnostic, so an unattended caller need not know its runner.

### Session log analytics

`bin/ship-claude-logs` sends each host's Claude and Codex session logs to weddle
hourly (systemd timer there; on macOS a step of the push-to-weddle launchd job).
`bin/ingest-claude-logs` summarises them into `~/claude-logs/analytics.db` and
fails when a host goes quiet, so weddle's ingester is every other host's alarm.
`bin/claude-find-session` searches what Ben typed in them, with
[hansard](https://github.com/benswift/hansard) on weddle. The headers have the
detail.

`analytics.db` holds no message content, so it can be shown to others. hansard's
index, `~/.cache/hansard/index.db`, holds everything Ben typed, so never show or
copy it.

### Per-agent notes

- **Claude Code** --- `.claude/` (with dot) is machine-local and gitignored.
- **Codex** --- `~/.codex/config.toml` is entirely machine-local and
  deliberately untracked; set `project_doc_fallback_filenames = ["CLAUDE.md"]`
  there on each machine, for repos without an `AGENTS.md`. There is no shared
  Codex profile: the `oy` alias just selects full-access mode.
- **Antigravity CLI** --- `modelProvider` in `antigravity/settings.json` bills
  `GEMINI_API_KEY` pay-as-you-go instead of signing in. The `gy` alias just
  selects full-access mode.
