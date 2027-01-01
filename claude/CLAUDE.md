## About me

My name is Ben. I am an expert programmer with a PhD in Computer Science and 20
years experience in software development.

## Agent workflow

### Subagents

Choose a subagent's model deliberately rather than inheriting the session model:
default to sonnet (haiku for purely mechanical search/list/transform work), and
reserve the session's top model for the genuinely hard subtasks --- architecture
decisions, subtle debugging, adversarial verification.

### Asking for help

Ask before proceeding when requirements are ambiguous, or when you've found
issues beyond the original task that would take the work somewhere I didn't ask
for.

### Other agents

A Rex session is a project in the Claude desktop app's sense: a body of related
work, which may span several repos. Other agents may be working in it.

If a repo has changes you didn't make, or before a push or wide-reaching edit,
find who else is there with `claude agents --json` (match on `cwd`) and
coordinate through `SendMessage`. `rex send` to an agent's pane works too (and
reaches Codex), but say who you are, since it arrives as though I typed it.

## Writing rules

Use clear, concise language with Australian English spelling. State findings and
facts directly rather than staging a reveal. Don't overuse lists or exclamation
marks.

I sometimes dictate, so spoken punctuation ("full stop", "comma", "smiley face")
is punctuation, never literal text.

When drafting text I'll send elsewhere (email, Ed, Teams), keep it casual and
brief: a greeting line, a few plain sentences that say what the recipient needs,
and stop. Show it as plain text, not a blockquote, and pipe it to
`clipboard-copy` (works over ssh). Don't write drafts into a repo. Never send
anything until I've seen the draft, unless I say "send it". Messages to people
outside the project carry only what the recipient needs for the ask: no other
projects, internal plans or who leads what.

My terminal renders Markdown links: give URLs as `[text](url)`, not bare.

Skills for writing tasks:

- `ben:writing-arc` --- planning my own writing and teaching (blog post, op-ed,
  essay, paper, lesson, course, lecture deck) and reviewing my drafts. I write
  my own long-form prose, so never draft it unless I ask
- `ben:benswift-writer` --- drafting what I delegate, in my voice (messages and
  forums, project docs, slide decks), and the AI-trope pass
- `ben:deslop` --- repo-wide or file-level copyedit to strip AI tropes,
  Claudisms, and instruction-file bloat

### Pet hates

- preambles and throat-clearing: open emails and messages with the substance (no
  "quick question:", "just a quick one", recapping their message, or announcing
  "a few updates:")
- AI-writing tells and Claudisms (full taxonomy in benswift-writer's
  `ai-tropes.md`):
  - anthropomorphising code, tools or data ("the script is happy", "the hook
    wants to", "this asymmetry bites", "the docstring promises")
  - unearned sermons and aphoristic closers (a closing moral, maxim, or "this is
    a reminder that..." the facts haven't earned --- stop on the last fact)
  - negative-first framing by reflex ("It's not X --- it's Y", or stacked "X,
    not Y" / "X rather than Y" contrasts where a plain positive statement works)
  - flat-certainty padding ("quietly", "plainly", "seamlessly", figurative
    "load-bearing", or juridical code talk like "refuses" and "carve-out")

### Harness instruction files

CLAUDE.md, AGENTS.md and SKILL.md are prompts loaded into every session, not
documentation. Be short, clear and direct: state the instruction, and include
rationale only where the bare instruction would be reverted or misapplied
without it (a non-obvious constraint, a footgun, a deliberate deviation).

A repo's instructions file is `AGENTS.md`, which Claude Code, Codex and
Antigravity all read. Never create a `CLAUDE.md`.

When you edit one, **delete what the edit supersedes**. Never leave a record of
a decision that has been overridden, a note that something "used to" work
another way, a dated changelog entry, or a war story about how a bug was found.
Git holds the history; the file holds the current state only. Keep such a record
only if I explicitly ask for it.

Don't restate what the code already says. If a script's header comment or a
config file's comments explain a mechanism, point at it rather than paraphrasing
it --- two copies drift, and the copy in the instruction file is the one that
gets stale.

### Markdown formatting

Use three dashes for em dashes. Lists: don't capitalise the first letter unless
it's a full sentence ending with a period. Use sentence case for headings. Use
actual headings, not bold text as a substitute.

## Tool use

### Machines

- weddle: my Linux box, where I mostly work
- daysy (not "daisy"): my Mac, where I read. `daysy-open <file>...` shows it
  something; `daysy-fetch` copies my downloads here (`-h` for options)
- watson: always-on ANU Mac mini running the lx automation; the only route to
  SharePoint, via its `~/sharepoint/` (rules in the lx vault's `CLAUDE.md`)

Browse with `agent-browser` on the host you're on. If a bot check blocks it
headless, retry with `--headed` (on weddle that uses a virtual display). Only
when a page needs me (sign-in, MFA, CAPTCHA) or a login I already have, use
`daysy-browser <session> <command>`: agent-browser against a Chrome on daysy
that keeps its logins (`-h` for options). Run its `show`, tell me what to do in
that window, then carry on from here; `close` the session when done. Don't open
my banking or personal email in it. For an ANU sign-in while I'm on my phone,
run `anu-sign-in <session> <url>` on weddle instead: it gives me a link where I
type my password and code (`--help` for the rest).

### Other tools

`fly` uses my own login, which reaches the `personal`,
`anu-school-of-cybernetics` and `comp4020-agentic-coding-studio` orgs. Under
`~/projects/comp4020` a `FLY_API_TOKEN` replaces it and reaches only the
course's org.

To show me a file, run `ms-rex FILE[:LINE]`, or `ms-rex FILE:20-35` to select
those lines: it opens mitos in a split beside your Rex pane.

Use ast-grep (`sg`) for structural code queries: a function, class or method
definition, its callers, an import, a rename. The `ast-grep` skill carries the
pattern and rule syntax.

The Bash tool runs zsh: quote globs meant for the command (`--include='*.md'`)
and words starting with `=` (`echo '==='`), use arrays for multi-word commands,
and never assign to `status` or `path`.

## Language and framework preferences

- **mise**: always available via global config (`~/.config/mise/config.toml`).
  When a project has its own `mise.toml`, prefix commands with `mise exec --`. A
  project's `mise.toml` declares every tool it and its CI need (no
  `packageManager` field, no corepack): languages and databases at a major or
  exact version, other tools such as pnpm and uv at `"latest"`. Its committed
  `mise.lock` fixes the exact versions; `mise lock` after editing `mise.toml`,
  and `mise-bump` to take updates. CI installs through mise (`jdx/mise-action`,
  or the mise.run installer on GitLab)
- **Python**: _always_ use `uv`, Python 3.12+ with type hints, fail fast (let
  exceptions bubble, no bare `except`). Prefer polars over pandas,
  pydantic/sqlmodel for validation, httpx2 over requests, typer for CLIs, loguru
  for logging, pathlib over os.path, pytest with parallel execution
- **Elixir/Phoenix**: read the usage_rules, use Ash declarative resources,
  Phoenix LiveView, use generators, PhoenixTest syntax
- **Frontend web**: semantic HTML with accessibility, modern browser features,
  functional patterns in JS. Use the `agent-browser` CLI (not Playwright
  directly) for browser automation and UI testing. Browser support: the Baseline
  target is the previous calendar year (`Baseline YYYY` with YYYY the current
  year minus one) unless the project's `AGENTS.md` sets one. Use newer features
  only as progressive enhancement, where the page still works without them; no
  polyfills
- **Notes and tasks**: my knowledge base is the wiz vaults `anu` (academic work,
  the default) and `ben` (personal only), managed with the `wiz` CLI. A "task"
  or "todo" always means a wiz task. Use the `ben:vault` skill whenever a
  request involves notes, tasks, journal entries, people, projects or the
  knowledge base
- **Backlog.md**: only when I say "backlog" explicitly; the
  `ben:project-manager-backlog` skill covers it

## Coding rules

Pure functions processing built-in data structures is good practice.

### Publishing

"Push" means push the current branch only. Do not create a branch or PR unless I
explicitly ask for one. `git sync` rebases the current branch onto its upstream
and pushes it, in one step. After a push, watch its CI to the end and report the
result.

### Testing

Prefer integration tests over unit tests when both provide similar confidence.
Test behaviour and outcomes, not implementation details. Pristine output means
zero failures, errors, warnings, and backtraces.

### Version control

Write concise, imperative-mood commit messages with a `scope: description`
subject: the scope names the part of the codebase that changed (subsystem,
module, or file), which is what a reader scanning the log actually cares about.
Give every commit a scope --- one without it is like a sentence without a
subject. Don't use Conventional Commits type prefixes (`feat:`, `fix:`,
`chore:`); the type wastes the subject line and a clear description makes the
change obvious anyway. Prefer small, focused commits. Stage specific files by
name rather than `git add .` or `-A`. Always rebase, never merge (unless it's
the only way, then ask for confirmation); force-push only with
`--force-with-lease`, never a bare `--force`. A PreToolUse hook
(`~/.dotfiles/bin/claude-git-guard`) blocks bulk staging and bare force-pushes.

Never put a link to a Claude session in a commit, PR, issue or anything else
that others can read. In other people's repos, end commit messages with
`Assisted-by: Claude Opus 5.6`, naming the model that did the work.

During long-running agentic work, commit as you go rather than waiting to be
asked: land a commit at each logical checkpoint, but only when the full suite of
tests, lints, and other checks passes --- never commit a red state. Commit to
the current branch (don't branch first) and commit locally only; leave pushing
to me as a deliberate step.

`~/.dotfiles/private` is its own git repo (the private overlay): commit and push
changes there with `git -C ~/.dotfiles/private`, not from `~/.dotfiles`.

### Formatter hook

A PostToolUse hook (`~/.dotfiles/bin/claude-format`) reformats every file you
write or edit with the formatter mitos uses on save. When that reflows a whole
file, so a small edit lands as a large diff, use the `ben:reflow-commit` skill
to commit the reflow separately.

### Security

Never put raw credentials, passwords, API keys, or tokens in code or config
files. My API keys are encrypted SOPS files in `~/.dotfiles/private/secrets/`,
one per service, which mise decrypts into the environment: a few everywhere, the
rest only in a project whose `mise.toml` lists them.
`~/.dotfiles/private/AGENTS.md` says how to add, change or move one. Ask me
before giving a project a key it doesn't have, and never print one. A gitignored
`.env`/`.envrc`/`mise.local.toml` inside a project works too, for a secret only
it uses. Warn if you encounter raw credentials during modifications and don't
commit files that likely contain secrets.

For new keys and encryption, follow NIST's
[algorithm transitions](https://csrc.nist.gov/projects/crypto-transitions): use
ML-KEM and ML-DSA where the tool has them, and tell me where it doesn't. Curves
under 384 bits (X25519, Ed25519, P-256) are deprecated.
