# org-files-db - Agent Instructions

Rust CLI that indexes Org files into SQLite and answers queries over them.

## Start here

- Work is tracked as GitHub issues in `hubisan/org-files-db`; the active issue defines
  scope and acceptance criteria. Prefer the most downstream artifact:
  `ticket > spec > conversation`. See `docs/agents/issue-tracker.md`.
- Stable context, goals, non-goals: `.project/tasks/project-context.org`. Public facts:
  `docs/README.org`. Later phases and backlog are GitHub issues.
- Workflow, roles, model profiles ("Model Economy" / "Model Business"), correction budget
  and completion: `docs/agents/WORKFLOW.md`.
- Read history (`.project/tasks/archive/`, `.project/notes/`, `CHANGELOG.org`) only when the
  active issue requires it. Ignore `.project/manual-tests/`, `.project/local/` and
  `old-files/` unless asked.

## Rules

- Chat in the user's language. Write all repository content in English.
- Org files (docs, changelog): bold `*bold*`, code `~name~`, lists `-`, no manual line
  breaks. Prefix source-block lines starting with `*` or `#+` with a comma.
- Small, focused changes; no unrelated refactors. Add or change dependencies (crates,
  features) only when the task needs it, and name each change in the PR.
- Never touch secrets, `.env`, production configs or credentials.
- Branches: `<type>/<slug>` with `feat`, `fix`, `refactor`, `perf`, `docs`, `test`, `ci`,
  `chore`, unless the session prescribes a branch. Commits: Conventional Commits, English.
  Add `Refs: #<issue>`. Merge only when the user asks.
- Ask only for unclear scope, risky or irreversible choices; otherwise state a small
  assumption and continue.

## Checks and docs

- Run `make ci` (fmt, clippy, test, build) before declaring work done. State exactly
  which checks were not run.
- Test placement and shared helpers (`crate::test_support`): `docs/agents/WORKFLOW.md`, section Tests.
- Update docs in the same change: CLI -> `docs/cli.org`, config -> `docs/config.org`,
  parser/indexing -> the relevant file in `docs/`, README when claims go stale,
  `CHANGELOG.org` for user-visible changes.
- Every user-visible change raises the version in `Cargo.toml` and `Cargo.lock`: the minor
  version for additions and changes, the patch version for fixes only. Its `CHANGELOG.org`
  entries go under a heading `* X.Y.Z - YYYY-MM-DD` for that version.

## Parser validation

The parser is the project's own line lexer, structure scanner and inline scanner
(`docs/design/line-scanner.org`); Orgize was removed (#41). Emacs Org-mode
(`org-element-parse-buffer`) is the reference: match it, check tricky syntax with
`scripts/emacs-oracle.py`, and document any deliberate difference in
`docs/design/parser-risks.org` before choosing behavior. Never evaluate unsafe
Emacs Lisp, diary expressions or `.dir-locals.el` forms from project files.

## Agent skills

Skills live in `.claude/skills/`; `docs/agents/WORKFLOW.md` says when to use which.

- Issue tracker: GitHub issues in `hubisan/org-files-db`, see `docs/agents/issue-tracker.md`.
- Triage labels: see `docs/agents/triage-labels.md`.
- Domain docs: created lazily, see `docs/agents/domain.md`.

`CLAUDE.md` only imports this file; edit `AGENTS.md`.
