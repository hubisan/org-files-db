# Agent workflow

## Flow

Prefer the most downstream existing artifact: `ticket > spec > conversation`. Do not repeat
discovery that the ticket already settles. Use `to-spec` and `to-tickets` only when the work
has no adequate ticket.

For one ticket:

1. **Plan** with `planner` when the ticket leaves implementation choices open.
2. **Implement** with `implementer`; it runs the focused tests. Spawn `tester` when a failing
   check needs narrowing outside the implementer.
3. **Review** behavior-changing code with `reviewer`. For docs-only, config-only and
   mechanical diffs the coordinator reviews the diff itself.
4. **Correct** at most once (see Correction budget).
5. **Check** with `make ci`.
6. **Commit and open a PR** (see Commits and completion).

The main session is the coordinator: it owns integration, Git and PRs. It runs independent
tickets in parallel, with one implementer per ticket and separate file ownership.

## Roles and model profiles

| Role          | Does                                   | Business (default) | Economy       |
| ------------- | -------------------------------------- | ------------------ | ------------- |
| `planner`     | Turns a ticket into a brief            | Opus high          | Sonnet medium |
| `implementer` | Implements one brief, focused tests    | Sonnet high        | Sonnet low    |
| `reviewer`    | Reviews one diff independently         | Opus high          | Sonnet medium |
| `tester`      | Runs and narrows checks (optional)     | Sonnet medium      | Sonnet low    |

- **Business** is set in the frontmatter of `.claude/agents/<role>.md`. Spawn roles without
  model or effort overrides.
- **Economy** applies from the user's "Model Economy" until "Model Business" or the end of
  the session: on every spawn, pass the Economy column's values as the Agent tool's `model`
  and `effort` parameters. For security, data-write, migration, concurrency or architecture
  tickets, spawn `planner` and `reviewer` with the Business values instead.
- Name the active profile once in the final report.

## Skills

Invoke a matching skill through the Skill tool.

| Situation                                                       | Skill                                    |
| --------------------------------------------------------------- | ---------------------------------------- |
| Review of a ticket with behavior-changing code                  | `code-review` (`reviewer`, before commit) |
| Implementing a ticket with behavior change                      | `tdd` (`implementer`)                    |
| Hard bug, flaky or unexplained failure                          | `diagnosing-bugs`                        |
| A term or durable decision is being settled (glossary, ADR)     | `domain-modeling`                        |
| Turning a settled conversation into a spec and tickets          | `to-spec`, then `to-tickets`             |
| Editing `AGENTS.md`, agent docs, agent roles or skills          | `writing-for-agents`                     |

`code-review` fixed point: the commit before the ticket's first commit, or `HEAD` plus the
working tree before committing. Spec source: the ticket. Standards source: `AGENTS.md`.

When a skill and this repository disagree, `AGENTS.md`, this workflow and the ticket win.

## Correction budget

The initial implementation, including its own red/green fixes, does not count. At most
**one** correction cycle follows the first review.

A finding is **substantial** when an acceptance criterion is missing or wrong, a repository
rule is violated, behavior is incorrect, or a test is missing for changed behavior. Naming
and style judgement calls are minor: report them, and fix them only inside a correction
that already happens.

1. The first review finds a substantial issue: the coordinator updates the brief (through
   `planner` when the ticket was planned) and `implementer` makes one focused correction.
2. The second review still finds a substantial issue: stop and ask the user.

Also stop and ask when a failure exposes a wrong architectural assumption, a material scope
change, a needed schema or dependency change, or the same structural failure repeating.
Final `make ci` fmt and clippy fixes are not a correction cycle; a failing test that needs a
code change is.

## Testing and context budget

- The implementer runs the narrowest relevant tests while working; the coordinator runs
  `make ci` once at the end of the ticket.
- Keep command output compact; read detailed logs only when a step fails.
- Parallel implementers each use their own `CARGO_TARGET_DIR` with `CARGO_INCREMENTAL=0`
  and delete it when their ticket ends; run at most three at once. Each target directory
  takes several GB, and a full disk breaks the linker.
- Focused runs: `cargo test --lib <filter>` for unit tests, `cargo test --test <name>` for an
  integration test.
- Briefs name the exact files and sections, so the implementer loads only those.

## Tests

- Edge cases live in the tests of the unit that owns them (parser, tag, query, config and
  so on), not in indexer or CLI tests.
- Indexer and CLI tests keep one or two end-to-end smoke tests per feature plus contract
  and exit-code checks. A lower-layer test stays at its layer.
- Prefer table-driven tests to several near-identical test functions.
- Parser output is checked by snapshots: each `tests/data/parser/**/fixture.org` has a
  `snapshot.json` (serialized `ParsedOrgDocument`, byte offsets included) compared by
  `tests/parser_snapshots.rs`. Add a fixture instead of field-by-field assertions. After an
  intended parser change run `UPDATE_SNAPSHOTS=1 cargo test --test parser_snapshots`, review
  the snapshot diff, bump `PARSER_INDEXER_CONTRACT_VERSION` and update
  `tests/data/parser/CONTRACT` (the guard hashes the snapshots). Keep targeted tests only
  for specific Emacs behavior a snapshot does not document.
- Unit tests use the shared helpers in `crate::test_support` (`TestDir`, `write_file`);
  extend that module instead of defining a local copy. Integration tests in `tests/`
  cannot reach it and keep their own helpers.

## Commits and completion

- One commit per completed ticket after review and `make ci` (branch and commit rules:
  `AGENTS.md`). The PR body says `Closes #<issue>`.
- Before declaring a ticket complete: review the diff against the ticket, run `make ci`,
  update docs and `CHANGELOG.org` as `AGENTS.md` requires, and report what was implemented,
  what was tested and what remains untested.
