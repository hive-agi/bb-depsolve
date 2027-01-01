# bb-depsolve

<!-- hive-badges -->

[![Clojars Project](https://img.shields.io/clojars/v/io.github.hive-agi/bb-depsolve.svg)](https://clojars.org/io.github.hive-agi/bb-depsolve)
[![cljdoc](https://cljdoc.org/badge/io.github.hive-agi/bb-depsolve)](https://cljdoc.org/d/io.github.hive-agi/bb-depsolve/CURRENT)
[![release](https://github.com/hive-agi/bb-depsolve/actions/workflows/release.yml/badge.svg)](https://github.com/hive-agi/bb-depsolve/actions/workflows/release.yml)
[![License: MIT](https://img.shields.io/badge/License-MIT-blue.svg)](https://opensource.org/licenses/MIT)

<!-- /hive-badges -->

Monorepo dependency management for Clojure/Babashka workspaces.

Sync internal git deps, upgrade mvn versions, and visualize dependency drift — all from one CLI.

## Install

### Via bbin

```bash
bbin install io.github.hive-agi/bb-depsolve
```

bbin writes a launcher script that pins the coordinate it resolved at install
time, so a newer release is not picked up until you reinstall. To move to a
release (or off a broken one, e.g. v0.6.3, whose hive-dsl pin named the wrong
commit and failed at load with `hive-dsl.result.taxonomy` missing):

```bash
bbin ls                                    # which coordinate is installed
bbin uninstall bb-depsolve
bbin install io.github.hive-agi/bb-depsolve --git/tag vX.Y.Z
head -20 "$(command -v bb-depsolve)"       # the launcher now names vX.Y.Z
```

If the old launcher still runs, another `bb-depsolve` earlier on `PATH` is
shadowing it: `type -a bb-depsolve` lists them.

### As a workspace dependency

Add to your `bb.edn`:

```clojure
{:deps {io.github.hive-agi/bb-depsolve {:local/root "bb-depsolve"}}
 :tasks
 {sync {:task (exec 'bb-depsolve.cli.main/-main) :extra-args ["sync" "--org" "your-org"]}
  upgrade {:task (exec 'bb-depsolve.cli.main/-main) :extra-args ["upgrade"]}
  lint {:task (exec 'bb-depsolve.cli.main/-main) :extra-args ["lint"]}
  bump {:task (exec 'bb-depsolve.cli.main/-main) :extra-args ["bump"]}
  deps-report {:task (exec 'bb-depsolve.cli.main/-main) :extra-args ["report"]}}}
```

## Commands

### `sync` — Sync internal deps (git + mvn coords)

Finds all `io.github.{org}/*` deps across your workspace and updates them to the latest tag.
Handles both coordinate styles:

- `:git/tag` + `:git/sha` — tag and sha are updated together
- `:mvn/version` — version is updated to the latest tag (without the `v` prefix)

```bash
bb -m bb-depsolve.cli.main sync --root . --org hive-agi
bb -m bb-depsolve.cli.main sync --root . --org hive-agi --apply  # write changes
bb -m bb-depsolve.cli.main sync --root . --org hive-agi --apply --commit  # and commit exactly the files it changed, one commit per project
```

`--only <csv>` restricts the sync to the named libs, with the same parsing as
`upgrade --only`: comma separated, trimmed, qualified names (a bare `foo` stands
for `foo/foo`). Only those libs are resolved, reported, planned and written; every
other mismatch is left untouched, and the dry-run report lists only the named libs.
Without `--only` (or with a blank value) every internal lib is synced as before.
A value that names no lib (`--only ,`) is refused rather than widened to all libs,
and a named lib that no dep file pins as an internal lib is reported.

```bash
bb -m bb-depsolve.cli.main sync --root . --org hive-agi --only io.github.hive-agi/hive-schemas          # dry run, one lib
bb -m bb-depsolve.cli.main sync --root . --org hive-agi --only io.github.hive-agi/hive-schemas,io.github.hive-agi/hive-dsl --apply
```

`--commit` stages only the dep files the sync rewrote and commits them as
`chore(deps): sync <org> internal coords`; a neighbour's uncommitted edit to
some other `.edn` in the same project is left where it is. A row the plan holds
several times (the same lib pinned at several places in one file) prints once
with its count.

`sync` honours `depsolve-pins.edn` at the workspace root (see `pins`). A lib a pin
covers, in the project the pin names or in every project when it names none, is listed
as **HELD** with the recorded reason and never written, whether it is pinned by
`:mvn/version` or by `:git/tag`, and with `--only` too. Every other coordinate still moves:

```
1 pin(s) HELD, not applied:
  shop       deps.edn       io.github.acme/anvil      1.0.0 -> 1.2.0 (mvn via clojars)  pinned in depsolve-pins.edn: shop ships with anvil 1.0.0
```

A Maven version is resolved **per registry** (Clojars, Maven Central, and the private
registry the workspace declares), and every pin is chosen from the registries the
*pinning project itself* declares under `:mvn/repos`. A project with no private
registry only ever moves to what Clojars or Central serves; a newer version that exists
only privately is named on the row but never written:

```
  hive-mcp      io.github.hive-agi/hive-help   0.0.9 -> 0.1.0  (mvn via clojars)  hive-gitea has 0.1.1, not declared by this project
  hive-carto    io.github.hive-agi/hive-help   0.1.0 -> 0.1.1  (mvn via hive-gitea)
```

A pin no declared registry can serve at any version is held back and reported, and a
public lib whose private registry is ahead of the public one is reported as a registry
parity finding (see `parity`) with the forge sync that fixes it.

Only a registry that **answered** counts. A registry that did not (timeout, 5xx, or a
401 on the private one) is reported as unread, and every pin that depends on it is
held rather than moved: a blind read must never look like an absence. The `~/.m2`
cache is not consulted, since a stale cache standing in for a registry is exactly how a
plan full of downgrades gets written. For the same reason `--apply` refuses a plan in
which any row moves a pin down, unless `--allow-downgrade` names that rollback as
deliberate (for instance a public project pinned past what Clojars has).

### `parity` — Public libs whose private registry is ahead

Public consumers hold no credentials for the private registry, so a public lib
(`version.edn` `:publish :clojars`) must have its newest version on Clojars. When the
private registry is ahead, the repo was pushed to the private forge but not to GitHub,
whose release CI publishes to Clojars. `parity` finds those libs and names the push:

```bash
bb-depsolve parity --root . --org hive-agi
bb-depsolve parity --root . --org hive-agi --no-fail   # report without exiting 1
```

```
Registry parity: 1 finding(s)
  io.github.hive-agi/hive-help             clojars 0.1.0  <  hive-gitea 0.1.1
      public consumers cannot fetch 0.1.1. Sync the forges: push the private state to GitHub so its release CI publishes it publicly:
        git -C hive-help push origin HEAD:main
```

A lib is public when its `version.edn` says `:publish :clojars` **or** its checkout has a
github.com remote: the publish target follows the hosting, so a GitHub-hosted repo that
declares `:publish :none` is still flagged, with a note to fix the declaration.

Two further kinds are reported without failing the run: a lib declared private
(`:publish :gitea`) that a public registry lists, and a lib declared `:publish :none`
that any registry lists. Both mean the declared target and the artifacts disagree.
A registry that did not answer yields an `unread` finding, which fails the run too:
parity cannot be certified from a blind read.

### `upgrade` — Upgrade mvn dependencies

Checks Clojars, Maven Central and the private registry for newer versions of all
`:mvn/version` deps. Each candidate is projected through the **consuming** dep
file's own `:mvn/repos` (the same projection `sync` pins with), so a project is
never moved to a version its registries cannot serve, and a row that would move a
pin DOWN is held rather than written.

```bash
bb -m bb-depsolve.cli.main upgrade --root .
bb -m bb-depsolve.cli.main upgrade --root . --apply                       # interactive selection
bb -m bb-depsolve.cli.main upgrade --root . --apply --all                 # apply everything listed
bb -m bb-depsolve.cli.main upgrade --root . --apply --only cheshire/cheshire,org.apache.tika/tika-core
bb -m bb-depsolve.cli.main upgrade --root . --exclude org.apache.tika/tika-core
bb -m bb-depsolve.cli.main upgrade --root . --allow-major                 # release held majors
bb -m bb-depsolve.cli.main upgrade --root . --pre-release                 # include alpha/beta/rc
```

Held by default, and listed with their reason:

- **major / pre-1.0 minor jumps** (`3.3.2 -> 4.0.0`, `0.2.x -> 0.4.x`), released by `--allow-major`;
- **downgrades**: a pin the consumer's registries cannot match at its current version;
- **versions only a registry the project does not declare holds**, named with that registry.

Internal `io.github.<org>/*` libs (`--org`, default `hive-agi`) are left to `sync`,
which resolves them per coordinate kind.

`--apply` without a TTY **refuses to write** unless `--all` or `--only <csv>` names
the selection: an agent shell has no interactive picker, and "no selection" must
not mean "everything".

A check never claims "up to date" for a comparison it did not make, and its
exit code says which:

| exit | meaning |
|---|---|
| `0` | every library was resolved and none has an applicable upgrade |
| `1` | `--apply` refused to write (no TTY and no selection) |
| `2` | the result is UNKNOWN: a library no registry could resolve, or `--only` named a library no scanned manifest declares |

An unresolved library is listed with the **registries tried**, and when every
manifest pinning it declares no `:mvn/repos` and its group is the private
registry's, the likely cause is named. An `--only` that matched nothing says
so by name (`<lib>: not found in N manifests under <root> at depth D`). Neither
prints the up-to-date line. A dry run whose result is unknown exits 2; an
`--apply` that did its work is not failed by a library nobody could resolve —
the warning still says the result is unknown for it.


### `pins` — Deps the workspace holds back, and why

`--exclude` lasts exactly as long as the command line it was typed on. The next
`upgrade --all` offers the lib again, and nothing records why it was skipped the
first time. A pin is that decision written down, in `depsolve-pins.edn` at the
workspace root:

```clojure
{:pins
 [{:lib     org.clojure/core.cache
   :version "1.2.263"
   :project "hive-cache"
   :since   "2026-09-20"
   :reason  "single-flight test fails 1 run in 5 above this"}]}
```

`:lib` is the only required key, and a bare `foo` names `foo/foo`. `:project`
scopes a pin to one project and beats a workspace-wide pin for the same lib.
`:version` records where the pin is held.

`upgrade` and `sync` then report the lib as **held**, carrying the reason, rather than
dropping it from the report the way `--exclude` does:

```
  org.clojure/core.cache   1.2.263 -> 1.2.999  pinned in depsolve-pins.edn: single-flight test fails 1 run in 5 above this  (hive-cache)
```

That difference is the point. An excluded lib is invisible, so nobody can see it
is being skipped or ask whether the reason still holds; a held one is on the
report every run, with its reason attached.

`pins` lists them and audits each against what the dep files actually declare:

```bash
bb-depsolve pins --root .
bb-depsolve pins --root . --project hive-cache
bb-depsolve pins --root . --no-fail   # report staleness without exiting 1
```

A pin is `held` when the dep sits where the pin says, `drifted` when the file
moved underneath it, and `unused` when no dep file declares the lib at all. The
last two mean the pins file has gone stale and exit 1, since a pin nobody checks
is how a temporary hold becomes permanent. A pin with no `:version` forbids
movement without asserting a place, so it can never drift.

Run `pins` as a gate after a `sync` or `upgrade` wave, before anything is
pushed: it exits 1 when a pin drifted, whoever moved it. The audit reads
`:mvn/version` coordinates only, so a lib pinned by `:git/tag` shows as `unused`.

### `depsolve-skip.edn` — Directories no scan touches

A vendored upstream clone, a scratch copy or a read-only mirror living in the
workspace is not the workspace's to change. Sweeping one writes commits nobody
can publish, and every `push-all` afterwards fails on the same directory.
`depsolve-skip.edn` at the workspace root excludes it from every command:

```clojure
{:skip
 [{:dir    "clojure-lsp"
   :reason "vendored upstream; origin is github.com/clojure-lsp/clojure-lsp, no push rights"}]}
```

A bare string works when no reason is offered. The list is **unioned** with
`--skip-dirs`, so neither silently loses to the other, and it is honoured by
everything that scans — `sync`, `upgrade`, `lint`, `audit`, `graph`, `report`,
`bump`, `lock` and `push-all` — because they all discover through the same two
functions.

`--root` pointing *at* a listed directory still scans it: naming a root is an
explicit instruction, which outranks a list whose job is to bound a sweep.

### `lint` — Detect dep anti-patterns

Finds `:local/root` deps that should be converted to `:git/tag` or `:mvn/version` before publishing. Optionally auto-fixes by splitting into a `local.deps.edn` overlay.

```bash
bb-depsolve lint --root .
bb-depsolve lint --root . --fix  # auto-split :local/root into local.deps.edn
```

### `bump` — Bump VERSION, tag, push

Reads a project's `VERSION` file, increments the version, commits, tags, and pushes. Designed for pre-1.0 semver conventions.

Without `--apply` the command is a **dry run**: it prints the planned bump and touches nothing. Tagging and pushing mint a release, so they only happen when you ask for them.

```bash
bb-depsolve bump                          # dry run: 0.2.1 -> 0.2.2 (patch)
bb-depsolve bump --apply                  # patch:  0.2.1 -> 0.2.2, tag + push
bb-depsolve bump --minor --apply          # minor:  0.2.1 -> 0.3.0
bb-depsolve bump --stable --apply         # major:  0.2.1 -> 1.0.0
bb-depsolve bump --apply --sync --org hive-agi    # bump + update downstream deps
```

| Flag | Effect | Example |
|------|--------|---------|
| _(default)_ | Bump patch | `0.2.1` → `0.2.2` |
| `--minor` | Bump minor, zero patch | `0.2.1` → `0.3.0` |
| `--major` | Bump major, zero rest | `0.2.1` → `1.0.0` |
| `--stable` | Bump major, zero rest — the 1.0.0 promotion | `0.2.1` → `1.0.0` |
| `--apply` | Write VERSION, commit, tag, push (default: dry run) | |
| `--sync --org <name>` | After bump, run `sync --apply` on workspace | |
| `--release-pr` | After the push, open a `gh` PR into the default branch when the release landed on another branch | |

### `report` — Dependency matrix

Shows which libraries are shared across projects and highlights version drift.

```bash
bb-depsolve report --root .
```

### `graph` — Internal dependency DAG in release order

Builds the graph of which workspace projects depend on which, and partitions it into
release levels: every project at level *n* has all of its dependencies at levels below *n*.
Reports dependency cycles, projects blocked behind them, and internal coordinates pinned by
a bare `:git/sha` (which carry no comparable version).

Only top-level `:deps` constrain ordering — a coordinate that appears solely under an alias
or a `bb.edn` task is still tracked for rewriting, but does not force a release order.

```bash
bb-depsolve graph --root . --org hive-agi
bb-depsolve graph --root . --org hive-agi --format dot | dot -Tsvg -o deps.svg
bb-depsolve graph --root . --org hive-agi --format edn
```

### `impact` — Blast radius of one release

Answers "if I release X, what else has to go out?" — direct consumers, the full transitive
closure, and the wave order they must be released in.

```bash
bb-depsolve impact --lib hive-weave --root . --org hive-agi
```

### `cascade` — Plan a transitive release

The whole point: releasing `hive-weave` means its consumers must re-pin it and be released
too, then *their* consumers, and so on. `cascade` computes that as an ordered plan.

Seeds come from `--from`; without it, every project holding unpublished commits seeds the
cascade. Each wave lists the version each project moves to, the pins it must rewrite, and
the artifacts to wait for before the next wave starts.

```bash
bb-depsolve cascade --from hive-weave --root . --org hive-agi
bb-depsolve cascade --root . --org hive-agi              # auto-detect seeds
bb-depsolve cascade --from hive-weave --org hive-agi --no-wait
bb-depsolve cascade --from hive-weave --org hive-agi --format edn
```

Both release models are handled: **pinned** projects (a tracked `VERSION` file) get an
explicit bump, while **rolling** projects (version derived as `0.{minor}.{commit-count}`)
are released by the push itself, so no bump is planned for them.

When a project's `VERSION` file is behind versions its consumers already pin, the plan says
so and advances from the higher one rather than planning a downgrade.

Planning is the default and writes nothing. `--apply` executes the plan: each wave is
released, awaited, and only then does the next wave re-pin it.

```bash
bb-depsolve cascade --from hive-weave --org hive-agi --apply
```

#### Resuming an interrupted cascade

A cascade is not atomic — by the time a later wave fails, earlier waves are already
tagged and pushed. Execution therefore checkpoints the run to
`.bb-depsolve/cascade-run.edn` after every wave.

Re-running `--apply` picks the checkpoint up, skips every project it records as
released, and continues from the first unreleased step. Already-published versions
still feed the pin rewriting, so consumers re-pin against what actually shipped
rather than what was planned. A run that completes clears the checkpoint; a corrupt
one is ignored rather than aborting the run.

#### Release PR body template (library)

`bb-depsolve.release.pr/open-release-pr!` generates a body when no non-blank
`:body` is supplied: the VERSION change from the base branch, deduplicated commit
subjects (up to two per conventional-commit group), applied internal dependency
pin changes from the cascade checkpoint, and a test-plan placeholder. Customize
that placeholder in the workspace root's `.bb-depsolve.edn`:

```clojure
{:pr-template {:test-plan "- [ ] Run the release smoke test.\n- [ ] Verify published artifacts."}}
```

The wrapper accepts `:root` (defaults to the repository directory), plus optional
`:git-log`, `:version`, `:previous-version`, `:pr-template` and `:checkpoint` facts.
A caller completing a cascade should pass its in-memory `:checkpoint` before the
saved checkpoint is cleared. Explicit `:body` text takes precedence and is passed
through unchanged. The pure renderer lives in `bb-depsolve.release.pr-body`.

#### Opening release pull requests

`--release-pr` opens a pull request into the default branch for every release that
landed on another branch (a `minor-release` branch, say), with the generated body:

```bash
bb-depsolve cascade --from hive-weave --org hive-agi --apply --release-pr
bb-depsolve bump --minor --apply --release-pr
```

A cascade opens them once it completes, one per released project, passing the
in-memory run as the sync-ripple source; `bump` opens one after its tag is pushed.
A project released on its default branch gets none. A missing or unauthenticated
`gh`, or a remote that is not GitHub (gitea), is reported as a warning and the run
carries on: the release is already pushed, and the PR can be opened by hand.

#### Waiting between waves

A wave's consumers cannot re-pin a dependency until that dependency's artifact is
actually resolvable, so every wave carries an await directive. The plan records it;
the executor performs it.

Waiting is visible. Each poll reports every lib in the wave and what it is waiting
for — an exact version for a pinned release, "anything newer" for a rolling one:

```
waiting on 2 of 3 artifact(s) — 34s elapsed
  ✔ io.github.hive-agi/hive-weave    published
  … io.github.hive-agi/hive-dsl      waiting = 0.5.9
  … io.github.hive-agi/hive-system   waiting > 0.2.11
```

On a terminal the block is redrawn in place; through a pipe each state change prints
one line. Polling backs off from 2s to a 15s ceiling, bounded by `--await-timeout`.

An artifact counts as published only when every consumer the plan re-pins in a later
wave can fetch it: a consumer pinning by tag needs the tag, a consumer pinning by
`:mvn/version` needs the artifact on a registry its own `:mvn/repos` reach. A version
that exists only on the private registry does not release a wave whose consumers are
public projects.

`--no-wait` sets the plan's await mode to skip. A timeout is a loud failure naming
every lib that never published — never a silent continue:

```
await timed out after 900s (limit 900s)
  never published: io.github.hive-agi/hive-dsl
  re-run with --no-wait to plan past it.
```

Versions are resolved across GitHub tags, Clojars, Maven Central and the private Maven
registry the workspace declares (a `:mvn/repos` entry whose id has credentials in
`~/.m2/settings.xml`; `MAVEN_URL` + `MAVEN_USERNAME` + `MAVEN_TOKEN` override it).

#### What an interrupted cascade reports

Execution never discards what it finished. A failed run reports every wave that
completed, the outcome of every step (`released` / `sync-failed` / `release-failed`),
and the versions already published, so the remaining work is visible rather than
reconstructed by hand — and re-running `--apply` resumes from it.

Execution refuses to start on a plan carrying dependency cycles or unknown seeds
unless forced.

## Options

| Flag | Default | Description |
|------|---------|-------------|
| `--root <dir>` | `.` | Workspace root directory |
| `--org <name>` | — | GitHub org for internal deps (required for `sync`) |
| `--skip-dirs <csv>` | `vendor,node_modules,.git,target,.cpcache,.lsp` | Directories to skip |
| `--depth <n>` | `1` | How deep to scan for dep files |
| `--apply` | `false` | Write changes (default: dry-run) |
| `--fix` | `false` | Auto-fix lint issues (split `:local/root` into `local.deps.edn`) |
| `--pre-release` | `false` | Include pre-release versions in `upgrade` |
| `--only <csv>` | (none) | `upgrade` or `sync` only these libs (qualified names) |
| `--exclude <csv>` | (none) | Never `upgrade` these libs |
| `--allow-major` | `false` | Release the majors and pre-1.0 minor jumps `upgrade` holds |
| `--all` | `false` | Apply every listed `upgrade` without an interactive pick |
| `--allow-downgrade` | `false` | Let `sync --apply` write rows that move a pin down |
| `--major` | `false` | Bump major version |
| `--minor` | `false` | Bump minor version |
| `--stable` | `false` | Bump major version (the 1.0 promotion) |
| `--sync` | `false` | After `bump`, run sync on workspace |
| `--from <csv>` | — | Seed projects for `cascade` (default: everything unpublished) |
| `--lib <name>` | — | Target project for `impact` |
| `--format <fmt>` | `text` | Output format: `text`, `edn`, or `dot` (`graph` only) |
| `--no-wait` | `false` | Plan without waiting for each wave's artifacts to publish |
| `--await-timeout <ms>` | `900000` | Per-wave ceiling for waiting on published artifacts |
| `--force` | `false` | Execute a cascade despite cycles or unknown seeds |
| `--release-pr` | `false` | After `cascade --apply` or `bump --apply` pushes, open a release PR for each release off the default branch |

## TUI

When running in an interactive terminal with [gum](https://github.com/charmbracelet/gum) available, `upgrade --apply` shows an interactive multi-select for choosing which deps to upgrade. Without a TTY there is no picker, so `--apply` refuses to write unless `--all` or `--only <csv>` names the selection.

## License

Copyright (c) 2024-2026 hive-agi contributors

EPL-2.0 — see [LICENSE](LICENSE).
