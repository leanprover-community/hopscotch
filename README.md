# `hopscotch`
`hopscotch` is an interactive validation tool meant to test downstream Lean 4 projects against a range of dependency commits. It is designed to be run by hand, one session at a time: it hops through a sequence of versions and stops when landing on a failing one — just like tossing a stone and having to pick it up before you can continue. You fix the issue, then resume hopping onward. Each project directory holds at most one active session; to test a different range you clear the state and start a new one.

The primary use case is checking whether a downstream project (one that depends on mathlib) still builds across a range of mathlib commits, and finding exactly which commit introduced a regression.

## Exit codes

| Code | Meaning |
|------|---------|
| `0` | Session completed with no failures (all commits/toolchains passed). |
| `1` | A failure boundary was found (the tool ran correctly; the downstream failed). |
| `2` | An unexpected error in the tool itself (bad arguments, network error, corrupt state, etc.). |

## Getting a binary

Pre-built binaries for Linux (x86_64), macOS (x86_64 and arm64), and Windows (x86_64) are attached to each [GitHub release](https://github.com/leanprover-community/hopscotch/releases/latest). Download the one for your platform and place it somewhere on your `PATH`.

## Building from source

To build from source, run the following from the repo root:

```bash
lake build hopscotch
```

The binary will be located at `.lake/build/bin/hopscotch`. You can add it to your `PATH` or invoke it directly.

## Modes

`hopscotch` has four subcommands:

- **`dep`** — test a range of dependency commits against the downstream project.
- **`toolchain`** — test a list of Lean toolchain strings against the downstream project.
- **`fix`** — apply, inspect, or undo the [automated fixes](#automated-fix-proposals-and-deprecation-advisories) a `dep` run proposed.
- **`clean`** — delete the session state for a project, so a new session can be started.

Within each subcommand, two execution strategies are available, selected with `--scan-mode [linear|bisect]`:

### Bisect (default)

Binary-searches a commit list to find the exact first failing commit. Useful when the commit range is large and you just want to identify the breaking commit quickly.

Bisect validates that the last commit in the range actually fails before starting, but does **not** verify the first commit (it is assumed to be good — typically the currently-pinned rev). The search narrows until `knownGoodIndex` and `knownBadIndex` are adjacent — the commit at `knownBadIndex` is reported as the first failure. If the good endpoint was never actually probed during the search, the summary notes this.

For Mathlib, pass `--prefer-cached` to check for published Lake mappings at the
midpoint and within a configurable radius on either side. The default radius is five.
Candidates stay in the middle half of the interval.
Hopscotch uses the nearest cache hit and falls back to the midpoint if none is available.
Hopscotch runs cache commands separately after a successful `lake update`.
It loads the Lake mappings on a hit and tries the legacy cache on a miss or a
failed fetch. If both caches fail, the build still runs.
`MATHLIB_NO_CACHE_ON_UPDATE=1` skips both checks and fetches.
Downstream builds determine the verdict at each
probe, and the search ends with adjacent commits in the original list.
`hopscotch continue` retains the cache options and resumes the saved probe.

For a mirror, set `--lake-revision-endpoint` to its revision base URL. The
option controls the availability checks. Configure Lake's `mathlib-lakecache`
service with the mirror's revision and artifact endpoints through `LAKE_CONFIG`
so the builds also read from the mirror.

If the last commit passes during validation — meaning the entire range is good and there is no culprit — bisect exits with an error and suggests using `--keep-last-good`. With that flag, hopscotch instead treats the run as an all-pass result (exit code `0`, summary says "no culprit found") and leaves the lakefile pinned to the last commit.

### Linear (`--scan-mode linear`)

Steps linearly through the commit list from oldest to newest. Stops at the first failure. Best for:

- Checking whether a dependency update is safe at all (namely, the list can have a single item)
- Walking forward through known-good commits until the project breaks
- Resuming and fixing issues step by step

## The `dep` subcommand in detail

```
hopscotch dep <dependency-name> [OPTIONS]
```

For each commit in the list, `hopscotch` runs two phases:

- **Bump**:
  - rewrites the `rev` field (or `@ "rev"` annotation) for `<dependency-name>` in the downstream's lakefile to the target commit. Both `lakefile.toml` and `lakefile.lean` are supported; when both exist, `lakefile.lean` takes precedence (matching Lake's own resolution order).
  - then runs `lake update <dependency-name>` to fetch it and update `lake-manifest.json`.
- **Build**: runs `lake build` to verify the downstream compiles against the bumped dependency.

Both phases are recorded separately in the persisted state and in the log files, so a failure at the bump phase (e.g. a network error or a broken `lake update`) is distinguishable from a failure at the build phase (a compile error in the downstream).

If any step fails, `hopscotch` stops, records the failure, and exits with code `1` (see exit codes above).

### Options

| Flag | Description |
|------|-------------|
| `--scan-mode [linear\|bisect]` | Select the scan strategy. `bisect` (default) binary-searches the range; `linear` steps through from oldest to newest. |
| `--prefer-cached` | In a Mathlib bisect, use Lake mappings to choose a nearby cached probe. JSON config field `preferCached`. |
| `--lake-revision-endpoint URL` | Base URL for mapping checks. Defaults to `https://lakecache.mathlib.org/revisions`. JSON config field `lakeRevisionEndpoint`. |
| `--cache-search-radius N` | Maximum distance from the midpoint, in commits. Defaults to five. Set zero to check only the midpoint. JSON config field `cacheSearchRadius`. |
| `--from REF` | First commit to test (exclusive — this commit itself is not tested). Defaults to the SHA in `lake-manifest.json`, falling back to the `rev` field in the lakefile. |
| `--to REF` | Last commit to test (inclusive). Defaults to the tip of the default branch (`main` or `master`). |
| `--commits-file PATH` | Load commit list from a file (one SHA per line) instead of fetching from GitHub. Mutually exclusive with `--to`. |
| `--git-url URL` | Override the git URL for the dependency (default: read from the lakefile's `require` block, or looked up via [Reservoir](https://reservoir.lean-lang.org) for Reservoir-style dependencies). |
| `--project-dir DIR` | Path to the downstream project (default: current directory). |
| `--quiet` | Suppress lake command output. |
| `--allow-dirty-workspace` | Skip git-cleanliness checks (both the linear-mode resume check and the bisect session-start check). |
| `--keep-last-good` | After the search completes, leave the lakefile pinned to the last *passing* commit instead of the first *failing* one (see [End-state behavior](#end-state-behavior) below). |
| `--no-auto-fix` | Disable [automated-fix detection](#automated-fix-proposals-and-deprecation-advisories) at the run's conclusion. |
| `--config-file PATH` | Load options from a JSON config file. CLI flags take precedence. |

`--from` or `--git-url` can be passed without `--to`; in that case `--to` defaults to the tip of the default branch.

### Config file

Options can be stored in a JSON file and passed with `--config-file`:

```json
{
  "fromRef": "abc123def456",
  "gitUrl": "https://github.com/leanprover-community/mathlib4",
  "projectDir": "/path/to/my-project",
  "allowDirtyWorkspace": false
}
```

CLI flags override config file values.

### End-state behavior

When `hopscotch` finds a failure boundary, it leaves the downstream's lakefile (and `lean-toolchain` for the `toolchain` subcommand) pinned to the **first failing commit**, regardless of whether `linear` or `bisect` mode was used. The rationale: you almost always want to reproduce the failure immediately — run `lake build` as soon as `hopscotch` exits and you are looking at the exact error.

Bisect mode requires this explicit restore step because it jumps around during the binary search and the last probe it runs is not necessarily the culprit commit. Linear mode finishes naturally at the failing commit, but also applies the restore for consistency.

Pass `--keep-last-good` to pin to the **last passing commit** instead — useful when you want the project in a buildable state after the search (for example, to run the test suite or inspect the working build before tackling the fix). If the very first commit in the range fails, there is no known-good commit to restore to, so `--keep-last-good` has no effect in that case.

`--keep-last-good` also changes bisect's behavior when the bad endpoint passes during initial validation (i.e. the entire range turns out to be good): instead of aborting with an error, hopscotch records the run as `fullySuccessful` (with no culprit) and exits with code `0`. Without the flag, an error is raised with a hint to add `--keep-last-good`.

### Git check and `--allow-dirty-workspace`

When you resume after a failure, `hopscotch` does something important: once the previously-failing commit now passes, **before advancing to the next commit** it checks whether the project's working tree is clean (`git status --porcelain`).

The rationale is straightforward. When you fix a build error after a failure, that fix lives in your project's source files. As soon as `hopscotch` bumps to the next dependency commit it overwrites the lakefile and runs `lake update`, but it does not touch your source files — so the fix survives. However, if you forget to commit the fix, it remains as an uncommitted change sitting in your working tree alongside a dependency that has now moved on. The git check is added as a guardrail to ensures your fix is properly recorded before the session advances. This keeps the git history clear, with focused fixes associated with particular regressions in the dependency.

If the tree is dirty at that point, `hopscotch` blocks advancement and exits with a `gitCheck` failure:

```
Resume blocked: commit the fix for c3d4e5f6 or rerun with --allow-dirty-workspace
```

The correct response is to commit your changes and then rerun the same command. `hopscotch` will see the clean tree, advance past the fixed commit, and continue.

If git is not available in the project directory (e.g. it is not a git repo), the check is skipped with a warning rather than blocking the run.

**`--allow-dirty-workspace`** bypasses the linear-mode resume check entirely. Use this when you have deliberately left changes uncommitted — for example, you are iterating on a fix and want to test it against several consecutive commits before committing.

Bisect mode has its own git check, run once at session start (including on resume). The concern there is slightly different: bisect restores `lean-toolchain` before each probe but does not restore source files, so uncommitted changes persist invisibly across every probe in the search and can silently skew every result. If the tree is dirty at the start of a bisect run, `hopscotch` refuses to proceed:

```
bisect requires a clean working tree; commit or stash your changes first, or pass --allow-dirty-workspace
```

Pass `--allow-dirty-workspace` to override this too, if you know what you are doing.

### Persistent state and sessions

`hopscotch` is designed for local, interactive use: you run it, it stops on a failure, you fix things, and you run it again. To support this, all run state is written to `.lake/hopscotch/` inside the project directory after every significant step:

- `state.json` — restartable state (committed index, current stage, bisect window, etc.)
- `summary.md` — human-readable outcome
- `results.json` — structured, versioned counterpart of `summary.md` for automation (schema: [docs/results.schema.json](docs/results.schema.json)); this is also what `hopscotch fix` reads
- `logs/` — per-step build logs; names encode the step counter and list position (e.g. `3-abc12345-build.log` in linear mode, `1-23-abc12345-build.log` in bisect mode)
- `logs/culprit/` — copy of the log(s) for the **culprit commit**: the first commit in the tested range that caused a build failure. This folder is created when a failure is found and removed automatically in linear mode when the culprit commit passes on the next resume (i.e. after you fix the issue). It lets you find the relevant log immediately without reading the summary.

If `hopscotch` is interrupted at any point, rerunning the same command resumes from exactly where it left off without repeating completed steps.

Each project directory holds **one active session at a time**. Once a session has `fullySuccessful` or `stopped`, `hopscotch` will not start a new run — it will just report the existing result. To test a different commit range, or to re-run from scratch, clear the session state with:

```bash
hopscotch clean --project-dir MyProject
```

## Step-by-step example: updating a mathlib downstream

Suppose you maintain `MyProject`, a Lean 4 project that depends on mathlib. mathlib has released a batch of new commits and you want to find the exact commit where your project breaks. Because mathlib moves fast — dozens of commits a day — you almost always want bisect: it identifies the first bad commit with roughly log₂(N) probes instead of N.

### 1. Navigate to your project

```bash
cd MyProject
```

Your lakefile can be either `lakefile.toml` or `lakefile.lean`; `hopscotch` handles both. The currently-pinned rev is what `--from` will default to:

```
$ cat lakefile.toml | grep -A3 mathlib
[[require]]
name = "mathlib"
git = "https://github.com/leanprover-community/mathlib4"
rev = "a1b2c3d4"   # hopscotch will use this as --from by default
```

### 2. Run bisect to find the breaking commit

Bisect is the default — no `--scan-mode` flag needed. `--from` defaults to the rev in `lake-manifest.json` (falling back to the lakefile's `rev` field), so you can omit it:

```bash
hopscotch dep mathlib --to v4.29.0
```

`hopscotch` fetches the commit range from GitHub (set `GITHUB_TOKEN` to avoid rate limits), validates that the last commit in the range actually fails, then binary-searches.

```
[2026-03-31T12:00:00Z] Validating last commit e5f6a7b8 (47/47) — must fail to proceed
[2026-03-31T12:00:01Z] Running lake update mathlib
[2026-03-31T12:01:30Z] Finished lake update mathlib (log file: .lake/hopscotch/logs/0-46-e5f6a7b8cd90-bump.log)
[2026-03-31T12:01:30Z] Running lake build
[2026-03-31T12:05:00Z] Finished lake build (log file: .lake/hopscotch/logs/0-46-e5f6a7b8cd90-build.log)   ← fails ✓
[2026-03-31T12:05:00Z] Probing commit 6c7d8e9f (24/47)
[2026-03-31T12:05:01Z] Running lake update mathlib
…
[2026-03-31T12:10:00Z] Finished lake build (log file: .lake/hopscotch/logs/1-23-6c7d8e9fab12-build.log)   ← passes
[2026-03-31T12:10:00Z] Probing commit d1e2f3a4 (36/47)
…
[2026-03-31T12:15:00Z] Finished lake build (log file: …)   ← fails
[2026-03-31T12:15:00Z] Probing commit 7b8c9d0e (30/47)
…
[2026-03-31T12:20:00Z] Finished lake build (log file: …)   ← passes
[2026-03-31T12:20:00Z] Probing commit 4f5a6b7c (33/47)
…
[2026-03-31T12:25:00Z] Finished lake build (log file: …)   ← fails
[2026-03-31T12:25:00Z] Probing commit 9e0f1a2b (32/47)
…
[2026-03-31T12:30:00Z] Finished lake build (log file: …)   ← passes
[2026-03-31T12:30:00Z] knownGood (32) and knownBad (33) are adjacent — boundary found.
```

Six probes instead of 47.

### 3. Examine the failure boundary

The summary records the exact boundary:

```bash
cat .lake/hopscotch/summary.md
# Bisect result
Last known good: 9e0f1a2b (32/47)
First known bad: 4f5a6b7c (33/47)
```

The build log for the culprit commit is copied to `logs/culprit/` for easy access:

```bash
ls .lake/hopscotch/logs/culprit/
# 4-32-4f5a6b7cab12-build.log

cat .lake/hopscotch/logs/culprit/4-32-4f5a6b7cab12-build.log
# Foo.lean:12:5: error: unknown identifier 'Mathlib.SomeRenamedLemma'
```

### 4. Fix the issue in your project

Edit `Foo.lean` to use the updated API. With the lakefile still pinned to `4f5a6b7c` from the last probe, verify the fix locally:

```bash
lake build
```

### 5. Commit and start a fresh session

Bisect's goal is identification, not incremental repair — once it finds the boundary the session is complete. Commit your fix, clear the state, and run again to check whether the rest of the range is clean:

```bash
git add -p && git commit -m "fix: update to renamed Mathlib.SomeRenamedLemma"
hopscotch clean

hopscotch dep mathlib --to v4.29.0
```

If there is only one regression in the range this second run will complete with all commits passing. If there are multiple regressions, bisect will find the next boundary and you repeat.

### Aside: Linear mode for incremental iteration

`--scan-mode linear` steps through commits oldest-to-newest and stops at the first failure. It is useful when:

- you are testing a single commit (`--to <candidate>`, letting `--from` default to the current pin)
- you prefer to fix each regression before moving to the next, letting you accumulate fixes across a long walk

```bash
hopscotch dep mathlib --to v4.29.0 --scan-mode linear
```

Because linear mode serializes state after each step, rerunning the same command after a failure resumes from exactly where it stopped. Once the previously-failing commit passes, `hopscotch` checks that the working tree is clean before advancing — ensuring every fix is committed before the session moves on. Pass `--allow-dirty-workspace` to skip this check when you are iterating on a fix across several commits before committing.

### Using a commits file

If you already have a specific list of commits to test (e.g. from a CI artifact or a Reservoir nightly list), skip the GitHub range fetch:

```bash
echo -e "abc123\ndef456\nghi789" > commits.txt
hopscotch dep mathlib --commits-file commits.txt
```

## The `toolchain` subcommand in detail

```
hopscotch toolchain --toolchains-file PATH [OPTIONS]
```

For each toolchain in the file, `hopscotch` runs two phases:

- **Bump**: writes the toolchain string to the downstream's `lean-toolchain` file.
- **Build**: runs `lake build` (via `elan run <toolchain> lake build`) to verify the downstream compiles with that toolchain.

Unlike `dep`, the toolchain subcommand does not touch the lakefile or run `lake update`. It only rewrites `lean-toolchain` before each probe.

### Options

| Flag | Description |
|------|-------------|
| `--toolchains-file PATH` | **(Required)** Path to a file listing toolchain strings, one per line. |
| `--scan-mode [linear\|bisect]` | Select the scan strategy. `bisect` (default) binary-searches the range; `linear` steps through from oldest to newest. |
| `--project-dir DIR` | Path to the downstream project (default: current directory). |
| `--quiet` | Suppress lake command output. |
| `--allow-dirty-workspace` | Skip git-cleanliness checks (same semantics as for `dep`). |
| `--keep-last-good` | After the search completes, leave `lean-toolchain` pinned to the last *passing* toolchain instead of the first *failing* one (same semantics as for `dep`). |
| `--config-file PATH` | Load options from a JSON config file. CLI flags take precedence. |

### Config file

```json
{
  "toolchainsFile": "/path/to/toolchains.txt",
  "projectDir": "/path/to/my-project"
}
```

For a step-by-step walkthrough, see [docs/toolchain-example.md](docs/toolchain-example.md).

## Automated fix proposals and deprecation advisories

mathlib deprecates modules through `deprecated_module` shims: a module file is deleted (its content split or moved) and a shim re-exporting the new location(s) takes its place, sometimes only days or weeks later. The shim itself is bulk-deleted about six months after that. Each stage of that lifecycle can break a downstream `import`, and the repair is usually mechanical: rewrite the import to the modules the shim points at.

A `dep` run detects these cases automatically when it concludes. Detection does not modify your workspace — it records its findings in `summary.md` and `results.json`, and acting on them is your choice:

- **Proposed fixes** (`proposedFixes` in `results.json`, exit code still `1`): the failure boundary appears repairable. For example, the first bad commit deleted a module you import, and a deprecation shim (in the range, in the dependency's history, or on its default branch) names the replacement. A shim that re-exports nothing ("Upstreamed to core") yields a proposal to remove the import.
- **Deprecation advisories** (`deprecatedImports`): imports that currently resolve through a live shim. They build today (possibly with warnings) but break when the shim is deleted upstream. Advisories are recorded on every conclusion, including fully-green runs. If the downstream's build treats warnings as errors (lake's `--wfail`/`--iofail`), the deprecation warning itself fails the build and surfaces as a proposal at the deprecating commit instead.

The `fix` subcommand acts on a recorded `results.json`:

```
hopscotch fix <apply|revert|list> [--project-dir DIR] [--from RESULTS_JSON] [--no-advisories]
```

- **`list`** prints the proposals and advisories.
- **`apply`** repairs everything it safely can: the proposed import rewrites *and* the deprecated-but-working imports, backing each original up under `.lake/hopscotch/autofix-backups/`. Advisories whose shim still defines compatibility aliases are skipped with a message (rewriting those could regress a working build). Pass `--no-advisories` to apply only the boundary-repairing proposals. Migrations are applied by re-scanning the workspace, so `--from` lets you apply a `results.json` produced elsewhere (e.g. by CI) to a fresh checkout, enabling automated "fix breaking changes" PRs from CI.
- **`revert`** restores every backed-up original.

A run stops at a reproducible boundary and proposes its fix. You apply it with `hopscotch fix apply`, commit, and run again to search past the repaired breakage. A proposal repairs the import; if the upstream change also renamed declarations your code uses, the follow-up build tells you what remains. The fix PR's CI is the validation step.

The full scenario catalog and the CI playbook are in [docs/autofix-scenarios.md](docs/autofix-scenarios.md); for minimal end-to-end timelines of each case, see [docs/autofix-examples.md](docs/autofix-examples.md).

## The `clean` subcommand

```
hopscotch clean [--project-dir DIR]
```

Deletes the `.lake/hopscotch/` state directory for the given project (default: current directory), allowing a fresh session to be started. Use this after a session has `fullySuccessful` or `stopped` and you want to test a different commit range or re-run from scratch.

```bash
hopscotch clean --project-dir ./MyProject
```

If the state directory does not exist, `clean` exits cleanly with a message and exit code `0`.

## Notes

- `hopscotch` uses `elan run <toolchain> lake` so it always respects the downstream's pinned `lean-toolchain`, not its own.
- Set `GITHUB_TOKEN` in your environment to increase GitHub API rate limits when fetching large commit ranges.
- To start a new session after a fullySuccessful or failed run, run `hopscotch clean [--project-dir DIR]`.

## Companion: `lakedit`

[`lakedit`](docs/lakedit.md) is a small CLI built in the same repo that rewrites a lakefile `require` block to point at a local path — useful for testing a local checkout before running a `hopscotch` session.
