import Lean
import Lean.Data.Json.FromToJson
import Hopscotch.Util
import Hopscotch.AutoFix.Migration

namespace Hopscotch.State

open Hopscotch
open Lean

/--
High-level progress of one local stepping session.

- `running`: a probe is in progress or the next one is queued.
- `stopped`: a probe step returned a non-zero exit code (or a git check blocked a
  dirty workspace). Terminal for bisect; resumable in linear mode after the user fixes
  the failing commit.
- `fullySuccessful`: all commits passed (linear mode only). Terminal.
-/
inductive RunStatus where
  | running
  | stopped
  | fullySuccessful
  deriving Repr, Inhabited, BEq, DecidableEq, ToJson, FromJson

/-- The execution strategy for one persisted runner session. -/
inductive RunMode where
  | linear
  | bisect
  deriving Repr, Inhabited, BEq, DecidableEq, ToJson, FromJson

/--
The last or current within-probe step associated with a persisted run state.

Within one probe the steps run in order: `bump` → `build` → `test` → `lint`. The
`test` and `lint` verify steps are optional (enabled via `--test` / `--lint`).
`gitCheck` is a virtual stage used only when a resume after a previously-failed
commit is blocked because the worktree is dirty.

When `PersistedState.stage` is `none` the runner is between probes.
-/
inductive RunStage where
  | bump
  | build
  | test
  | lint
  | gitCheck
  deriving Repr, Inhabited, BEq, DecidableEq, ToJson, FromJson

/-- The persisted outcome of one completed bisect probe. -/
inductive ProbeOutcome where
  | success
  | failure
  deriving Repr, Inhabited, BEq, DecidableEq, ToJson, FromJson

/-- Sparse cached result for one tested commit in bisect mode. -/
structure ProbeResult where
  index : Nat
  commit : String
  outcome : ProbeOutcome
  stage : Option RunStage := none
  logPath : Option System.FilePath := none
  /-- The `lake build` step's log, when the build step ran. Recorded separately
      from `logPath` (the failing step's log) so that when a bisect resolves from
      this cached failure, automated-fix detection can scan the build log — where
      deprecation warnings are emitted — even if a later step (`lake test` /
      `lake lint`) is what failed. -/
  buildLog : Option System.FilePath := none
  deriving Repr, Inhabited, BEq, ToJson, FromJson

/--
Extra search-window metadata for automated bisect sessions.

Invariant (maintained by the state machine):
- `knownGoodIndex < knownBadIndex` while the search is running.
- `knownBadIndex == knownGoodIndex + 1` when the session reaches `Stopped`,
  meaning `items[knownBadIndex]` is the first failing commit.
- `verifiedBad` becomes `true` after `items[knownBadIndex]` is probed and
  confirmed to fail; the binary search loop does not start until then.
- `baselineToolchain` is the contents of `lean-toolchain` at session start.
  It is restored before every fresh probe so that a strategy's bump step
  (which may rewrite the toolchain) does not bleed into the next probe.
-/
structure BisectState where
  knownGoodIndex : Nat
  knownBadIndex : Nat
  /-- `true` after the initial bad endpoint has been probed and confirmed to fail. -/
  verifiedBad : Bool := false
  baselineToolchain : String
  probeResults : Array ProbeResult := #[]
  deriving Repr, Inhabited, BEq, ToJson, FromJson

/-- Which strategy a run used, so `hopscotch continue` can rebuild it from state. -/
inductive StrategyKind where
  | dep
  | toolchain
  deriving Repr, Inhabited, BEq, DecidableEq, ToJson, FromJson

/-- Serializable description of a run's strategy + verify configuration — everything
    `hopscotch continue` needs to rebuild the strategy from saved state (the strategy's
    own `IO` closures can't be persisted). The dependency name (or `"toolchain"`) lives
    separately in `PersistedState.strategyScope`. -/
structure StrategySpec where
  kind : StrategyKind
  runTest : Bool := false
  runLint : Bool := false
  buildArgs : Array String := #[]
  testArgs : Array String := #[]
  lintArgs : Array String := #[]
  /-- Absent in older sessions, which all used the ordinary midpoint. -/
  preferCached : Option Bool := none
  lakeRevisionEndpoint : Option String := none
  cacheSearchRadius : Option Nat := none
  deriving Repr, Inhabited, BEq, ToJson, FromJson

/-- On-disk state schema version; increment whenever `PersistedState` or its nested
    types change in a backward-incompatible way. A mismatch on resume is fatal. -/
def currentSchemaVersion : Nat := 11

/--
Minimal restartable state persisted under `.lake/hopscotch/state.json`.

This is the single source of truth for the runner's state machine. See
`Hopscotch.Runner.StateMachine` for the full state diagram and transition
semantics.
-/
structure PersistedState where
  schemaVersion : Nat := currentSchemaVersion
  projectDir : System.FilePath
  strategyScope : String
  /-- Verify-step labels for this run, in order (e.g. `#["lake build", "lake test"]`).
      Recorded so resuming with a different set (e.g. toggling `--test`/`--lint`) is
      rejected: changing which checks run changes what pass/fail means for past probes.

      `Option` rather than a defaulted `Array` so a `state.json` predating this field
      still parses (derived `FromJson` only treats `Option` fields as optional), letting
      the `schemaVersion` check report its reset hint instead of a parse error. Always
      `some` in states this version writes. -/
  verifySteps : Option (Array String) := none
  items : Array String
  runMode : RunMode := .linear
  bisect : Option BisectState := none
  nextIndex : Nat
  currentCommit : Option String
  lastSuccessfulCommit : Option String
  status : RunStatus
  stage : Option RunStage
  lastLogPath : Option System.FilePath
  /-- How to rebuild the run's strategy + verify configuration when resuming via
      `hopscotch continue`. `none` in states written before this field existed (and
      such sessions can't be continued — `continue` reports that and points at the
      original command). -/
  strategySpec : Option StrategySpec := none
  /-- Lower-bound dependency ref for the range (the `from`/baseline rev, exclusive of
      `items`). Used by automated fixes to diff the dependency against a known-good
      baseline. `none` for non-range sources (commits-file, toolchain). -/
  lowerBoundRef : Option String := none
  /-- Automated fixes proposed for the failure boundary after the run stopped.
      Never applied by the run itself — the consumer opts in via
      `hopscotch fix apply`. Empty unless `status = stopped`. See `Hopscotch.AutoFix`. -/
  proposedFixes : Array AutoFix.ImportMigration := #[]
  /-- Advisories recorded when the run concluded: downstream imports that resolve
      through a live `deprecated_module` shim in the dependency — they build
      today but break when the shim is deleted upstream. Informational; not
      applied by `hopscotch fix apply`. -/
  deprecatedImports : Array AutoFix.ImportMigration := #[]
  /-- Notes from automated-fix detection at the run's conclusion — e.g. a module
      that was deleted with no replacement shim, so no fix could be proposed.
      Rendered in `summary.md` and exported as `detectionNotes` in `results.json`. -/
  autoFixNotes : Array String := #[]
  updatedAt : String
  deriving Repr, Inhabited, ToJson, FromJson

/-- Derived filesystem paths for the downstream checkout and tool-owned artifacts. -/
structure Paths where
  projectDir : System.FilePath
  stateRoot : System.FilePath
  statePath : System.FilePath
  summaryPath : System.FilePath
  resultsPath : System.FilePath
  logsDir : System.FilePath
  culpritLogsDir : System.FilePath
  deriving Repr

/-- Build the standard `.lake/hopscotch` path layout for a downstream project. -/
def mkPaths (projectDir : System.FilePath) : IO Paths := do
  let projectDir ← realPathNormalized projectDir
  let stateRoot := projectDir / ".lake" / "hopscotch"
  return {
    projectDir := projectDir
    stateRoot := stateRoot
    statePath := stateRoot / "state.json"
    summaryPath := stateRoot / "summary.md"
    resultsPath := stateRoot / "results.json"
    logsDir := stateRoot / "logs"
    culpritLogsDir := stateRoot / "logs" / "culprit"
  }

/-- Ensure the tool-owned directory tree exists before writing state or logs. -/
def ensureDirs (paths : Paths) : IO Unit := do
  IO.FS.createDirAll paths.logsDir

/-- Load persisted run state when resuming an existing stepping session. -/
def load? (paths : Paths) : IO (Option PersistedState) := do
  if !(← paths.statePath.pathExists) then
    return none
  return some (← readJsonFile (α := PersistedState) paths.statePath)

/-- Persist the current stepping state as formatted JSON. -/
def save (paths : Paths) (state : PersistedState) : IO Unit := do
  ensureDirs paths
  writeJsonFile paths.statePath state

/-- Compute the deterministic log path for one commit/stage pair.
    `namePrefix` is the log file name prefix produced by the run strategy (e.g. "3" in linear mode,
    "1-5" in bisect mode where step 1 probes position 5). -/
def logPath (paths : Paths) (namePrefix : String) (commit : String) (stage : RunStage) : System.FilePath :=
  let stageName :=
    match stage with
    | .bump => "bump"
    | .build => "build"
    | .test => "test"
    | .lint => "lint"
    | .gitCheck => "git-check"
  paths.logsDir / s!"{namePrefix}-{sanitizeForFileName (shortCommit commit)}-{stageName}.log"

end Hopscotch.State
