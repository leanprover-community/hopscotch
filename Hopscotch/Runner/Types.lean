import Hopscotch.State
import Hopscotch.AutoFix.Framework
import Hopscotch.Util

namespace Hopscotch.Runner

open Hopscotch
open Hopscotch.State

/-- How the item list is supplied to one `hopscotch` execution. -/
inductive ItemSource where
  /-- Load items from a plain-text file (one entry per line). -/
  | file (path : System.FilePath)
  /-- Fetch commits from GitHub between `fromRef` (exclusive) and `toRef` (inclusive).
      `toRef` defaults to the tip of `main` or `master` when `none`.
      `fromRef` defaults to the downstream lakefile's pinned rev when `none`.
      `gitUrl` defaults to the `git` field in the downstream's `[[require]]` block when `none`. -/
  | range (toRef : Option String := none) (fromRef : Option String := none) (gitUrl : Option String := none)
  deriving Repr

/-- One executable step in the probe pipeline (bump phase or verify phase). -/
structure ProbeStep where
  stage : RunStage
  label : String
  run : (projectDir logPath : System.FilePath) → (quiet : Bool) → IO Bool
  /-- One-time check run before the search begins (e.g. confirm a `lake test` / `lake lint`
      driver is configured). Throws to abort the run with a tool error; default is a no-op. -/
  preflight : (projectDir : System.FilePath) → (quiet : Bool) → IO Unit := fun _ _ => pure ()

/-- Which optional verify steps to run, and extra `lake` arguments to append to each.
    `buildArgs` always apply (`lake build` always runs); `testArgs` / `lintArgs` apply only
    when their step is enabled. Consumed by `lakefileStrategy` / `toolchainStrategy` to
    assemble the `verify` array. `lake update` is never affected. -/
structure VerifyOptions where
  runTest : Bool := false
  runLint : Bool := false
  buildArgs : Array String := #[]
  testArgs : Array String := #[]
  lintArgs : Array String := #[]

/-- Strategy for applying a version and verifying the result.
    Each probe runs `mkBump` first; on success, each step in `verify` runs in order.
    A failure at any step aborts the probe immediately. -/
structure RunStrategy where
  /-- Identity string used for resume validation and state persistence. Should roughly correspond to 'what is being bumped' -/
  scope : String
  /-- Which builder produced this strategy. Persisted (with `verifyOptions`) so that
      `hopscotch continue` can rebuild it from saved state. -/
  kind : StrategyKind := .dep
  /-- The verify options this strategy was built from. Persisted so `hopscotch continue`
      can reconstruct the same verify pipeline (`verify`'s closures aren't serializable). -/
  verifyOptions : VerifyOptions := {}
  /-- Construct the bump step for a specific version. Called once per probe. -/
  mkBump : String → ProbeStep
  /-- Check whether an item has a published build cache. Used only for cache-aware bisects. -/
  cacheAvailable : (revisionEndpoint : Option String) → String → IO Bool := fun _ _ => pure false
  /-- Keep optional cache fetches separate from the update on both hits and misses. -/
  mkCacheAwareBump : Option (String → Bool → ProbeStep) := none
  /-- Ordered steps to verify the project after bumping. -/
  verify : Array ProbeStep
  /-- Default lower-bound ref for range-mode commit resolution. -/
  defaultFromRef : System.FilePath → IO (Option String) := fun _ => pure none
  /-- Default git URL for range-mode commit resolution. -/
  defaultGitUrl : System.FilePath → IO (Option String) := fun _ => pure none
  /-- Compute the log file name prefix for one probe.
      `stepNum` is the zero-based count of probes completed so far;
      `posIndex` is the item's position in the search list.
      Default: single number when they coincide (linear), "{N}-{M}" when they differ (bisect). -/
  logPrefix : (stepNum posIndex : Nat) → String :=
    fun stepNum posIndex =>
      if stepNum == posIndex then toString posIndex
      else s!"{stepNum}-{posIndex}"

/-- The default number of neighbors on each side of the midpoint to check. -/
def defaultCacheSearchRadius : Nat := 5

/-- User-facing configuration for one `hopscotch` execution. -/
structure Config where
  itemSource : ItemSource
  projectDir : System.FilePath := "."
  runMode : RunMode := .linear
  /-- Prefer nearby commits with published Mathlib Lake artifacts during a dependency bisect. -/
  preferCached : Bool := false
  /-- Base URL for probing revision mappings. Defaults to Mathlib's public endpoint. -/
  lakeRevisionEndpoint : Option String := none
  /-- Maximum distance from the midpoint when choosing a cached pivot. -/
  cacheSearchRadius : Nat := defaultCacheSearchRadius
  quiet : Bool := false
  allowDirtyWorkspace : Bool := false
  /-- When true, restore the lakefile/toolchain to the last *passing* commit
      after the search completes, rather than the first *failing* one.
      Has no effect when no commit passed (i.e. the very first commit failed),
      because there is no known-good commit to restore to. -/
  keepLastGood : Bool := false
  /-- Optional additional path to mirror `.lake/hopscotch/results.json` to
      after every state transition. The internal copy is always written. -/
  resultsJsonPath : Option System.FilePath := none
  /-- Automated-fix registry whose detection runs once against the failure
      boundary after a run stops (proposals only; nothing is applied). Empty
      disables detection. The CLI populates this with the fix registry injected at
      the composition root (`Main`) unless `--no-auto-fix` is passed; library callers
      may inject their own fixes. -/
  autoFixes : Array Hopscotch.AutoFix.Fix := #[]
  strategy : RunStrategy

/-- Final outcome returned to the CLI after a run or resume attempt. -/
structure RunResult where
  exitCode : Nat
  summary : String
  summaryPath : System.FilePath
  deriving Repr

/-- Pure view of the current bisect search window. -/
structure BisectBounds where
  knownGoodIndex : Nat
  knownBadIndex : Nat
  deriving Repr, Inhabited, BEq

/-- Render the CLI/internal label for one run mode. -/
def runModeLabel (mode : RunMode) : String :=
  match mode with
  | .linear => "linear"
  | .bisect => "bisect"

/-- Return the deterministic lower midpoint for the current bisect window. -/
def nextBisectProbeIndex? (bounds : BisectBounds) : Option Nat :=
  if bounds.knownBadIndex <= bounds.knownGoodIndex + 1 then
    none
  else
    some <| bounds.knownGoodIndex + (bounds.knownBadIndex - bounds.knownGoodIndex) / 2

/-- Try the midpoint, then neighbors within the radius, nearest first.
    Every candidate leaves at least a quarter of the gap on either side. -/
def bisectCacheCandidates (bounds : BisectBounds)
    (radius : Nat := defaultCacheSearchRadius) : Array Nat := Id.run do
  match nextBisectProbeIndex? bounds with
  | none => return #[]
  | some mid =>
      let gap := bounds.knownBadIndex - bounds.knownGoodIndex
      let margin := (gap + 3) / 4
      let left := min radius (mid - (bounds.knownGoodIndex + margin))
      let right := min radius (bounds.knownBadIndex - margin - mid)
      let mut candidates := #[mid]
      for offset in [:max left right] do
        let distance := offset + 1
        if distance ≤ left then candidates := candidates.push (mid - distance)
        if distance ≤ right then candidates := candidates.push (mid + distance)
      return candidates

/-- Update the bisect window after one probe result. -/
def advanceBisectBounds (bounds : BisectBounds) (probeIndex : Nat)
    (outcome : ProbeOutcome) : BisectBounds :=
  match outcome with
  | .success => { bounds with knownGoodIndex := probeIndex }
  | .failure => { bounds with knownBadIndex := probeIndex }

/-- Extract the current search window from a persisted bisect state. -/
def bisectBounds (b : BisectState) : BisectBounds :=
  { knownGoodIndex := b.knownGoodIndex, knownBadIndex := b.knownBadIndex }

end Hopscotch.Runner
