import Hopscotch.Runner.Types
import Hopscotch.LakefileProcessor
import Hopscotch.GitHub
import Hopscotch.MathlibCache
import Hopscotch.Util

namespace Hopscotch.Runner

open Hopscotch
open Hopscotch.State

/-- Result of invoking one external `lake` command. -/
private structure CommandResult where
  exitCode : UInt32
  deriving Repr

/--
Resolve the external command used for one downstream `lake` invocation.

When the default `lake` command is requested, run it through `elan` using the
downstream project's pinned toolchain. Without this, `lake` would run under
Hopscotch's own Lean version rather than the downstream's, producing incorrect
or spuriously failing builds.

A custom `lakeCommand` (e.g. a mock in tests) is passed through unchanged.
-/
def buildCommand (lakeCommand : String) (projectDir : System.FilePath)
    (args : Array String) : IO (String × Array String) := do
  if lakeCommand == "lake" then
    let toolchain := (← IO.FS.readFile (projectDir / "lean-toolchain")).trimAscii.copy
    return ("elan", #["run", toolchain, "lake"] ++ args)
  return (lakeCommand, args)

/-- Append one streamed line to the log file and optionally mirror it to stdout. -/
private def emitLine (line : String) (logPath : System.FilePath) (quiet : Bool) : IO Unit := do
  IO.FS.withFile logPath .append fun handle => do
    handle.putStr line
    handle.flush
  if !quiet then
    IO.print line

/-- Drain a piped process handle line by line into the log file.
    Declared `partial` because termination over an external I/O handle cannot be proven
    structurally; the OS guarantees it by returning an empty line at EOF. -/
private partial def streamHandle (handle : IO.FS.Handle) (logPath : System.FilePath)
    (quiet : Bool) : IO Unit := do
  let line ← handle.getLine
  if line.isEmpty then
    return ()
  emitLine line logPath quiet
  streamHandle handle logPath quiet

/--
Run `lake` in the downstream project and stream its stdout/stderr into `logPath`.

The log file is updated incrementally while the command runs. Console mirroring is
enabled unless `quiet = true`.
-/
private def runCommand (lakeCommand : String) (projectDir logPath : System.FilePath)
    (args : Array String) (quiet : Bool) (extraEnv : Array (String × Option String) := #[])
    (append : Bool := false) : IO CommandResult := do
  ensureParentDir logPath
  unless append do IO.FS.writeFile logPath ""
  let (cmd, resolvedArgs) ← buildCommand lakeCommand projectDir args
  let child ← IO.Process.spawn {
    cmd := cmd
    args := resolvedArgs
    cwd := projectDir
    stdin := .null
    stdout := .piped
    stderr := .piped
    env := secretScrubEnv ++ extraEnv
  }
  -- Read stdout and stderr concurrently; sequential reading could deadlock
  -- if one pipe fills while the process waits to write to the other.
  let stdoutTask ← IO.asTask (streamHandle child.stdout logPath quiet) Task.Priority.dedicated
  let stderrTask ← IO.asTask (streamHandle child.stderr logPath quiet) Task.Priority.dedicated
  let exitCode ← child.wait
  IO.ofExcept stdoutTask.get
  IO.ofExcept stderrTask.get
  return { exitCode := exitCode }

/-- Confirm a `<subcommand>` driver is configured, throwing a tool error if not.

    Without a driver, `lake test` / `lake lint` fail identically on every commit/toolchain,
    so the search would otherwise grind to a bogus boundary. Run once as a preflight (see
    `lakeVerifyStep`) via `lake check-test` / `lake check-lint`, which exit non-zero when no
    driver is configured. Requires Lake v4.12+, where those commands exist. -/
private def checkDriverConfigured (lakeCommand subcommand : String)
    (projectDir : System.FilePath) : IO Unit := do
  let (cmd, args) ← buildCommand lakeCommand projectDir #[s!"check-{subcommand}"]
  let out ← IO.Process.output { cmd := cmd, args := args, cwd := projectDir, env := secretScrubEnv }
  if out.exitCode != 0 then
    throw <| IO.userError
      s!"`lake check-{subcommand}` reports no {subcommand} driver configured, so --{subcommand} \
         can never pass. Add a {subcommand} driver (`@[{subcommand}_driver]` or the \
         `{subcommand}Driver` lakefile field) or drop --{subcommand}."

/-- One verify step that runs `lake <subcommand>` (plus any `extraArgs`) and treats a zero
    exit code as success. When `driverCheck` is set, a preflight confirms the `<subcommand>`
    driver exists before the search starts (used for `lake test` / `lake lint`).

    `extraArgs` are folded into the step label so they show up in progress output and, via
    the persisted `verifySteps`, are part of the resume identity — changing them is rejected
    on resume, since they change what pass/fail means. -/
private def lakeVerifyStep (lakeCommand subcommand : String) (stage : RunStage)
    (driverCheck : Bool := false) (extraArgs : Array String := #[]) : ProbeStep := {
  stage := stage
  label :=
    if extraArgs.isEmpty then s!"lake {subcommand}"
    else s!"lake {subcommand} {String.intercalate " " extraArgs.toList}"
  run := fun projectDir logPath quiet => do
    let result ← runCommand lakeCommand projectDir logPath (#[subcommand] ++ extraArgs) quiet
    return result.exitCode == 0
  preflight :=
    if driverCheck then fun projectDir _quiet => checkDriverConfigured lakeCommand subcommand projectDir
    else fun _ _ => pure ()
}

/--
Build the ordered verify steps shared by the lakefile and toolchain strategies.

`lake build` always runs first; `lake test` and `lake lint` are appended (in that order)
when requested. Each step receives its extra arguments from `opts`. A failing step ends
the probe at its own stage, marking the commit/toolchain bad.
-/
def mkVerifySteps (lakeCommand : String) (opts : VerifyOptions) : Array ProbeStep :=
  #[lakeVerifyStep lakeCommand "build" .build (extraArgs := opts.buildArgs)]
    ++ (if opts.runTest
        then #[lakeVerifyStep lakeCommand "test" .test (driverCheck := true) (extraArgs := opts.testArgs)]
        else #[])
    ++ (if opts.runLint
        then #[lakeVerifyStep lakeCommand "lint" .lint (driverCheck := true) (extraArgs := opts.lintArgs)]
        else #[])

private inductive CacheMode where
  | hook
  | native
  | legacy
  deriving BEq

private def lakeBumpStep (dependencyName lakeCommand version : String)
    (cacheMode : CacheMode := .hook) : ProbeStep := {
  stage := .bump
  label := s!"lake update {dependencyName}" ++ if cacheMode == .native then " (Lake cache)" else ""
  run := fun projectDir logPath quiet => do
    LakefileProcessor.rewriteAny projectDir dependencyName version
    -- On a miss the inherited hook could still request a missing native mapping
    -- and turn a successful update into a false failing probe.
    let updateEnv := if cacheMode == .hook then #[] else #[("MATHLIB_NO_CACHE_ON_UPDATE", some "1")]
    let result ← runCommand lakeCommand projectDir logPath #["update", dependencyName] quiet updateEnv
    if result.exitCode != 0 then return false
    if cacheMode == .hook || (← IO.getEnv "MATHLIB_NO_CACHE_ON_UPDATE") == some "1" then
      return true
    if cacheMode == .native then
      -- Re-read lean-toolchain after the update. Load mappings for on-demand artifact reads.
      let result ← runCommand lakeCommand projectDir logPath
        #["exe", "cache", "get", "--lake-cache", "Mathlib"] quiet (append := true)
      if result.exitCode == 0 then return true
      emitLine "Lake cache fetch failed. Trying the legacy cache.\n" logPath quiet
    let legacy ← runCommand lakeCommand projectDir logPath #["exe", "cache", "get"] quiet
      (extraEnv := #[("MATHLIB_USE_LAKE_CACHE", none)]) (append := true)
    if legacy.exitCode != 0 then
      emitLine "Legacy cache fetch failed. Continuing with the build.\n" logPath quiet
    return true
}

/--
Build the default lakefile-based run strategy.

The bump step rewrites the dependency rev in the project's lakefile (auto-detecting
`lakefile.lean` vs `lakefile.toml`) and runs `lake update <dependencyName>` to fetch
the new version. The verify array is assembled from `opts` (`lake build`, plus `lake test`
/ `lake lint` when enabled, each with their extra args); a failure at any verify step
fails the probe.
-/
def lakefileStrategy (dependencyName lakeCommand : String)
    (opts : VerifyOptions := {}) : RunStrategy :=
  let mathlib := dependencyName == "mathlib" || dependencyName == "leanprover-community/mathlib"
  {
  scope := dependencyName
  kind := .dep
  verifyOptions := opts
  mkBump := fun version => lakeBumpStep dependencyName lakeCommand version
  cacheAvailable := fun endpoint commit =>
    if mathlib then MathlibCache.isPublished commit (endpoint.getD MathlibCache.defaultRevisionEndpoint)
    else pure false
  mkCacheAwareBump := if mathlib then some (fun version hit =>
    lakeBumpStep dependencyName lakeCommand version (if hit then .native else .legacy)) else none
  verify := mkVerifySteps lakeCommand opts
  defaultFromRef := fun projectDir => do
    -- Prefer the manifest's resolved SHA over the lakefile's `rev` field: the
    -- lakefile may pin a branch name like `master` while the manifest records the
    -- concrete commit that `lake build` actually used.
    if let some rev ← LakefileProcessor.readManifestRev projectDir dependencyName then
      return some rev
    LakefileProcessor.readPinnedRevAny projectDir dependencyName
  defaultGitUrl := fun projectDir => do
    if let some url ← LakefileProcessor.readGitUrlAny projectDir dependencyName then
      return some url
    match ← LakefileProcessor.readScopeAny projectDir dependencyName with
    | none => return none
    | some scope =>
        -- Use just the package name (after the `/`) for the Reservoir lookup,
        -- not the full scoped dependency name.
        let pkgName := match dependencyName.splitOn "/" with
          | [_, name] => name
          | _ => dependencyName
        GitHub.fetchReservoirGitUrl scope pkgName
}

/--
Build the toolchain run strategy.

The bump step writes the given toolchain string to `lean-toolchain`. The verify array is
assembled from `opts` (`lake build`, plus `lake test` / `lake lint` when enabled, each with
their extra args), each using the just-written toolchain via `buildCommand`'s `elan run`
resolution.
-/
def toolchainStrategy (lakeCommand : String)
    (opts : VerifyOptions := {}) : RunStrategy := {
  scope := "toolchain"
  kind := .toolchain
  verifyOptions := opts
  mkBump := fun version => {
    stage := .bump
    label := s!"write lean-toolchain {version}"
    run := fun projectDir logPath _quiet => do
      IO.FS.writeFile (projectDir / "lean-toolchain") (version ++ "\n")
      IO.FS.writeFile logPath s!"wrote lean-toolchain: {version}\n"
      return true
  }
  verify := mkVerifySteps lakeCommand opts
}

end Hopscotch.Runner
