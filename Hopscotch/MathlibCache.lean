import Lake.Util.Version

namespace Hopscotch.MathlibCache

private def isCommitSha (commit : String) : Bool :=
  commit.length == 40 && commit.all fun c => c.isDigit || ('a' ≤ c && c ≤ 'f')

/-- Mathlib's revision mapping is published after its artifacts and dependency mappings. -/
def revisionURL? (commit toolchain : String) : Option String := do
  let toolchain := toolchain.trimAscii.copy
  if !isCommitSha commit || toolchain.isEmpty || toolchain.any Char.isWhitespace then
    none
  else
    let slug := (Lake.normalizeToolchain toolchain).map fun c =>
      if c.toNat < 128 && (c.isAlphanum || c == '.' || c == '_' || c == '-') then c else '-'
    some s!"https://lakecache.mathlib.org/revisions/mathlib4/mathlib/{slug}/{commit}/{commit}.jsonl"

/-- Check the exact SHA and its own toolchain. A miss or a network error is only a
    scheduling hint. No credentials are sent to either public host. -/
def isPublished (commit : String) : IO Bool := do
  if !isCommitSha commit then return false
  let skipHook ← IO.getEnv "MATHLIB_NO_CACHE_ON_UPDATE"
  let native ← IO.getEnv "MATHLIB_USE_LAKE_CACHE"
  let noCache ← IO.getEnv "LAKE_NO_CACHE"
  let artifactCache ← IO.getEnv "LAKE_ARTIFACT_CACHE"
  let cacheDir ← IO.getEnv "LAKE_CACHE_DIR"
  if skipHook == some "1" || native == some "0" || native == some "false" ||
      noCache == some "1" || noCache == some "true" ||
      artifactCache == some "0" || artifactCache == some "false" || cacheDir == some "" then
    return false
  try
    let toolchain ← IO.Process.output {
      cmd := "curl"
      args := #["-q", "--fail", "--silent", "--max-time", "2", "--max-filesize", "4096",
        s!"https://raw.githubusercontent.com/leanprover-community/mathlib4/{commit}/lean-toolchain"]
    }
    if toolchain.exitCode != 0 then return false
    let some url := revisionURL? commit toolchain.stdout | return false
    let discardOutput := if System.Platform.isWindows then "NUL" else "/dev/null"
    let mapping ← IO.Process.output {
      cmd := "curl"
      args := #["-q", "--head", "--silent", "--max-time", "2",
        "--output", discardOutput, "--write-out", "%{http_code}", url]
    }
    return mapping.exitCode == 0 && mapping.stdout == "200"
  catch _ =>
    return false

end Hopscotch.MathlibCache
