import Lake.Config.InstallPath
import Lake.Util.Version

namespace Hopscotch.MathlibCache

private def isCommitSha (commit : String) : Bool :=
  commit.length == 40 && commit.all fun c => c.isDigit || ('a' ≤ c && c ≤ 'f')

def defaultRevisionEndpoint : String := "https://lakecache.mathlib.org/revisions"

/-- Accept an HTTP(S) endpoint without embedded credentials, query, or fragment. -/
def normalizeRevisionEndpoint? (url : String) : Option String := do
  let url := (url.trimAscii.dropEndWhile '/').toString
  let path ← if url.startsWith "https://" then some (url.drop 8).toString
    else if url.startsWith "http://" then some (url.drop 7).toString else none
  let authority := (path.splitOn "/").headD ""
  if authority.isEmpty || authority.contains '@' || url.contains '?' || url.contains '#' ||
      url.any Char.isWhitespace then
    none
  else
    some url

/-- Mathlib's revision mapping is published after its artifacts and dependency mappings. -/
def revisionURL? (commit toolchain : String)
    (endpoint : String := defaultRevisionEndpoint) : Option String := do
  let toolchain := toolchain.trimAscii.copy
  if !isCommitSha commit || toolchain.isEmpty || toolchain.any Char.isWhitespace then
    none
  else
    let endpoint ← normalizeRevisionEndpoint? endpoint
    let slug := (Lake.normalizeToolchain toolchain).map fun c =>
      if c.toNat < 128 && (c.isAlphanum || c == '.' || c == '_' || c == '-') then c else '-'
    some s!"{endpoint}/mathlib4/mathlib/{slug}/{commit}/{commit}.jsonl"

/-- Use Lake's parser for its flags and Mathlib's narrower syntax for its opt-out. -/
def nativeCacheEnabled (native noCache artifactCache cacheDir : Option String) : Bool :=
  let native := native.map fun s => s.trimAscii.copy.toLower
  native != some "0" && native != some "false" &&
    noCache.bind Lake.envToBool? != some true &&
    artifactCache.bind Lake.envToBool? != some false && cacheDir != some ""

/-- Check the exact SHA and its own toolchain. A miss or a network error is only a
    scheduling hint. Requests are unauthenticated. -/
def isPublished (commit : String) (endpoint : String := defaultRevisionEndpoint) : IO Bool := do
  if !isCommitSha commit then return false
  let skipHook ← IO.getEnv "MATHLIB_NO_CACHE_ON_UPDATE"
  let native ← IO.getEnv "MATHLIB_USE_LAKE_CACHE"
  let noCache ← IO.getEnv "LAKE_NO_CACHE"
  let artifactCache ← IO.getEnv "LAKE_ARTIFACT_CACHE"
  let cacheDir ← IO.getEnv "LAKE_CACHE_DIR"
  if skipHook == some "1" || !nativeCacheEnabled native noCache artifactCache cacheDir then
    return false
  try
    let toolchain ← IO.Process.output {
      cmd := "curl"
      args := #["-q", "--fail", "--silent", "--max-time", "2", "--max-filesize", "4096",
        s!"https://raw.githubusercontent.com/leanprover-community/mathlib4/{commit}/lean-toolchain"]
    }
    if toolchain.exitCode != 0 then return false
    let some url := revisionURL? commit toolchain.stdout endpoint | return false
    let discardOutput := if System.Platform.isWindows then "NUL" else "/dev/null"
    let mapping ← IO.Process.output {
      cmd := "curl"
      args := #["-q", "--head", "--globoff", "--silent", "--max-time", "2",
        "--output", discardOutput, "--write-out", "%{http_code}", "--", url]
    }
    return mapping.exitCode == 0 && mapping.stdout == "200"
  catch _ =>
    return false

end Hopscotch.MathlibCache
