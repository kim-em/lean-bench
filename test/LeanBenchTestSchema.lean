import LeanBench

/-!
# Schema-stability tests (issue #14)

Pin the wire format documented in `https://kim-em.github.io/lean-bench/Result-schema/` so accidental
changes to required keys, the version constant, or compatibility
expectations break this test.

Two perspectives:

- **Producer.** A child process for a parametric and a fixed
  benchmark must emit a JSONL row that contains the canonical
  required keys plus today's optional keys, with `schema_version`
  matching `Schema.schemaVersion`.
- **Consumer.** `parseChildRow` and `parseFixedChildRow` must accept
  rows with unknown extra fields, accept rows with missing
  optional fields, reject rows with missing required fields, and
  reject rows whose `schema_version` is newer than the reader.
-/

open LeanBench

namespace LeanBench.Test.Schema

/-- A trivial parametric benchmark. The body just returns `n`; we're
    pinning the schema, not the workload. -/
def schemaProbe (n : Nat) : UInt64 := n.toUInt64

setup_benchmark schemaProbe n => n + 1 where {
  paramCeiling := 4
  paramFloor := 0
  maxSecondsPerCall := 1.0
}

/-- A fixed-benchmark counterpart so the fixed-emit path is exercised
    by `verify`. Wrapped in `Unit →` per issue #54. -/
def schemaFixedProbe : Unit → UInt64 := fun () => 7

setup_fixed_benchmark schemaFixedProbe where { repeats := 1, warmup := false }

end LeanBench.Test.Schema

private def schemaProbeName : Lean.Name := `LeanBench.Test.Schema.schemaProbe
private def schemaFixedProbeName : Lean.Name := `LeanBench.Test.Schema.schemaFixedProbe

private def containsSub := LeanBench.Cli.containsSub

/-- Spawn the running binary in `_child` mode and return its stdout. -/
private def spawnChild (args : List String) : IO (UInt32 × String) := do
  let exe := (← IO.appPath).toString
  let child ← IO.Process.spawn {
    cmd := exe
    args := args.toArray
    stdout := .piped
    stderr := .piped
    stdin := .null
  }
  let stdout ← child.stdout.readToEnd
  let exit ← child.wait
  return (exit, stdout.trimAscii.toString)

/-- Look up a JSON object's key set, sorted ascending so the
    fixture-comparison order is deterministic. -/
private def objKeys (j : Lean.Json) : Array String :=
  match j with
  | .obj kvs =>
    let xs : Array String := kvs.toArray.map Prod.fst
    xs.qsort (· < ·)
  | _ => #[]

/-- Assert that every key in `required` is present in `actual`.
    Returns the missing key names, if any. -/
private def missingKeys (actual : Array String) (required : Array String) :
    Array String :=
  required.filter (fun k => !actual.contains k)

private def expect (label : String) (cond : Bool) : IO UInt32 := do
  if cond then return 0
  IO.eprintln s!"FAIL: {label}"
  return 1

/-! ## Producer-side: an emitted row carries the documented keys -/

/-- Sort an array of strings ascending. Local helper so the
    expected-key fixtures below stay readable. -/
private def sortKeys (xs : Array String) : Array String := xs.qsort (· < ·)

/-- The exact set of keys today's parametric writer emits. Any
    additional optional field landing in #6/#9/#11 must update both
    this fixture and `Schema.optionalParametricKeys`/
    `optionalCommonKeys`, and the producer test below catches
    missing edits. -/
private def expectedParametricKeys : Array String := sortKeys (
  Schema.requiredCommonKeys ++ Schema.requiredParametricKeys ++
  Schema.optionalCommonKeys ++ Schema.optionalParametricKeys)

/-- The exact set of keys today's fixed writer emits. -/
private def expectedFixedKeys : Array String := sortKeys (
  Schema.requiredCommonKeys ++ Schema.requiredFixedKeys ++
  Schema.optionalCommonKeys)

/-- Spawn the child for a parametric run and check the resulting
    JSONL row's keys against the canonical fixture. -/
def testParametricEmitKeys : IO UInt32 := do
  let (exit, line) ← spawnChild
    ["_child", "--bench", schemaProbeName.toString (escape := false),
     "--param", "1", "--target-nanos", "1000000"]
  if exit != 0 then
    IO.eprintln s!"parametric child exited {exit}; stdout: {line}"
    return 1
  match Lean.Json.parse line with
  | .error e =>
    IO.eprintln s!"parametric row failed to parse: {e}\nrow: {line}"
    return 1
  | .ok j =>
    let actual := objKeys j
    -- Pin the exact emitted-key set so silently dropping or adding
    -- a field shows up in the diff.
    unless actual == expectedParametricKeys do
      IO.eprintln s!"parametric row keys mismatch:\n  got      {actual}\n  expected {expectedParametricKeys}"
      return 1
    -- `schema_version` must equal the constant.
    match j.getObjValAs? Nat "schema_version" with
    | .ok v =>
      unless v == Schema.schemaVersion do
        IO.eprintln s!"emitted schema_version={v}, expected {Schema.schemaVersion}"
        return 1
    | .error _ =>
      IO.eprintln "parametric row missing schema_version"
      return 1
    -- `kind` must be `"parametric"` (the v1 contract).
    match j.getObjValAs? String "kind" with
    | .ok k =>
      unless k == Schema.kindParametric do
        IO.eprintln s!"emitted kind={k}, expected {Schema.kindParametric}"
        return 1
    | .error _ =>
      IO.eprintln "parametric row missing kind discriminator"
      return 1
    -- `status` must be one of the documented status strings.
    match j.getObjValAs? String "status" with
    | .ok s =>
      unless Schema.statusStrings.contains s do
        IO.eprintln s!"emitted status={s}, not in documented set {Schema.statusStrings}"
        return 1
    | .error _ =>
      IO.eprintln "parametric row missing status"
      return 1
    -- `env` must be a JSON object whose key set matches `Schema.envKeys`.
    match j.getObjVal? "env" with
    | .error _ =>
      IO.eprintln "parametric row missing env (issue #11: env must always be emitted)"
      return 1
    | .ok envJson =>
      let envActual := objKeys envJson
      let envExpected := sortKeys Schema.envKeys
      unless envActual == envExpected do
        IO.eprintln s!"env key set mismatch:\n  got      {envActual}\n  expected {envExpected}"
        return 1
    return 0

def testFixedEmitKeys : IO UInt32 := do
  let (exit, line) ← spawnChild
    ["_child", "--bench", schemaFixedProbeName.toString (escape := false),
     "--fixed", "--repeat-index", "0"]
  if exit != 0 then
    IO.eprintln s!"fixed child exited {exit}; stdout: {line}"
    return 1
  match Lean.Json.parse line with
  | .error e =>
    IO.eprintln s!"fixed row failed to parse: {e}\nrow: {line}"
    return 1
  | .ok j =>
    let actual := objKeys j
    unless actual == expectedFixedKeys do
      IO.eprintln s!"fixed row keys mismatch:\n  got      {actual}\n  expected {expectedFixedKeys}"
      return 1
    -- `kind == "fixed"` is mandatory on the fixed side.
    match j.getObjValAs? String "kind" with
    | .ok k =>
      unless k == Schema.kindFixed do
        IO.eprintln s!"emitted kind={k}, expected {Schema.kindFixed}"
        return 1
    | .error _ =>
      IO.eprintln "fixed row missing kind discriminator"
      return 1
    match j.getObjVal? "env" with
    | .error _ =>
      IO.eprintln "fixed row missing env (issue #11: env must always be emitted)"
      return 1
    | .ok envJson =>
      let envActual := objKeys envJson
      let envExpected := sortKeys Schema.envKeys
      unless envActual == envExpected do
        IO.eprintln s!"fixed env key set mismatch:\n  got      {envActual}\n  expected {envExpected}"
        return 1
    return 0

/-! ## Producer-side: pin the canonical key sets

If `Schema.requiredCommonKeys` etc. change, this test catches it
before any external tool that depends on the wire format does.
Adding a new key here is a one-line edit; removing a required key
needs a `schema_version` bump. -/

def testCanonicalKeyConstants : IO UInt32 := do
  let okCommon :=
    Schema.requiredCommonKeys ==
      #["schema_version", "kind", "function", "status", "total_nanos"]
  let okParametric :=
    Schema.requiredParametricKeys == #["param", "inner_repeats"]
  let okFixed :=
    Schema.requiredFixedKeys == #["repeat_index", "inner_repeats"]
  let okOptCommon :=
    Schema.optionalCommonKeys ==
      #["result_hash", "error", "env", "alloc_bytes", "peak_rss_kb"]
  let okOptParametric :=
    Schema.optionalParametricKeys == #["per_call_nanos", "cache_mode"]
  let okEnvKeys :=
    Schema.envKeys ==
      #["lean_version", "lean_toolchain", "platform_target",
        "os", "arch", "cpu_model", "cpu_cores", "hostname",
        "exe_name", "lean_bench_version",
        "git_commit", "git_dirty",
        "timestamp_unix_ms", "timestamp_iso"]
  let okStatus :=
    Schema.statusStrings ==
      #["ok", "timed_out", "killed_at_cap", "error"]
  let okVersion := Schema.schemaVersion == 1
  let okKindStrings :=
    Schema.kindParametric == "parametric" ∧ Schema.kindFixed == "fixed"
  expect "canonical key sets match docs"
    (okCommon ∧ okParametric ∧ okFixed ∧ okOptCommon ∧
     okOptParametric ∧ okEnvKeys ∧ okStatus ∧ okVersion ∧ okKindStrings)

def testParseHexU64 : IO UInt32 := do
  let succeededWith (input : String) (expected : UInt64) : Bool :=
    match Schema.parseHexU64 input with
    | .ok actual => actual == expected
    | .error _ => false
  let failed (r : Except String UInt64) : Bool :=
    match r with
    | .error _ => true
    | .ok _ => false
  let valid :=
    succeededWith "0xdeadBEEF" 0xdeadbeef &&
    succeededWith "0XCAFEBABE" 0xcafebabe &&
    succeededWith "0xffffffffffffffff" 0xffffffffffffffff
  let invalid :=
    failed (Schema.parseHexU64 "deadbeef") &&
    failed (Schema.parseHexU64 "0x") &&
    failed (Schema.parseHexU64 "0xdeadbeeg") &&
    failed (Schema.parseHexU64 "0x10000000000000000")
  expect "parseHexU64 strict contract" (valid && invalid)

/-! ## Env capture (issue #11)

Exercise `RunEnv.capture` directly so the round-trip "capture →
encode → parse → match key set" works without relying on the child
process. Also pin the always-present invariants: `lean_version`,
`platform_target`, `os`, and `lean_bench_version` are derivable
from compile-time constants and must never collapse to empty
strings or `null`. -/

def testRunEnvCaptureKeyset : IO UInt32 := do
  let env ← RunEnv.capture
  let json := RunEnv.toJson env
  let actual := objKeys json
  let expected := sortKeys Schema.envKeys
  unless actual == expected do
    IO.eprintln s!"RunEnv.toJson key set mismatch:\n  got      {actual}\n  expected {expected}"
    return 1
  return 0

def testRunEnvAlwaysPresentFields : IO UInt32 := do
  let env ← RunEnv.capture
  -- Compile-time-derivable fields must never be empty.
  if env.leanVersion.isEmpty then
    IO.eprintln "RunEnv.leanVersion was empty"
    return 1
  if env.leanToolchain.isEmpty then
    IO.eprintln "RunEnv.leanToolchain was empty"
    return 1
  if env.os.isEmpty then
    IO.eprintln "RunEnv.os was empty"
    return 1
  if env.leanBenchVersion.isEmpty then
    IO.eprintln "RunEnv.leanBenchVersion was empty"
    return 1
  if env.timestampIso.isEmpty then
    IO.eprintln "RunEnv.timestampIso was empty"
    return 1
  -- ISO timestamp basic shape: 20 chars, ends in 'Z'.
  unless env.timestampIso.endsWith "Z" do
    IO.eprintln s!"RunEnv.timestampIso does not end in 'Z': {env.timestampIso}"
    return 1
  return 0

/-- Spawn this binary in `_host_probe` mode with `LEAN_BENCH_HOST`
    set to `value` (or removed when `none`) and return the hostname
    `RunEnv.capture` recorded, as JSON. -/
private def probeHost (value : Option String) : IO String := do
  let out ← IO.Process.output {
    cmd := (← IO.appPath).toString
    args := #["_host_probe"]
    env := #[(RunEnv.hostOverrideEnvVar, value)]
    stdin := .null }
  return out.stdout.trimAscii.toString

/-- `LEAN_BENCH_HOST` replaces the recorded hostname; an empty value
    records `null`; unset keeps the probe (here: whatever the machine
    reports, which must differ from the override sentinel). -/
def testRunEnvHostOverride : IO UInt32 := do
  let overridden ← probeHost (some "bench-host-override")
  unless overridden == "\"bench-host-override\"" do
    IO.eprintln s!"LEAN_BENCH_HOST not honoured: {overridden}"
    return 1
  let empty ← probeHost (some "")
  unless empty == "null" do
    IO.eprintln s!"empty LEAN_BENCH_HOST should record null: {empty}"
    return 1
  let unset ← probeHost none
  if unset == "\"bench-host-override\"" then
    IO.eprintln "unset LEAN_BENCH_HOST still overrode hostname"
    return 1
  unless RunEnv.resolveHostOverride none == none do
    IO.eprintln "resolveHostOverride none should defer to the probe"
    return 1
  return 0

/-- "Missing metadata is handled explicitly rather than silently
    omitted" — verify each best-effort field renders as JSON `null`
    rather than disappearing from the object when the underlying
    `Option` is `none`. We synthesize an `Env` with every probe
    nulled out and confirm the encoder still emits all
    `Schema.envKeys`. -/
def testRunEnvNullsForMissing : IO UInt32 := do
  let nullEnv : Env := {
    leanVersion := "x", leanToolchain := "y", platformTarget := "",
    os := "linux", arch := none, cpuModel := none, cpuCores := none,
    hostname := none, exeName := "test", leanBenchVersion := "0.1.0",
    gitCommit := none, gitDirty := none,
    timestampUnixMs := 0, timestampIso := "1970-01-01T00:00:00Z" }
  let json := RunEnv.toJson nullEnv
  let actual := objKeys json
  let expected := sortKeys Schema.envKeys
  unless actual == expected do
    IO.eprintln s!"null-env key set mismatch:\n  got      {actual}\n  expected {expected}"
    return 1
  -- Each previously-`none` field must encode as JSON `null`, not
  -- a missing key. Pin one nullable field per category — string
  -- (`cpu_model`), nat (`cpu_cores`), bool (`git_dirty`).
  let isNull (key : String) : Bool :=
    match json.getObjVal? key with
    | .ok Lean.Json.null => true
    | _                  => false
  unless isNull "cpu_model" ∧ isNull "cpu_cores" ∧ isNull "git_dirty" do
    IO.eprintln "null-env: expected nullable fields to encode as JSON null"
    return 1
  return 0

/-! ## Consumer-side: parse tolerance -/

def testParseAcceptsExtraKey : IO UInt32 := do
  -- A future version may add `alloc_bytes` (issue #6). Today's
  -- parser must ignore it rather than failing.
  let row :=
    "{\"schema_version\":1,\"kind\":\"parametric\",\"function\":\"foo.bar\"," ++
    "\"param\":42,\"inner_repeats\":1024,\"total_nanos\":3000000," ++
    "\"per_call_nanos\":2929.6875,\"result_hash\":\"0xdeadbeef\"," ++
    "\"status\":\"ok\",\"error\":null," ++
    "\"alloc_bytes\":12345,\"future_field\":\"hello\"}"
  match parseChildRow row with
  | .error e =>
    IO.eprintln s!"expected extra-key row to parse, got error: {e}"
    return 1
  | .ok dp =>
    expect s!"extra-key parametric row parses cleanly: {repr dp}"
      (dp.param == 42 ∧ dp.innerRepeats == 1024 ∧ dp.totalNanos == 3000000)

def testParseAcceptsMissingOptional : IO UInt32 := do
  -- Drop `result_hash` and `error` (both optional) and ensure the
  -- parser still succeeds.
  let row :=
    "{\"schema_version\":1,\"kind\":\"parametric\",\"function\":\"foo.bar\"," ++
    "\"param\":7,\"inner_repeats\":2,\"total_nanos\":1000," ++
    "\"per_call_nanos\":500.0,\"status\":\"ok\"}"
  match parseChildRow row with
  | .error e =>
    IO.eprintln s!"expected missing-optional row to parse, got error: {e}"
    return 1
  | .ok dp =>
    expect s!"missing-optional parametric row: {repr dp}"
      (dp.param == 7 ∧ dp.innerRepeats == 2 ∧ dp.totalNanos == 1000
        ∧ dp.resultHash == none ∧ dp.status == .ok)

def testParseRecomputesPerCallWhenAbsent : IO UInt32 := do
  -- `per_call_nanos` is documented as derived; readers MAY recompute
  -- it from `total_nanos / inner_repeats`. Pin that fallback.
  let row :=
    "{\"schema_version\":1,\"kind\":\"parametric\",\"function\":\"foo.bar\"," ++
    "\"param\":7,\"inner_repeats\":2,\"total_nanos\":1000," ++
    "\"status\":\"ok\"}"
  match parseChildRow row with
  | .error e =>
    IO.eprintln s!"missing-per_call row failed to parse: {e}"
    return 1
  | .ok dp =>
    -- 1000 / 2 = 500.0 exactly.
    expect s!"per_call recomputed: {dp.perCallNanos}" (dp.perCallNanos == 500.0)

def testParseRejectsFutureVersion : IO UInt32 := do
  -- `schema_version > Schema.schemaVersion` must fail with a
  -- message that names the unsupported version. Silent best-effort
  -- reads of newer rows would silently corrupt downstream analysis.
  let row :=
    "{\"schema_version\":99,\"kind\":\"parametric\",\"function\":\"foo.bar\"," ++
    "\"param\":1,\"inner_repeats\":1,\"total_nanos\":1," ++
    "\"per_call_nanos\":1.0,\"status\":\"ok\"}"
  match parseChildRow row with
  | .ok dp =>
    IO.eprintln s!"expected future-version row to fail, got {repr dp}"
    return 1
  | .error msg =>
    expect s!"future-version error mentions '99': {msg}"
      (containsSub msg "99")

/-! ## Fixed-row consumer-side mirrors -/

def testFixedParseAcceptsExtraKey : IO UInt32 := do
  let row :=
    "{\"schema_version\":1,\"kind\":\"fixed\",\"function\":\"foo.bar\"," ++
    "\"repeat_index\":0,\"inner_repeats\":1,\"total_nanos\":1234567," ++
    "\"result_hash\":\"0xcafe\"," ++
    "\"status\":\"ok\",\"error\":null,\"alloc_bytes\":42}"
  match parseFixedChildRow row with
  | .error e =>
    IO.eprintln s!"fixed extra-key row failed to parse: {e}"
    return 1
  | .ok dp =>
    expect s!"fixed extra-key parses: {repr dp}"
      (dp.repeatIndex == 0 ∧ dp.totalNanos == 1234567 ∧ dp.status == .ok)

def testFixedParseRejectsFutureVersion : IO UInt32 := do
  let row :=
    "{\"schema_version\":42,\"kind\":\"fixed\",\"function\":\"foo.bar\"," ++
    "\"repeat_index\":0,\"inner_repeats\":1,\"total_nanos\":1,\"status\":\"ok\"}"
  match parseFixedChildRow row with
  | .ok dp =>
    IO.eprintln s!"expected fixed future-version row to fail, got {repr dp}"
    return 1
  | .error msg =>
    expect s!"fixed future-version mentions '42': {msg}" (containsSub msg "42")

def testFixedParseAcceptsMissingOptional : IO UInt32 := do
  -- Drop `result_hash` and `error`. `kind`, `inner_repeats` stay
  -- — both are required for the fixed parser.
  let row :=
    "{\"schema_version\":1,\"kind\":\"fixed\",\"function\":\"foo.bar\"," ++
    "\"repeat_index\":2,\"inner_repeats\":1,\"total_nanos\":99,\"status\":\"ok\"}"
  match parseFixedChildRow row with
  | .error e =>
    IO.eprintln s!"fixed missing-optional row failed: {e}"
    return 1
  | .ok dp =>
    expect s!"fixed missing-optional parses: {repr dp}"
      (dp.repeatIndex == 2 ∧ dp.totalNanos == 99 ∧ dp.resultHash == none)

/-! ## Negative coverage: missing required fields, wrong kind, old version -/

/-- Helper: assert that `parseChildRow` rejects `row` and that the
    error message mentions `expectedSubstring`. -/
private def expectParseError (row expectedSubstring label : String) :
    IO UInt32 := do
  match parseChildRow row with
  | .ok dp =>
    IO.eprintln s!"FAIL ({label}): expected parse error, got {repr dp}"
    return 1
  | .error msg =>
    if containsSub msg expectedSubstring then return 0
    else
      IO.eprintln s!"FAIL ({label}): expected error mentioning '{expectedSubstring}', got: {msg}"
      return 1

private def expectFixedParseError (row expectedSubstring label : String) :
    IO UInt32 := do
  match parseFixedChildRow row with
  | .ok dp =>
    IO.eprintln s!"FAIL ({label}): expected parse error, got {repr dp}"
    return 1
  | .error msg =>
    if containsSub msg expectedSubstring then return 0
    else
      IO.eprintln s!"FAIL ({label}): expected error mentioning '{expectedSubstring}', got: {msg}"
      return 1

/-- A canonical valid parametric row, used as the basis for "drop
    one required key" negative tests. -/
private def baseValidParametricRow : String :=
  "{\"schema_version\":1,\"kind\":\"parametric\",\"function\":\"foo.bar\"," ++
  "\"param\":1,\"inner_repeats\":1,\"total_nanos\":1," ++
  "\"per_call_nanos\":1.0,\"result_hash\":null," ++
  "\"status\":\"ok\",\"error\":null}"

private def baseValidFixedRow : String :=
  "{\"schema_version\":1,\"kind\":\"fixed\",\"function\":\"foo.bar\"," ++
  "\"repeat_index\":0,\"inner_repeats\":1,\"total_nanos\":1,\"result_hash\":null," ++
  "\"status\":\"ok\",\"error\":null}"

def testParseRejectsExplicitOldVersion : IO UInt32 :=
  expectParseError
    "{\"schema_version\":0,\"kind\":\"parametric\",\"function\":\"foo.bar\",\"param\":1,\"inner_repeats\":1,\"total_nanos\":1,\"status\":\"ok\"}"
    "0" "parse.explicitOldVersion"

def testParseRejectsMissingVersion : IO UInt32 :=
  expectParseError
    "{\"kind\":\"parametric\",\"function\":\"foo.bar\",\"param\":3,\"inner_repeats\":4,\"total_nanos\":12,\"per_call_nanos\":3.0,\"status\":\"ok\"}"
    "schema_version" "parse.missingVersion"

def testFixedParseRejectsExplicitOldVersion : IO UInt32 :=
  expectFixedParseError
    "{\"schema_version\":0,\"kind\":\"fixed\",\"function\":\"foo.bar\",\"repeat_index\":0,\"inner_repeats\":1,\"total_nanos\":1,\"status\":\"ok\"}"
    "0" "fixed.explicitOldVersion"

def testFixedParseRejectsMissingVersion : IO UInt32 :=
  expectFixedParseError
    "{\"kind\":\"fixed\",\"function\":\"foo.bar\",\"repeat_index\":0,\"inner_repeats\":1,\"total_nanos\":1,\"status\":\"ok\"}"
    "schema_version" "fixed.missingVersion"

def testParseRejectsWrongKind : IO UInt32 :=
  -- A `kind:"fixed"` row must be rejected by the parametric parser.
  expectParseError
    "{\"schema_version\":1,\"kind\":\"fixed\",\"function\":\"foo.bar\",\"param\":1,\"inner_repeats\":1,\"total_nanos\":1,\"status\":\"ok\"}"
    "kind" "parse.wrongKind"

def testFixedParseRejectsWrongKind : IO UInt32 :=
  -- Symmetric: `kind:"parametric"` (or missing, which defaults to
  -- parametric) must not parse via the fixed parser.
  expectFixedParseError
    "{\"schema_version\":1,\"kind\":\"parametric\",\"function\":\"foo.bar\",\"repeat_index\":0,\"inner_repeats\":1,\"total_nanos\":1,\"status\":\"ok\"}"
    "kind" "fixed.wrongKind"

def testFixedParseRejectsMissingKind : IO UInt32 :=
  -- Missing `kind` is rejected on both parsers.
  expectFixedParseError
    "{\"schema_version\":1,\"function\":\"foo.bar\",\"repeat_index\":0,\"inner_repeats\":1,\"total_nanos\":1,\"status\":\"ok\"}"
    "kind" "fixed.missingKind"

/-- Drop each required field individually from a known-good
    parametric row and assert the parser refuses each variant. The
    fixture used for `Lean.Json` munging is built up below. -/
def testParseRejectsMissingRequired : IO UInt32 := do
  let droppers : List (String × String) :=
    [ ("\"function\":\"foo.bar\",", "function")
    , ("\"param\":1,",              "param")
    , ("\"inner_repeats\":1,",      "inner_repeats")
    , ("\"total_nanos\":1,",        "total_nanos")
    , ("\"status\":\"ok\",",        "status") ]
  for (substr, fieldName) in droppers do
    -- Build a row missing exactly this required field.
    let parts := baseValidParametricRow.splitOn substr
    if parts.length != 2 then
      IO.eprintln s!"FAIL: expected unique occurrence of '{substr}' in fixture"
      return 1
    let mutilated := String.intercalate "" parts
    match parseChildRow mutilated with
    | .ok dp =>
      IO.eprintln s!"FAIL (parse.missing.{fieldName}): expected parse failure, got {repr dp}"
      return 1
    | .error _ => pure ()
  return 0

def testFixedParseRejectsMissingRequired : IO UInt32 := do
  let droppers : List (String × String) :=
    [ ("\"function\":\"foo.bar\",", "function")
    , ("\"repeat_index\":0,",       "repeat_index")
    , ("\"inner_repeats\":1,",      "inner_repeats")
    , ("\"total_nanos\":1,",        "total_nanos")
    , ("\"status\":\"ok\",",        "status") ]
  for (substr, fieldName) in droppers do
    let parts := baseValidFixedRow.splitOn substr
    if parts.length != 2 then
      IO.eprintln s!"FAIL: expected unique occurrence of '{substr}' in fixed fixture"
      return 1
    let mutilated := String.intercalate "" parts
    match parseFixedChildRow mutilated with
    | .ok dp =>
      IO.eprintln s!"FAIL (fixed.missing.{fieldName}): expected parse failure, got {repr dp}"
      return 1
    | .error _ => pure ()
  return 0

/-! ## Memory metrics (issue #6) -/

/-- Round-trip: a parametric row carrying explicit `alloc_bytes` and
    `peak_rss_kb` numeric values must parse back into the optional
    `Option Nat` fields on `DataPoint`. -/
def testParseAcceptsMemoryMetrics : IO UInt32 := do
  let row :=
    "{\"schema_version\":1,\"kind\":\"parametric\",\"function\":\"foo.bar\"," ++
    "\"param\":1,\"inner_repeats\":1,\"total_nanos\":1," ++
    "\"per_call_nanos\":1.0,\"status\":\"ok\"," ++
    "\"alloc_bytes\":12345,\"peak_rss_kb\":67890}"
  match parseChildRow row with
  | .error e =>
    IO.eprintln s!"row with memory metrics failed to parse: {e}"
    return 1
  | .ok dp =>
    expect s!"alloc_bytes/peak_rss_kb landed: {repr dp}"
      (dp.allocBytes == some 12345 ∧ dp.peakRssKb == some 67890)

/-- Symmetric round-trip on the fixed parser. -/
def testFixedParseAcceptsMemoryMetrics : IO UInt32 := do
  let row :=
    "{\"schema_version\":1,\"kind\":\"fixed\",\"function\":\"foo.bar\"," ++
    "\"repeat_index\":0,\"inner_repeats\":1,\"total_nanos\":1,\"status\":\"ok\"," ++
    "\"alloc_bytes\":42,\"peak_rss_kb\":100}"
  match parseFixedChildRow row with
  | .error e =>
    IO.eprintln s!"fixed row with memory metrics failed to parse: {e}"
    return 1
  | .ok dp =>
    expect s!"fixed alloc_bytes/peak_rss_kb landed: {repr dp}"
      (dp.allocBytes == some 42 ∧ dp.peakRssKb == some 100)

/-- An explicit `null` for either field must round-trip as `none`,
    matching the platform-unsupported emission. -/
def testParseTolerantToMemoryNulls : IO UInt32 := do
  let row :=
    "{\"schema_version\":1,\"kind\":\"parametric\",\"function\":\"foo.bar\"," ++
    "\"param\":1,\"inner_repeats\":1,\"total_nanos\":1," ++
    "\"per_call_nanos\":1.0,\"status\":\"ok\"," ++
    "\"alloc_bytes\":null,\"peak_rss_kb\":null}"
  match parseChildRow row with
  | .error e =>
    IO.eprintln s!"row with null memory metrics failed to parse: {e}"
    return 1
  | .ok dp =>
    expect s!"null memory metrics → none: {repr dp}"
      (dp.allocBytes == none ∧ dp.peakRssKb == none)

/-! ## Driver -/

def runTests : IO UInt32 := do
  for (label, t) in
    [ ("canonicalKeyConstants",      testCanonicalKeyConstants)
    , ("parseHexU64",                testParseHexU64)
    , ("env.captureKeyset",          testRunEnvCaptureKeyset)
    , ("env.alwaysPresent",          testRunEnvAlwaysPresentFields)
    , ("env.nullsForMissing",        testRunEnvNullsForMissing)
    , ("env.hostOverride",           testRunEnvHostOverride)
    , ("emit.parametric",            testParametricEmitKeys)
    , ("emit.fixed",                 testFixedEmitKeys)
    , ("parse.extraKey",             testParseAcceptsExtraKey)
    , ("parse.missingOptional",      testParseAcceptsMissingOptional)
    , ("parse.recomputesPerCall",    testParseRecomputesPerCallWhenAbsent)
    , ("parse.futureVersionRejected",testParseRejectsFutureVersion)
    , ("parse.explicitOldVersion",   testParseRejectsExplicitOldVersion)
    , ("parse.missingVersion",       testParseRejectsMissingVersion)
    , ("parse.wrongKind",            testParseRejectsWrongKind)
    , ("parse.missingRequired",      testParseRejectsMissingRequired)
    , ("fixed.extraKey",             testFixedParseAcceptsExtraKey)
    , ("fixed.futureVersionRejected",testFixedParseRejectsFutureVersion)
    , ("fixed.explicitOldVersion",   testFixedParseRejectsExplicitOldVersion)
    , ("fixed.missingVersion",       testFixedParseRejectsMissingVersion)
    , ("fixed.missingOptional",      testFixedParseAcceptsMissingOptional)
    , ("fixed.wrongKind",            testFixedParseRejectsWrongKind)
    , ("fixed.missingKind",          testFixedParseRejectsMissingKind)
    , ("fixed.missingRequired",      testFixedParseRejectsMissingRequired)
    , ("parse.memoryMetrics",        testParseAcceptsMemoryMetrics)
    , ("fixed.memoryMetrics",        testFixedParseAcceptsMemoryMetrics)
    , ("parse.memoryNulls",          testParseTolerantToMemoryNulls) ]
  do
    let code ← t
    if code != 0 then
      IO.eprintln s!"FAIL: {label}"
      return code
    IO.println s!"  ok  {label}"
  IO.println "schema tests passed"
  return 0

/-- The same compiled binary acts as parent (test driver) and child
    (the `_child` first arg distinguishes them). The parametric and
    fixed emit-side tests spawn this binary in child mode against
    `schemaProbe` / `schemaFixedProbe`. -/
def main (args : List String) : IO UInt32 :=
  match args with
  | "_child" :: _ => LeanBench.Cli.dispatch args
  | "_probe_floor" :: _ => LeanBench.Cli.dispatch args
  | "_host_probe" :: _ => do
    let env ← RunEnv.capture
    IO.println (match env.hostname with
      | some h => Lean.Json.compress (.str h)
      | none   => "null")
    return 0
  | _ => runTests
