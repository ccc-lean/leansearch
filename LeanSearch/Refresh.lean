import Lean.Data.Json
import LeanSearch.Fetch
import LeanSearch.Url

/-!
# 重新檢查已收的頁面

爬過的頁面要更新時，不必整個重爬：對每份文件發一次條件請求
（`If-None-Match` 帶上次的 ETag、`If-Modified-Since` 帶上次的 Last-Modified）。

- 304 Not Modified、或內容跟上次一樣：沒變。
- 200 且內容不同：輸出新版文件（id 不變），之後用 `index --add` 加進索引。
- 404、410，或頁面變成 noindex：記成刪除，之後用 `--delete-file` 從索引刪掉。
- 其他錯誤：先不動，下次再試。

同一個主機兩次請求之間隔 `delayMs`。這裡只重抓已經收過的網址，不重讀 robots.txt。
-/

namespace LeanSearch
open Lean

inductive RefreshResult where
  | unchanged
  /-- 內容有變；`contentChanged = false` 表示只有 ETag/Last-Modified 變了。 -/
  | changed (d : Doc) (contentChanged : Bool)
  | gone (why : String)
  | failed (why : String)
  deriving Inhabited

private def metaStr? (d : Doc) (k : String) : Option String :=
  match d.extra.getObjValAs? String k with
  | .ok s => if s.isEmpty then none else some s
  | .error _ => none

/-- 條件請求的標頭。 -/
def conditionalHeaders (d : Doc) : Array String :=
  (match metaStr? d "etag" with | some e => #[s!"If-None-Match: {e}"] | none => #[]) ++
  (match metaStr? d "lastModified" with | some l => #[s!"If-Modified-Since: {l}"] | none => #[])

def refreshOne (fetch : Fetcher) (d : Doc) : IO RefreshResult := do
  let r ← fetch d.url (conditionalHeaders d)
  if let some e := r.error then return .failed e
  if r.status == 304 then return .unchanged
  if r.status == 404 || r.status == 410 then return .gone s!"HTTP {r.status}"
  unless r.ok do return .failed s!"HTTP {r.status}"
  let some page := responseToPage r | return .failed s!"內容型別 {r.contentType}"
  if page.noindex then return .gone "noindex"
  let nd := { page.doc with id := d.id }
  let contentChanged := nd.title != d.title || nd.body != d.body
  let validatorsChanged := metaStr? nd "etag" != metaStr? d "etag" ||
    metaStr? nd "lastModified" != metaStr? d "lastModified"
  if contentChanged || validatorsChanged then return .changed nd contentChanged
  return .unchanged

structure RefreshStats where
  checked : Nat := 0
  unchanged : Nat := 0
  changed : Nat := 0
  /-- 內容沒變，只更新了 ETag/Last-Modified。 -/
  touched : Nat := 0
  gone : Nat := 0
  failed : Nat := 0
  deriving Inhabited, Repr, BEq

structure RefreshEnv where
  fetch : Fetcher
  emit : Doc → IO Unit
  gone : String → IO Unit
  log : String → IO Unit := fun _ => pure ()
  sleepMs : Nat → IO Unit := fun ms => IO.sleep ms.toUInt32
  nowMs : IO Nat := IO.monoMsNow

/-- 依序重新檢查文件（同主機之間隔 `delayMs`），最多 `maxDocs` 份。 -/
def refreshDocs (env : RefreshEnv) (docs : Array Doc) (delayMs : Nat := 1000)
    (maxDocs : Nat := 1000000) : IO RefreshStats := do
  let mut st : RefreshStats := {}
  let mut last : Std.HashMap String Nat := {}
  for d in docs do
    if st.checked ≥ maxDocs then break
    let host := ((Url.parse? d.url).map (·.host)).getD ""
    if let some t := last[host]? then
      let now ← env.nowMs
      if now < t + delayMs then env.sleepMs (t + delayMs - now)
    let res ← refreshOne env.fetch d
    last := last.insert host (← env.nowMs)
    st := { st with checked := st.checked + 1 }
    match res with
    | .unchanged => st := { st with unchanged := st.unchanged + 1 }
    | .changed nd c =>
      env.emit nd
      env.log s!"{if c then "更新" else "只更新 ETag"}：{d.url}"
      st := if c then { st with changed := st.changed + 1 } else { st with touched := st.touched + 1 }
    | .gone why =>
      env.gone d.id
      env.log s!"刪除（{why}）：{d.url}"
      st := { st with gone := st.gone + 1 }
    | .failed why =>
      env.log s!"失敗（{why}）：{d.url}"
      st := { st with failed := st.failed + 1 }
  return st

end LeanSearch
