import Lean.Data.Json
import Std.Data.HashSet
import LeanSearch.Fetch
import LeanSearch.Filter

/-!
# GitHub 轉接器

用 GitHub 的搜尋 API 列出 repo，再從 `raw.githubusercontent.com` 抓 README 和
`lean-toolchain`，轉成標準文件（JSONL）。

- **搜尋條件**：`query` 是 GitHub 搜尋語法，例如 `language:Lean`、`topic:lean4 stars:>=10`。
- **一千筆上限**：GitHub 一個查詢最多給 1000 筆。超過時把建立日期（`created:`）的範圍
  對半切，直到每段不超過 1000 筆，所以三萬多個 Lean repo 也能全部列出來。
- **速率限制**：搜尋 API 有 token 時每分鐘 30 次，沒有時 10 次。每次搜尋之間隔
  `searchDelayMs`；碰到 403/429 就等一會再試。token 從環境變數（預設 `GITHUB_TOKEN`）讀，
  只送給 API，不送給 raw。
- **Lean 4 / Lean 3**：有 `lean-toolchain` 的當 Lean 4，有 `leanpkg.toml` 的當 Lean 3。
- **續抓**：狀態（還沒處理的日期範圍、目前範圍抓到第幾頁、看過的 repo）可以存檔。
-/

namespace LeanSearch
open Lean

/-! ## 日期（只算到「日」） -/

/-- 西元日期轉成從 1970-01-01 起算的天數（Howard Hinnant 的演算法）。 -/
def daysFromCivil (y m d : Int) : Int :=
  let y := if m ≤ 2 then y - 1 else y
  let era := (if y ≥ 0 then y else y - 399) / 400
  let yoe := y - era * 400
  let mp := (m + 9) % 12
  let doy := (153 * mp + 2) / 5 + d - 1
  let doe := yoe * 365 + yoe / 4 - yoe / 100 + doy
  era * 146097 + doe - 719468

def civilFromDays (z : Int) : Int × Int × Int :=
  let z := z + 719468
  let era := (if z ≥ 0 then z else z - 146096) / 146097
  let doe := z - era * 146097
  let yoe := (doe - doe / 1460 + doe / 36524 - doe / 146096) / 365
  let y := yoe + era * 400
  let doy := doe - (365 * yoe + yoe / 4 - yoe / 100)
  let mp := (5 * doy + 2) / 153
  let d := doy - (153 * mp + 2) / 5 + 1
  let m := if mp < 10 then mp + 3 else mp - 9
  ((if m ≤ 2 then y + 1 else y), m, d)

/-- 解析 `YYYY-MM-DD`。 -/
def parseDay? (s : String) : Option Int := do
  match s.trimAscii.toString.splitOn "-" with
  | [y, m, d] =>
    let y ← y.toNat?; let m ← m.toNat?; let d ← d.toNat?
    if m < 1 || m > 12 || d < 1 || d > 31 then none
    else some (daysFromCivil y m d)
  | _ => none

private def pad2 (n : Int) : String := if n < 10 then s!"0{n}" else toString n

def formatDay (z : Int) : String :=
  let (y, m, d) := civilFromDays z
  s!"{y}-{pad2 m}-{pad2 d}"

/-! ## 設定 -/

structure GhConfig where
  /-- GitHub 搜尋語法，例如 `language:Lean`。 -/
  query : String := ""
  /-- 依建立日期切段的範圍；`createdTo` 空的話用今天。 -/
  createdFrom : String := "2008-01-01"
  createdTo : String := ""
  /-- 最多收幾個 repo。 -/
  maxRepos : Nat := 1000000
  perPage : Nat := 100
  fetchReadme : Bool := true
  readmeNames : Array String :=
    #["README.md", "readme.md", "Readme.md", "README", "README.markdown", "README.rst",
      "README.org", "README.txt"]
  /-- README 最多留幾個字元（超過的截掉）。 -/
  readmeMaxChars : Nat := 100000
  /-- 看 `lean-toolchain` / `leanpkg.toml` 判斷 Lean 4 或 Lean 3。 -/
  detectLean : Bool := false
  skipForks : Bool := true
  skipArchived : Bool := false
  /-- 兩次搜尋請求的間隔。有 token 時每分鐘 30 次，所以預設 2.1 秒。 -/
  searchDelayMs : Nat := 2100
  /-- 每個 raw 檔案請求前等多久。 -/
  rawDelayMs : Nat := 50
  /-- 同時抓幾個 repo 的 README。 -/
  concurrency : Nat := 4
  tokenEnv : String := "GITHUB_TOKEN"
  apiBase : String := "https://api.github.com"
  rawBase : String := "https://raw.githubusercontent.com"
  /-- 被限速或伺服器錯誤時最多重試幾次。 -/
  maxRetries : Nat := 8
  /-- 一個查詢最多拿得到幾筆（GitHub 是 1000）；測試時可以調小。 -/
  maxPerQuery : Nat := 1000
  filter : DocFilter := {}
  deriving Inhabited, Repr

private def getOr {α} [FromJson α] (j : Json) (k : String) (d : α) : Except String α :=
  match j.getObjVal? k with
  | .ok v => fromJson? v |>.mapError (s!"{k}：" ++ ·)
  | .error _ => .ok d

def GhConfig.fromJson? (j : Json) : Except String GhConfig := do
  let d : GhConfig := {}
  let c : GhConfig := {
    query := ← getOr j "query" d.query
    createdFrom := ← getOr j "createdFrom" d.createdFrom
    createdTo := ← getOr j "createdTo" d.createdTo
    maxRepos := ← getOr j "maxRepos" d.maxRepos
    perPage := ← getOr j "perPage" d.perPage
    fetchReadme := ← getOr j "fetchReadme" d.fetchReadme
    readmeNames := ← getOr j "readmeNames" d.readmeNames
    readmeMaxChars := ← getOr j "readmeMaxChars" d.readmeMaxChars
    detectLean := ← getOr j "detectLean" d.detectLean
    skipForks := ← getOr j "skipForks" d.skipForks
    skipArchived := ← getOr j "skipArchived" d.skipArchived
    searchDelayMs := ← getOr j "searchDelayMs" d.searchDelayMs
    rawDelayMs := ← getOr j "rawDelayMs" d.rawDelayMs
    concurrency := ← getOr j "concurrency" d.concurrency
    tokenEnv := ← getOr j "tokenEnv" d.tokenEnv
    apiBase := ← getOr j "apiBase" d.apiBase
    rawBase := ← getOr j "rawBase" d.rawBase
    maxRetries := ← getOr j "maxRetries" d.maxRetries
    maxPerQuery := ← getOr j "maxPerQuery" d.maxPerQuery
    filter := ← match j.getObjVal? "filter" with
      | .ok f => DocFilter.fromJson? f
      | .error _ => pure {} }
  if c.query.trimAscii.isEmpty then throw "query 不能是空的"
  if (parseDay? c.createdFrom).isNone then throw s!"createdFrom 不是日期：{c.createdFrom}"
  if !c.createdTo.isEmpty && (parseDay? c.createdTo).isNone then
    throw s!"createdTo 不是日期：{c.createdTo}"
  if c.perPage == 0 || c.perPage > 100 then throw "perPage 要在 1 到 100 之間"
  return c

/-! ## 搜尋 API -/

/-- 網址參數編碼（RFC 3986 unreserved 以外的都編碼，空白也編成 `%20`）。 -/
def percentEncode (s : String) : String := Id.run do
  let hex := "0123456789ABCDEF".toList.toArray
  let mut out := ""
  for b in s.toUTF8 do
    let c := Char.ofNat b.toNat
    if c.isAlphanum || c == '-' || c == '_' || c == '.' || c == '~' then out := out.push c
    else out := out.push '%' |>.push hex[b.toNat / 16]! |>.push hex[b.toNat % 16]!
  return out

private def hexVal? (c : Char) : Option Nat :=
  if c.isDigit then some (c.toNat - '0'.toNat)
  else if 'a' ≤ c && c ≤ 'f' then some (c.toNat - 'a'.toNat + 10)
  else if 'A' ≤ c && c ≤ 'F' then some (c.toNat - 'A'.toNat + 10)
  else none

/-- `percentEncode` 的反向（`+` 也當空白）。 -/
def percentDecode (s : String) : String := Id.run do
  let cs := s.toList.toArray
  let mut out : ByteArray := .empty
  let mut i := 0
  while i < cs.size do
    let c := cs[i]!
    if c == '%' && i + 2 < cs.size then
      match hexVal? cs[i+1]!, hexVal? cs[i+2]! with
      | some h, some l => out := out.push (h * 16 + l).toUInt8; i := i + 3; continue
      | _, _ => pure ()
    if c == '+' then out := out.push 32
    else out := out ++ c.toString.toUTF8
    i := i + 1
  return decodeUtf8Lossy out

/-- 取網址查詢字串裡的參數。 -/
def queryParam? (url : String) (k : String) : Option String := do
  let q ← (url.splitOn "?")[1]?
  for kv in q.splitOn "&" do
    match kv.splitOn "=" with
    | [a, b] => if a == k then return percentDecode b
    | _ => pure ()
  none

structure GhRepo where
  fullName : String
  htmlUrl : String := ""
  description : String := ""
  topics : Array String := #[]
  stars : Nat := 0
  forks : Nat := 0
  language : String := ""
  defaultBranch : String := "HEAD"
  createdAt : String := ""
  pushedAt : String := ""
  license : String := ""
  archived : Bool := false
  fork : Bool := false
  deriving Inhabited, Repr

private def jstr (j : Json) (k : String) : String :=
  match j.getObjValAs? String k with
  | .ok s => s
  | .error _ => ""

private def jnat (j : Json) (k : String) : Nat :=
  match j.getObjValAs? Nat k with
  | .ok n => n
  | .error _ => 0

private def jbool (j : Json) (k : String) : Bool :=
  match j.getObjValAs? Bool k with
  | .ok b => b
  | .error _ => false

def GhRepo.fromJson? (j : Json) : Except String GhRepo := do
  let full := jstr j "full_name"
  if full.isEmpty then throw "repo 缺少 full_name"
  let license := match j.getObjVal? "license" with
    | .ok l => jstr l "spdx_id"
    | .error _ => ""
  let branch := jstr j "default_branch"
  return {
    fullName := full
    htmlUrl := (let u := jstr j "html_url"; if u.isEmpty then s!"https://github.com/{full}" else u)
    description := jstr j "description"
    topics := (j.getObjValAs? (Array String) "topics").toOption.getD #[]
    stars := jnat j "stargazers_count"
    forks := jnat j "forks_count"
    language := jstr j "language"
    defaultBranch := if branch.isEmpty then "HEAD" else branch
    createdAt := jstr j "created_at"
    pushedAt := jstr j "pushed_at"
    license := if license == "NOASSERTION" then "" else license
    archived := jbool j "archived"
    fork := jbool j "fork" }

structure SearchPage where
  total : Nat
  incomplete : Bool
  repos : Array GhRepo
  deriving Inhabited

def parseSearchPage (body : String) : Except String SearchPage := do
  let j ← Json.parse body
  let items ← j.getObjValAs? (Array Json) "items"
  let repos ← items.mapM GhRepo.fromJson?
  return { total := jnat j "total_count", incomplete := jbool j "incomplete_results", repos }

/-- 一個查詢加上日期範圍。 -/
def sliceQuery (q : String) (lo hi : Int) : String :=
  s!"{q} created:{formatDay lo}..{formatDay hi}"

/-- 只收某天以後有 push 的 repo（增量更新用）。 -/
def sinceQuery (q : String) (day : String) : String := s!"{q} pushed:>={day}"

def searchUrl (cfg : GhConfig) (q : String) (page : Nat) : String :=
  s!"{cfg.apiBase}/search/repositories?q={percentEncode q}&sort=stars&order=desc" ++
  s!"&per_page={cfg.perPage}&page={page}"

/-! ## 狀態 -/

structure GhState where
  /-- 還沒處理的日期範圍（天數，含頭尾）。 -/
  ranges : Array (Int × Int) := #[]
  /-- 正在處理的範圍、下一頁、這段的總數。 -/
  current : Option (Int × Int × Nat × Nat) := none
  seen : Std.HashSet String := {}
  searches : Nat := 0
  emitted : Nat := 0
  skipped : Nat := 0
  deriving Inhabited

namespace GhState

def init (lo hi : Int) : GhState := { ranges := #[(lo, hi)] }

def done (s : GhState) : Bool := s.ranges.isEmpty && s.current.isNone

def toJson (s : GhState) : Json :=
  Json.mkObj [
    ("ranges", Json.arr (s.ranges.map fun (a, b) => Json.arr #[formatDay a, formatDay b])),
    ("current", match s.current with
      | none => Json.null
      | some (a, b, p, t) => Json.mkObj [("from", formatDay a), ("to", formatDay b),
          ("page", p), ("total", t)]),
    ("seen", Json.arr (s.seen.toArray.qsort (· < ·) |>.map Json.str)),
    ("searches", s.searches), ("emitted", s.emitted), ("skipped", s.skipped)]

private def day (s : String) : Except String Int :=
  match parseDay? s with
  | some d => .ok d
  | none => .error s!"不是日期：{s}"

def fromJson? (j : Json) : Except String GhState := do
  let rs ← j.getObjValAs? (Array (String × String)) "ranges"
  let ranges ← rs.mapM fun (a, b) => do return (← day a, ← day b)
  let current ← match j.getObjVal? "current" with
    | .ok Json.null | .error _ => pure none
    | .ok c => do
      pure (some (← day (← c.getObjValAs? String "from"), ← day (← c.getObjValAs? String "to"),
        ← c.getObjValAs? Nat "page", ← c.getObjValAs? Nat "total"))
  let seen ← j.getObjValAs? (Array String) "seen"
  return { ranges, current, seen := Std.HashSet.ofArray seen,
           searches := ← j.getObjValAs? Nat "searches",
           emitted := ← j.getObjValAs? Nat "emitted",
           skipped := (j.getObjValAs? Nat "skipped").toOption.getD 0 }

end GhState

/-! ## 執行 -/

structure GhEnv where
  fetch : Fetcher
  emit : Doc → IO Unit
  log : String → IO Unit := fun _ => pure ()
  /-- 只送給 API 的標頭（例如 token）。 -/
  apiHeaders : Array String := #[]
  checkpoint : GhState → IO Unit := fun _ => pure ()
  sleepMs : Nat → IO Unit := fun ms => IO.sleep ms.toUInt32
  nowMs : IO Nat := IO.monoMsNow

/-- 被限速或伺服器錯誤時要等多久（毫秒）；`none` 表示不用重試。 -/
def retryDelay (r : Response) (attempt : Nat) : Option Nat :=
  let backoff := min 60000 (1000 * 2 ^ attempt)
  if r.error.isSome then some backoff
  else if r.status == 403 || r.status == 429 then
    match (r.header? "retry-after").bind (·.trimAscii.toString.toNat?) with
    | some s => some (s * 1000 + 500)
    | none =>
      -- 次要限速（secondary rate limit）沒有 retry-after，至少等一分鐘
      if r.header? "x-ratelimit-remaining" == some "0" then some 60000
      else if r.body.toLower.contains "rate limit" then some 60000
      else none
  else if r.status ≥ 500 then some backoff
  else none

/-- 抓一個網址，需要時等待後重試。 -/
def fetchRetry (cfg : GhConfig) (env : GhEnv) (url : String) (hs : Array String) :
    IO Response := do
  let mut attempt := 0
  repeat
    let r ← env.fetch url hs
    match retryDelay r attempt with
    | some ms =>
      if attempt ≥ cfg.maxRetries then return r
      env.log s!"等 {ms / 1000} 秒再試（HTTP {r.status}）：{url}"
      env.sleepMs ms
      attempt := attempt + 1
    | none => return r
  return default

/-- 從 raw 抓 repo 裡的一個檔案。 -/
def rawUrl (cfg : GhConfig) (r : GhRepo) (path : String) : String :=
  s!"{cfg.rawBase}/{r.fullName}/{r.defaultBranch}/{path}"

/-- 取 `leanpkg.toml` 裡的 `lean_version`。 -/
def leanpkgVersion (toml : String) : String := Id.run do
  for line in toml.splitOn "\n" do
    let l := line.trimAscii.toString
    if l.startsWith "lean_version" then
      if let some v := (l.splitOn "=")[1]? then
        return v.trimAscii.toString.replace "\"" ""
  return ""

private def truncateChars (s : String) (n : Nat) : String :=
  if s.length ≤ n then s else String.ofList (s.toList.take n)

/-- repo 轉成文件。 -/
def repoDoc (r : GhRepo) (readme readmeName lean toolchain : String) : Doc :=
  let body := if readme.isEmpty then r.description
    else if r.description.isEmpty then readme else r.description ++ "\n\n" ++ readme
  let tags := r.topics ++ (if r.language.isEmpty then #[] else #[r.language.toLower])
  let tags := tags.foldl (fun acc t => if acc.contains t then acc else acc.push t) #[]
  let extra := Json.mkObj [
    ("source", "github"), ("description", r.description), ("stars", r.stars),
    ("forks", r.forks), ("language", r.language), ("license", r.license),
    ("createdAt", r.createdAt), ("pushedAt", r.pushedAt), ("defaultBranch", r.defaultBranch),
    ("archived", r.archived), ("fork", r.fork), ("readme", readmeName),
    ("lean", lean), ("toolchain", toolchain)]
  { id := s!"github:{r.fullName}", url := r.htmlUrl, title := r.fullName, body, tags, extra }

/-- 抓一個 repo 的 README 和 Lean 版本，轉成文件。 -/
def repoToDoc (cfg : GhConfig) (env : GhEnv) (r : GhRepo) : IO Doc := do
  let raw (path : String) : IO Response := do
    env.sleepMs cfg.rawDelayMs
    fetchRetry cfg env (rawUrl cfg r path) #[]
  let mut readme := ""
  let mut readmeName := ""
  if cfg.fetchReadme then
    for n in cfg.readmeNames do
      let resp ← raw n
      if resp.ok then
        readme := truncateChars resp.body cfg.readmeMaxChars
        readmeName := n
        break
  let mut lean := ""
  let mut toolchain := ""
  if cfg.detectLean then
    let tc ← raw "lean-toolchain"
    if tc.ok then
      lean := "4"; toolchain := tc.body.trimAscii.toString
    else
      let pk ← raw "leanpkg.toml"
      if pk.ok then
        lean := "3"; toolchain := leanpkgVersion pk.body
  return repoDoc r readme readmeName lean toolchain

/-- 執行 GitHub 轉接器，直到所有日期範圍都處理完或收滿 `maxRepos`。 -/
def runGitHub (cfg : GhConfig) (env : GhEnv) (st : GhState) : IO GhState := do
  let mut st := st
  let mut lastSearch : Option Nat := none
  while !st.done && st.emitted < cfg.maxRepos do
    -- 取出要處理的範圍和頁數
    let (lo, hi, page, knownTotal) ← match st.current with
      | some c => pure c
      | none => do
        let r := st.ranges.back!
        st := { st with ranges := st.ranges.pop }
        pure (r.1, r.2, 1, 0)
    if let some t := lastSearch then
      let now ← env.nowMs
      if now < t + cfg.searchDelayMs then env.sleepMs (t + cfg.searchDelayMs - now)
    let q := sliceQuery cfg.query lo hi
    let resp ← fetchRetry cfg env (searchUrl cfg q page) env.apiHeaders
    lastSearch := some (← env.nowMs)
    st := { st with searches := st.searches + 1 }
    unless resp.ok do
      let why := resp.error.getD s!"HTTP {resp.status}"
      throw <| IO.userError s!"搜尋失敗（{why}）：{q} 第 {page} 頁\n{truncateChars resp.body 300}"
    let sp ← match parseSearchPage resp.body with
      | .ok p => pure p
      | .error e => throw <| IO.userError s!"搜尋結果看不懂：{e}"
    let total := if page == 1 then sp.total else knownTotal
    -- 超過 1000 筆而且範圍不只一天：對半切，先處理前半段
    if page == 1 && total > cfg.maxPerQuery && lo < hi then
      let mid := (lo + hi) / 2
      env.log s!"{formatDay lo}..{formatDay hi} 有 {total} 筆，切成兩段"
      st := { st with ranges := st.ranges.push (mid + 1, hi) |>.push (lo, mid), current := none }
      continue
    if page == 1 then
      if total > cfg.maxPerQuery then
        env.log s!"警告：{formatDay lo} 一天就有 {total} 筆，只能拿到前 {cfg.maxPerQuery} 筆"
      env.log s!"{formatDay lo}..{formatDay hi}：{total} 筆"
    -- 先去掉看過的、fork、封存的，剩下的每 `concurrency` 個一批同時抓 README
    let mut cands : Array GhRepo := #[]
    for r in sp.repos do
      if st.seen.contains r.fullName then continue
      if (cfg.skipForks && r.fork) || (cfg.skipArchived && r.archived) then
        st := { st with seen := st.seen.insert r.fullName, skipped := st.skipped + 1 }
        continue
      cands := cands.push r
    let mut full := false
    let mut i := 0
    while i < cands.size do
      if st.emitted ≥ cfg.maxRepos then
        full := true
        break
      let n := min (max 1 cfg.concurrency) (cfg.maxRepos - st.emitted)
      let batch := cands.extract i (i + n)
      let tasks ← batch.mapM fun r => IO.asTask (repoToDoc cfg env r)
      for (r, t) in batch.zip tasks do
        let d ← IO.ofExcept (← IO.wait t)
        st := { st with seen := st.seen.insert r.fullName }
        if let some why := cfg.filter.check d then
          env.log s!"過濾掉（{why}）：{r.fullName}"
          st := { st with skipped := st.skipped + 1 }
          continue
        env.emit d
        st := { st with emitted := st.emitted + 1 }
      i := i + batch.size
    let lastPage := (min total cfg.maxPerQuery + cfg.perPage - 1) / cfg.perPage
    let more := page < lastPage && sp.repos.size == cfg.perPage
    -- 收滿時這頁還沒看完：下次從同一頁接著（看過的會跳過）
    st := { st with current :=
      if full then some (lo, hi, page, total)
      else if more then some (lo, hi, page + 1, total) else none }
    env.checkpoint st
  env.checkpoint st
  return st

end LeanSearch
