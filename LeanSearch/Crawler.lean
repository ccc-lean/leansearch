import Lean.Data.Json
import Std.Data.HashSet
import LeanSearch.Fetch
import LeanSearch.Robots
import LeanSearch.Glob
import LeanSearch.Filter

/-!
# 爬蟲

廣度優先爬取。爬蟲條件（`CrawlConfig`）決定從哪裡開始、哪些網址可以抓、抓多少、抓多快。

- **允許的主機**：`allowHosts` 是主機名稱的樣式（可用 `*`），空的話只爬起始網址的主機。
- **網址樣式**：`include` 有設定時網址要符合其中之一；符合 `exclude` 的一律不收
  （Lean 裡 `include` 是保留字，欄位叫 `includeUrls`、`excludeUrls`，設定檔仍寫 `include`、`exclude`）。
- **上限**：`maxPages` 最多抓幾頁，`maxDepth` 從起始網址最多跟幾層連結。
- **禮貌**：同一個主機兩次請求之間至少隔 `delayMs` 毫秒；robots.txt 的 Crawl-delay 較長時用它。
- **robots.txt**：預設遵守；頁面的 `<meta name=robots>` noindex 不收進索引、nofollow 不跟連結。
- **過濾條件**：`filter`（見 `Filter.lean`）不符合的頁面不收，但它的連結照跟。

爬到一半可以存狀態（還沒抓的佇列和看過的網址），之後接著爬。
-/

namespace LeanSearch
open Lean

structure CrawlConfig where
  seeds : Array String := #[]
  allowHosts : Array String := #[]
  includeUrls : Array String := #[]
  excludeUrls : Array String := #[]
  maxPages : Nat := 100
  maxDepth : Nat := 3
  maxQueue : Nat := 100000
  delayMs : Nat := 1000
  respectRobots : Bool := true
  followNofollow : Bool := false
  userAgent : String := "leansearch"
  timeoutSec : Nat := 20
  maxBytes : Nat := 5000000
  /-- 內容過濾條件：不符合的頁面不收，但連結照跟。 -/
  filter : DocFilter := {}
  deriving Inhabited, Repr

private def getOr {α} [FromJson α] (j : Json) (k : String) (d : α) : Except String α :=
  match j.getObjVal? k with
  | .ok v => fromJson? v |>.mapError (s!"{k}：" ++ ·)
  | .error _ => .ok d

def CrawlConfig.fromJson? (j : Json) : Except String CrawlConfig := do
  let d : CrawlConfig := {}
  let c : CrawlConfig := {
    seeds := ← getOr j "seeds" d.seeds
    allowHosts := ← getOr j "allowHosts" d.allowHosts
    includeUrls := ← getOr j "include" d.includeUrls
    excludeUrls := ← getOr j "exclude" d.excludeUrls
    maxPages := ← getOr j "maxPages" d.maxPages
    maxDepth := ← getOr j "maxDepth" d.maxDepth
    maxQueue := ← getOr j "maxQueue" d.maxQueue
    delayMs := ← getOr j "delayMs" d.delayMs
    respectRobots := ← getOr j "respectRobots" d.respectRobots
    followNofollow := ← getOr j "followNofollow" d.followNofollow
    userAgent := ← getOr j "userAgent" d.userAgent
    timeoutSec := ← getOr j "timeoutSec" d.timeoutSec
    maxBytes := ← getOr j "maxBytes" d.maxBytes
    filter := ← match j.getObjVal? "filter" with
      | .ok f => DocFilter.fromJson? f
      | .error _ => pure {} }
  if c.seeds.isEmpty then throw "seeds 不能是空的"
  for s in c.seeds do
    if (Url.parse? s).isNone then throw s!"起始網址不合法：{s}"
  return c

/-- 實際允許的主機樣式：沒設定時用起始網址的主機。 -/
def CrawlConfig.hostPatterns (c : CrawlConfig) : Array String :=
  if !c.allowHosts.isEmpty then c.allowHosts.map (·.toLower)
  else c.seeds.filterMap fun s => (Url.parse? s).map (·.host)

/-- 網址是否符合爬蟲條件（主機、include、exclude）。 -/
def CrawlConfig.urlAllowed (c : CrawlConfig) (url : String) : Bool :=
  match Url.parse? url with
  | none => false
  | some u =>
    let s := u.toString
    globAny c.hostPatterns u.host &&
    (c.includeUrls.isEmpty || globAny c.includeUrls s) &&
    !globAny c.excludeUrls s

structure CrawlState where
  queue : Array (String × Nat) := #[]
  head : Nat := 0
  seen : Std.HashSet String := {}
  fetched : Nat := 0
  emitted : Nat := 0
  deriving Inhabited

namespace CrawlState

def pending (s : CrawlState) : Array (String × Nat) := s.queue.extract s.head s.queue.size

def init (cfg : CrawlConfig) : CrawlState := Id.run do
  let mut st : CrawlState := {}
  for s in cfg.seeds do
    if let some u := Url.normalize? s then
      unless st.seen.contains u do
        st := { st with seen := st.seen.insert u, queue := st.queue.push (u, 0) }
  return st

def toJson (s : CrawlState) : Json :=
  Json.mkObj [
    ("queue", Json.arr (s.pending.map fun (u, d) => Json.arr #[Json.str u, Lean.toJson d])),
    ("seen", Json.arr (s.seen.toArray.qsort (· < ·) |>.map Json.str)),
    ("fetched", s.fetched), ("emitted", s.emitted)]

def fromJson? (j : Json) : Except String CrawlState := do
  let q ← j.getObjValAs? (Array (String × Nat)) "queue"
  let seen ← j.getObjValAs? (Array String) "seen"
  return { queue := q, seen := Std.HashSet.ofArray seen,
           fetched := ← j.getObjValAs? Nat "fetched", emitted := ← j.getObjValAs? Nat "emitted" }

end CrawlState

/-- 爬蟲執行時需要的外部動作，測試時可以換掉。 -/
structure CrawlEnv where
  fetch : Fetcher
  emit : Doc → IO Unit
  log : String → IO Unit := fun _ => pure ()
  /-- 每抓幾頁呼叫一次 `checkpoint`（存狀態用）。 -/
  checkpointEvery : Nat := 20
  checkpoint : CrawlState → IO Unit := fun _ => pure ()
  sleepMs : Nat → IO Unit := fun ms => IO.sleep ms.toUInt32
  nowMs : IO Nat := IO.monoMsNow

def origin (u : Url) : String := s!"{u.scheme}://{u.authority}"

/-- 執行爬蟲，直到佇列空了或抓滿 `maxPages`。回傳最後的狀態。 -/
def crawl (cfg : CrawlConfig) (env : CrawlEnv) (st : CrawlState) : IO CrawlState := do
  let mut st := st
  let mut robots : Std.HashMap String Robots := {}
  let mut last : Std.HashMap String Nat := {}
  let mut sinceCheckpoint := 0
  -- 等到可以再對這個主機發請求
  let wait (last : Std.HashMap String Nat) (host : String) (delay : Nat) : IO Unit := do
    if let some t := last[host]? then
      let now ← env.nowMs
      if now < t + delay then env.sleepMs (t + delay - now)
  while st.head < st.queue.size && st.fetched < cfg.maxPages do
    let (url, depth) := st.queue[st.head]!
    st := { st with head := st.head + 1 }
    let some u := Url.parse? url | continue
    let host := origin u
    let mut delay := cfg.delayMs
    if cfg.respectRobots && u.scheme != "file" then
      let r ← match robots[host]? with
        | some r => pure r
        | none => do
          wait last host delay
          let resp ← env.fetch (host ++ "/robots.txt") #[]
          last := last.insert host (← env.nowMs)
          let r :=
            if resp.error.isNone && 200 ≤ resp.status && resp.status < 300 then
              Robots.parse resp.body cfg.userAgent
            else if resp.error.isNone && 400 ≤ resp.status && resp.status < 500 then Robots.allowAll
            else Robots.denyAll
          robots := robots.insert host r
          pure r
      let pq := if u.query.isEmpty then u.path else u.path ++ "?" ++ u.query
      unless r.allowed pq do
        env.log s!"robots.txt 不允許：{url}"
        continue
      if let some d := r.crawlDelaySec then delay := max delay (d * 1000)
    wait last host delay
    let resp ← env.fetch url #[]
    last := last.insert host (← env.nowMs)
    st := { st with fetched := st.fetched + 1 }
    sinceCheckpoint := sinceCheckpoint + 1
    if sinceCheckpoint ≥ env.checkpointEvery then
      env.checkpoint st
      sinceCheckpoint := 0
    if let some e := resp.error then
      env.log s!"失敗 {url}：{e}"
      continue
    unless resp.ok do
      env.log s!"HTTP {resp.status} {url}"
      continue
    -- 轉址後的網址也要符合條件
    let final := (Url.normalize? resp.finalUrl).getD url
    if final != url then
      unless cfg.urlAllowed final do
        env.log s!"轉址到不允許的網址：{url} → {final}"
        continue
      -- 轉址到已經看過的網址：已經抓過或之後會抓，這裡不重複收
      if st.seen.contains final then
        env.log s!"轉址到看過的網址：{url} → {final}"
        continue
      st := { st with seen := st.seen.insert final }
    let some page := responseToPage { resp with finalUrl := final } | do
      env.log s!"略過（內容型別 {resp.contentType}）：{url}"
      continue
    if page.noindex then env.log s!"noindex：{url}"
    else if let some why := cfg.filter.check page.doc then env.log s!"過濾掉（{why}）：{url}"
    else
      env.emit page.doc
      st := { st with emitted := st.emitted + 1 }
    if page.nofollow || depth ≥ cfg.maxDepth then continue
    for l in page.links do
      if l.nofollow && !cfg.followNofollow then continue
      if st.queue.size - st.head ≥ cfg.maxQueue then break
      let some lu := Url.normalize? l.url | continue
      if st.seen.contains lu || !cfg.urlAllowed lu then continue
      st := { st with seen := st.seen.insert lu, queue := st.queue.push (lu, depth + 1) }
  env.checkpoint st
  return st

end LeanSearch
