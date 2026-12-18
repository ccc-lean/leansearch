import LeanSearch

open LeanSearch Lean

def usage : String := "leansearch " ++ LeanSearch.version ++ "
用法：
  leansearch index <docs.jsonl…> -o <索引目錄> [--body full|summary|none] [--filter 條件.json] [--shards N] [--chunk N] [--jobs N]
                                              建立磁碟索引（同 id 以後面的為準）
                                              --body：內文存全文（預設）、只存開頭摘要、或不存
                                              --jobs：用幾個執行緒（預設用全部核心）
  leansearch index <docs.jsonl…> -o <索引目錄> --add [--delete-file 刪除清單.txt] [其他選項同上]
                                              增量更新：加一個分段，同 id 的新文件蓋掉舊的
  leansearch delete -i <索引目錄> [<id>…] [--file 刪除清單.txt]
                                              從索引刪掉文件（清單每行一個 id）
  leansearch compact -i <索引目錄> [--jobs N]  把所有分段合成一個（不需要原始 JSONL）
  leansearch search -i <索引目錄> [-n 筆數] [--json] [--and|--or] [--boost stars=1] <查詢…>
  leansearch search <docs.jsonl> [-n 筆數] [--json] [--and|--or] [--boost stars=1] <查詢…>
                                              查詢語法：a OR b、+必要、-排除、\"片語\"、title:詞、tag:詞、
                                              site:主機、stars:>=100、lean:4（meta 欄位）
                                              搜尋（不建索引，直接讀 JSONL）
  leansearch stats (-i <索引目錄> | <docs.jsonl>)
  leansearch fetch <網址> [--links] [--json]   抓一個網頁，顯示標題、內文和連結
  leansearch extract <檔案.html> [--base 網址] [--links] [--json]
                                              解析本機 HTML 檔
  leansearch filter <條件.json> <docs.jsonl…> -o <輸出.jsonl> [--verbose]
                                              依過濾條件挑文件（條件檔可以是爬蟲設定檔）
  leansearch github <github.json> -o <repos.jsonl> [--state <state.json>] [--max-repos N] [--query Q] [--since 日期] [--quiet]
                                              用 GitHub 搜尋 API 收 repo；--since 只收那天以後有 push 的
  leansearch crawl <crawl.json> -o <pages.jsonl> [--state <state.json>] [--max-pages N] [--quiet]
                                              依爬蟲條件爬網頁，文件附加到輸出檔；
                                              有 --state 時可中斷後接著爬
  leansearch refresh <pages.jsonl…> -o <changed.jsonl> [--deleted <刪除清單.txt>] [--delay 毫秒] [--max N] [--quiet]
                                              用條件請求重新檢查爬過的頁面，輸出有變的、列出不見的
  leansearch serve -i <索引目錄> [--port 8080] [--host 127.0.0.1] [--net epoll|uv] [--workers N] [--no-watch] [--quiet]
                                              HTTP 搜尋 API：/search?q=、/doc?id=、/export?q=、/stats，/ 是搜尋頁
  leansearch export -i <索引目錄> [-o 輸出.jsonl] [--max N] [--boost stars] [查詢…]
                                              匯出網站用的精簡 JSONL（查詢空白就匯出全部）
  leansearch bench -i <索引目錄> [-r 次數] [--queries 查詢檔]
                                              量測開啟和查詢時間、記憶體
  leansearch tokenize <文字…>                 顯示分詞結果
  leansearch version
"

/-- 命令列參數：`-x 值` 形式的選項、`--旗標`，其餘是位置參數。 -/
structure Args where
  opts : Std.HashMap String String := {}
  flags : Array String := #[]
  pos : Array String := #[]

def valueOpts : List String := ["-o", "-i", "-n", "--shards", "--chunk", "--base", "--body", "--state", "--max-pages", "--filter", "--max-repos", "--query", "--delete-file", "--file", "--since", "--deleted", "--delay", "--max", "--boost", "--port", "--host", "--net", "--workers", "-r", "--queries", "--jobs"]

partial def parseArgs (args : List String) (a : Args := {}) : Except String Args :=
  match args with
  | [] => .ok a
  | k :: rest =>
    if valueOpts.contains k then
      match rest with
      | v :: rest => parseArgs rest { a with opts := a.opts.insert k v }
      | [] => .error s!"{k} 後面要接值"
    else if k.startsWith "--" then parseArgs rest { a with flags := a.flags.push k }
    else parseArgs rest { a with pos := a.pos.push k }

def Args.nat (a : Args) (k : String) : Except String (Option Nat) :=
  match a.opts[k]? with
  | none => .ok none
  | some v => match v.toNat? with
    | some n => .ok (some n)
    | none => .error s!"{k} 後面要接數字，收到 {v}"

def Args.has (a : Args) (f : String) : Bool := a.flags.contains f

/-- `--jobs N`：平行處理用幾個執行緒；沒給或給 0 時用全部核心。 -/
def Args.jobs (a : Args) : Except String Nat := do
  return (← a.nat "--jobs").getD 0

def loadDocs (paths : Array String) (jobs : Nat := 0) : IO (Array Doc) := do
  let mut docs := #[]
  for p in paths do
    let (ds, errs) ← readJsonl p jobs
    for e in errs do IO.eprintln s!"略過 {p} {e}"
    docs := docs ++ ds
  return dedupById docs


def printHits (query : String) (q : Query) (r : SearchResult) (json : Bool) : IO Unit := do
  let hl := if q.highlight.isEmpty then query else q.highlight
  if json then
    let arr := r.hits.map fun h =>
      Json.mkObj [("id", h.data.id), ("url", h.data.url), ("title", h.data.title),
        ("score", toJson h.score), ("snippet", docSnippet h.data hl)]
    IO.println (Json.mkObj [("query", query), ("total", r.matched), ("relaxed", r.relaxed),
      ("hits", Json.arr arr)]).compress
  else
    if r.hits.isEmpty then IO.println s!"找不到「{query}」"
    else if r.relaxed then IO.println "（沒有文件包含全部的詞，改列出包含部分詞的結果）"
    for h in r.hits, i in [1:r.hits.size+1] do
      let d := h.data
      let title := if d.title.isEmpty then d.id else d.title
      IO.println s!"{i}. {title}  ({fmtScore h.score})"
      unless d.url.isEmpty do IO.println s!"   {d.url}"
      let sn := docSnippet d hl
      unless sn.isEmpty do IO.println s!"   {sn}"

def loadFilter (path : String) : IO DocFilter := do
  IO.ofExcept (Json.parse (← IO.FS.readFile path) >>= DocFilter.fromConfigJson?)

def cmdFilter (a : Args) : IO UInt32 := do
  let some (fpath : String) := a.pos[0]? | IO.eprintln "請給過濾條件檔"; return 2
  let some out := a.opts["-o"]? | IO.eprintln "請用 -o 指定輸出檔"; return 2
  let f ← loadFilter fpath
  let docs ← loadDocs (a.pos.extract 1 a.pos.size)
  let mut kept := #[]
  let mut reasons : Std.HashMap String Nat := {}
  for d in docs do
    match f.check d with
    | none => kept := kept.push d
    | some why =>
      if a.has "--verbose" then IO.eprintln s!"不收 {d.id}：{why}"
      -- 原因統計：去掉數字細節
      let key := (why.splitOn "（").head!
      reasons := reasons.insert key (reasons.getD key 0 + 1)
  IO.FS.writeFile out (String.join (kept.toList.map fun d => d.toJson.compress ++ "\n"))
  IO.println s!"收 {kept.size} 份，不收 {docs.size - kept.size} 份"
  for (k, n) in reasons.toArray.qsort (fun a b => a.2 > b.2) do
    IO.println s!"  {k}：{n}"
  return 0

/-- 每行一個 id 的清單；空行和 `#` 開頭的行略過。 -/
def readIdList (path : String) : IO (Array String) := do
  let s ← IO.FS.readFile path
  return (s.splitOn "\n").toArray.filterMap fun l =>
    let l := l.trimAscii.toString
    if l.isEmpty || l.startsWith "#" then none else some l

/-- 索引目錄裡文件庫（各分段的 docs/）的大小。 -/
def docsDirSize (dir : System.FilePath) : IO Nat := do
  let mut total := 0
  if ← (dir / "docs").pathExists then total := total + (← dirSize (dir / "docs"))
  for e in ← dir.readDir do
    if e.fileName.startsWith "seg-" && (← (e.path / "docs").pathExists) then
      total := total + (← dirSize (e.path / "docs"))
  return total

def cmdIndex (a : Args) : IO UInt32 := do
  let some out := a.opts["-o"]? | IO.eprintln "請用 -o 指定索引目錄"; return 2
  if a.pos.isEmpty then IO.eprintln "請給 JSONL 文件檔"; return 2
  let shards ← IO.ofExcept (a.nat "--shards")
  let chunk ← IO.ofExcept (a.nat "--chunk")
  let body ← match a.opts["--body"]? with
    | none => pure BodyMode.full
    | some s => match BodyMode.parse? s with
      | some m => pure m
      | none => IO.eprintln s!"--body 要是 full、summary 或 none，收到 {s}"; return 2
  let jobs ← IO.ofExcept a.jobs
  let t0 ← IO.monoMsNow
  -- 串流建索引：第一遍決定收哪些文件，第二遍一塊一塊寫，不把全部文件留在記憶體
  let filter ← match a.opts["--filter"]? with
    | some fp => pure (some (← loadFilter fp))
    | none => pure none
  let accept : Doc → Bool := fun d => (filter.map (·.accepts d)).getD true
  let scan ← scanJsonl a.pos accept jobs
  if filter.isSome then
    IO.println s!"過濾：{scan.unique} 份中收 {scan.kept} 份"
  let write := (writeSegmentStream a.pos scan.keep · shards chunk body jobs)
  let dir := System.FilePath.mk out
  if a.has "--add" then
    let deletes ← match a.opts["--delete-file"]? with
      | some f => readIdList f
      | none => pure #[]
    let info? ← addSegmentWith dir scan.kept write deletes
    let t1 ← IO.monoMsNow
    let mi ← MultiIndex.openDir dir
    match info? with
    | some info => IO.println s!"加入分段：{info.numDocs} 份文件、{info.numTerms} 個詞，{t1 - t0} ms"
    | none => IO.println s!"沒有新文件，只記錄刪除"
    unless deletes.isEmpty do IO.println s!"刪除清單：{deletes.size} 個 id"
    IO.println s!"索引現在有 {mi.numDocs} 份有效文件、{mi.segs.size} 個分段（{mi.numDead} 份舊版本或已刪除）"
    if mi.segs.size ≥ 8 then IO.println "分段多了，可以用 leansearch compact 合併"
  else
    let info ← createIndexWith dir write
    let t1 ← IO.monoMsNow
    let size ← dirSize dir
    let docsSize ← docsDirSize dir
    IO.println s!"索引完成：{info.numDocs} 份文件、{info.numTerms} 個詞、{info.shards} 個分片，{t1 - t0} ms"
    IO.println s!"大小：共 {size} 位元組，其中文件庫 {docsSize}、索引 {size - docsSize}（內文：{body.toString}）"
  return 0
def cmdSearch (a : Args) : IO UInt32 := do
  let limit := (← IO.ofExcept (a.nat "-n")).getD 10
  let json := a.has "--json"
  let boosts ← match a.opts["--boost"]? with
    | some b => IO.ofExcept (parseBoostList b)
    | none => pure #[]
  let mode := if a.has "--or" then MatchMode.any else if a.has "--and" then .all else .auto
  let opts : SearchOptions := { limit, mode, boosts }
  let (searcher, words) ← match a.opts["-i"]? with
    | some dir => pure ((← MultiIndex.openDir dir).searcher, a.pos)
    | none =>
      let some path := a.pos[0]? | IO.eprint usage; return 2
      pure (Searcher.ofIndex (Index.build (← loadDocs #[path]) 0), a.pos.extract 1 a.pos.size)
  let query := " ".intercalate words.toList
  let q := parseQuery query
  if q.isEmpty then IO.eprintln "請給查詢字串"; return 2
  let r ← search searcher q opts
  printHits query q r json
  return 0

def cmdStats (a : Args) : IO UInt32 := do
  match a.opts["-i"]? with
  | some dir =>
    let ix ← MultiIndex.openDir dir
    IO.println s!"文件數：{ix.numDocs}"
    IO.println s!"分段數：{ix.segs.size}（舊版本或已刪除的文件 {ix.numDead} 份）"
    IO.println s!"詞數：{", ".intercalate (ix.segs.map (toString ·.disk.info.numTerms)).toList}"
    IO.println s!"postings 數：{← ix.countPostings}"
    IO.println s!"內文：{ix.body.toString}"
    IO.println s!"平均文件長度：{fmtScore (ix.stats.avgLen {})}"
    IO.println s!"索引大小：{← dirSize dir} 位元組"
  | none =>
    let some path := a.pos[0]? | IO.eprint usage; return 2
    let ix := Index.build (← loadDocs #[path]) 0
    IO.println s!"文件數：{ix.numDocs}"
    IO.println s!"詞數：{ix.postings.size}"
    IO.println s!"postings 數：{ix.postings.fold (fun acc _ ps => acc + ps.size) 0}"
    IO.println s!"平均文件長度：{fmtScore ix.avgLen}"
  return 0

def printPage (p : Page) (a : Args) : IO Unit := do
  if a.has "--json" then
    IO.println p.doc.toJson.compress
  else
    IO.println s!"標題：{p.doc.title}"
    IO.println s!"網址：{p.doc.url}"
    if p.noindex then IO.println "標記：noindex"
    if p.nofollow then IO.println "標記：nofollow"
    IO.println s!"內文：{p.doc.body.length} 字"
    IO.println s!"連結：{p.links.size} 個"
    IO.println "----"
    IO.println (String.ofList (p.doc.body.toList.take 600))
  if a.has "--links" then
    for l in p.links do
      IO.println s!"{l.url}\t{l.text}{if l.nofollow then " (nofollow)" else ""}"

def cmdFetch (a : Args) : IO UInt32 := do
  let some url := a.pos[0]? | IO.eprintln "請給網址"; return 2
  let some u := Url.normalize? url | IO.eprintln s!"網址不合法：{url}"; return 2
  let r ← curlFetch {} u
  if let some e := r.error then IO.eprintln e; return 1
  IO.eprintln s!"HTTP {r.status} {r.contentType} {r.finalUrl}"
  match responseToPage r with
  | some p => printPage p a; return (if r.ok then 0 else 1)
  | none => IO.eprintln s!"不支援的內容型別：{r.contentType}"; return 1

def cmdExtract (a : Args) : IO UInt32 := do
  let some (path : String) := a.pos[0]? | IO.eprintln "請給 HTML 檔"; return 2
  let html ← decodeUtf8Lossy <$> IO.FS.readBinFile (System.FilePath.mk path)
  let base := a.opts["--base"]?.getD "file:///"
  let r : Response := { url := base, status := 200, contentType := "text/html", body := html }
  match responseToPage r with
  | some p => printPage p a; return 0
  | none => return 1

def cmdCrawl (a : Args) : IO UInt32 := do
  let some (cfgPath : String) := a.pos[0]? | IO.eprintln "請給爬蟲設定檔"; return 2
  let some out := a.opts["-o"]? | IO.eprintln "請用 -o 指定輸出的 JSONL 檔"; return 2
  let mut cfg ← IO.ofExcept (Json.parse (← IO.FS.readFile cfgPath) >>= CrawlConfig.fromJson?)
  if let some n ← IO.ofExcept (a.nat "--max-pages") then cfg := { cfg with maxPages := n }
  let quiet := a.has "--quiet"
  let statePath := a.opts["--state"]?
  let mut st := CrawlState.init cfg
  if let some sp := statePath then
    if ← System.FilePath.pathExists (System.FilePath.mk sp) then
      st ← IO.ofExcept (Json.parse (← IO.FS.readFile sp) >>= CrawlState.fromJson?)
      IO.eprintln s!"接續爬取：已抓 {st.fetched} 頁，佇列還有 {st.queue.size} 個網址"
  let h ← IO.FS.Handle.mk out .append
  let saveState (s : CrawlState) : IO Unit := do
    if let some sp := statePath then
      IO.FS.writeFile sp (s.toJson.compress ++ "\n")
  let env : CrawlEnv := {
    fetch := curlFetcher { userAgent := s!"{cfg.userAgent}/{LeanSearch.version} (+https://github.com/ccc-lean/leansearch)", timeoutSec := cfg.timeoutSec, maxBytes := cfg.maxBytes }
    emit := fun d => do
      h.putStrLn d.toJson.compress
      h.flush
      unless quiet do IO.eprintln s!"收錄 {d.url}"
    log := fun m => unless quiet do IO.eprintln m
    checkpoint := saveState }
  let fin ← crawl cfg env st
  IO.eprintln s!"完成：抓了 {fin.fetched} 頁，收錄 {fin.emitted} 份文件，佇列剩 {fin.queue.size - fin.head} 個網址"
  return 0

def cmdDelete (a : Args) : IO UInt32 := do
  let some dir := a.opts["-i"]? | IO.eprintln "請用 -i 指定索引目錄"; return 2
  let mut ids := a.pos
  if let some f := a.opts["--file"]? then ids := ids ++ (← readIdList f)
  if ids.isEmpty then IO.eprintln "請給要刪的 id"; return 2
  let _ ← addSegment {} dir ids
  let mi ← MultiIndex.openDir dir
  IO.println s!"記錄刪除 {ids.size} 個 id；索引現在有 {mi.numDocs} 份有效文件"
  return 0

def cmdCompact (a : Args) : IO UInt32 := do
  let some dir := a.opts["-i"]? | IO.eprintln "請用 -i 指定索引目錄"; return 2
  let before ← dirSize dir
  let t0 ← IO.monoMsNow
  let info ← compactIndex dir (← IO.ofExcept (a.nat "--shards")) (← IO.ofExcept a.jobs)
  let t1 ← IO.monoMsNow
  IO.println s!"合併完成：{info.numDocs} 份文件、{info.numTerms} 個詞，{t1 - t0} ms"
  IO.println s!"大小：{before} → {← dirSize dir} 位元組"
  return 0

def cmdRefresh (a : Args) : IO UInt32 := do
  let some out := a.opts["-o"]? | IO.eprintln "請用 -o 指定輸出的 JSONL 檔"; return 2
  if a.pos.isEmpty then IO.eprintln "請給爬過的 JSONL 檔"; return 2
  let docs ← loadDocs a.pos
  let delay := (← IO.ofExcept (a.nat "--delay")).getD 1000
  let maxDocs := (← IO.ofExcept (a.nat "--max")).getD 1000000
  let quiet := a.has "--quiet"
  let h ← IO.FS.Handle.mk out .write
  let gh ← match a.opts["--deleted"]? with
    | some p => some <$> IO.FS.Handle.mk p .write
    | none => pure none
  let env : RefreshEnv := {
    fetch := curlFetcher {}
    emit := fun d => do h.putStrLn d.toJson.compress; h.flush
    gone := fun id => do if let some g := gh then g.putStrLn id; g.flush
    log := fun m => unless quiet do IO.eprintln m }
  let st ← refreshDocs env docs delay maxDocs
  IO.eprintln s!"檢查 {st.checked} 份：沒變 {st.unchanged}、更新 {st.changed}、只更新 ETag {st.touched}、不見 {st.gone}、失敗 {st.failed}"
  if gh.isNone && st.gone > 0 then IO.eprintln "（有不見的頁面；加 --deleted 檔案 可以把它們的 id 存下來）"
  return 0

def today : IO String := do
  let out ← IO.Process.output { cmd := "date", args := #["-u", "+%Y-%m-%d"] }
  return out.stdout.trimAscii.toString

def cmdGithub (a : Args) : IO UInt32 := do
  let some (cfgPath : String) := a.pos[0]? | IO.eprintln "請給 GitHub 設定檔"; return 2
  let some out := a.opts["-o"]? | IO.eprintln "請用 -o 指定輸出的 JSONL 檔"; return 2
  let mut cfg ← IO.ofExcept (Json.parse (← IO.FS.readFile cfgPath) >>= GhConfig.fromJson?)
  if let some n ← IO.ofExcept (a.nat "--max-repos") then cfg := { cfg with maxRepos := n }
  if let some q := a.opts["--query"]? then cfg := { cfg with query := q }
  if let some d := a.opts["--since"]? then
    if (parseDay? d).isNone then IO.eprintln s!"--since 要是日期（YYYY-MM-DD），收到 {d}"; return 2
    cfg := { cfg with query := sinceQuery cfg.query d }
  if cfg.createdTo.isEmpty then cfg := { cfg with createdTo := ← today }
  let some lo := parseDay? cfg.createdFrom | IO.eprintln "createdFrom 不是日期"; return 2
  let some hi := parseDay? cfg.createdTo | IO.eprintln s!"createdTo 不是日期：{cfg.createdTo}"; return 2
  let quiet := a.has "--quiet"
  let statePath := a.opts["--state"]?
  let mut st := GhState.init lo hi
  if let some sp := statePath then
    if ← System.FilePath.pathExists (System.FilePath.mk sp) then
      st ← IO.ofExcept (Json.parse (← IO.FS.readFile sp) >>= GhState.fromJson?)
      IO.eprintln s!"接續：已收 {st.emitted} 個 repo，還有 {st.ranges.size} 段日期範圍"
  let mut apiHeaders := #["Accept: application/vnd.github+json", "X-GitHub-Api-Version: 2022-11-28"]
  match ← IO.getEnv cfg.tokenEnv with
  | some t =>
    if !t.trimAscii.isEmpty then
      apiHeaders := apiHeaders.push s!"Authorization: Bearer {t.trimAscii}"
  | none =>
    IO.eprintln s!"沒有 {cfg.tokenEnv}：搜尋每分鐘只能 10 次，間隔改成 6.5 秒"
    cfg := { cfg with searchDelayMs := max cfg.searchDelayMs 6500 }
  let h ← IO.FS.Handle.mk out .append
  let saveState (s : GhState) : IO Unit := do
    if let some sp := statePath then
      IO.FS.writeFile sp (s.toJson.compress ++ "\n")
  let env : GhEnv := {
    fetch := curlFetcher {}
    apiHeaders := apiHeaders
    emit := fun d => do
      h.putStrLn d.toJson.compress
      h.flush
      unless quiet do IO.eprintln s!"收錄 {d.title}"
    log := fun m => unless quiet do IO.eprintln m
    checkpoint := saveState }
  let fin ← runGitHub cfg env st
  let rest := if fin.done then "" else "（還沒全部列完，可以用 --state 接著跑）"
  IO.eprintln (s!"完成：搜尋 {fin.searches} 次，收錄 {fin.emitted} 個 repo，略過 {fin.skipped} 個" ++ rest)
  return 0

/-- 開啟索引目錄或 JSONL 檔，做成伺服器用的 `Engine`。 -/
def openEngine (a : Args) : IO Engine := do
  match a.opts["-i"]? with
  | some dir => Engine.ofMulti (← MultiIndex.openDir dir)
  | none =>
    let some path := a.pos[0]? | throw <| IO.userError "請用 -i 指定索引目錄，或給 JSONL 檔"
    return Engine.ofIndex (Index.build (← loadDocs #[path]) 0)

/-- 索引的版本戳記：`index.json`（或舊版的 `meta.json`）的修改時間。 -/
def indexStamp (dir : System.FilePath) : IO String := do
  for f in ["index.json", "meta.json"] do
    if ← (dir / f).pathExists then
      let m ← (dir / f).metadata
      return s!"{m.modified.sec}.{m.modified.nsec}"
  return ""

def cmdServe (a : Args) : IO UInt32 := do
  let port := (← IO.ofExcept (a.nat "--port")).getD 8080
  let host := a.opts["--host"]?.getD "127.0.0.1"
  let quiet := a.has "--quiet"
  let eng ← openEngine a
  let ref ← IO.mkRef (eng, ← match a.opts["-i"]? with
    | some d => indexStamp d
    | none => pure "")
  -- 索引目錄有變（例如 --add、compact）就重新開啟
  let reload (dir : System.FilePath) : IO Engine := do
    let (e, stamp) ← ref.get
    let now ← indexStamp dir
    if now == stamp then return e
    let e' ← Engine.ofMulti (← MultiIndex.openDir dir)
    ref.set (e', now)
    unless quiet do IO.eprintln s!"索引有更新，重新開啟：{e'.numDocs} 份文件"
    return e'
  -- Linux 上用 inotify 在背景重新開啟；不能用時（或監看失敗）每個請求檢查一次修改時間
  let watchOk ← IO.mkRef false
  if let some dir := a.opts["-i"]? then
    if Watch.supported && !a.has "--no-watch" then
      watchOk.set true
      let stop ← IO.mkRef false
      let _ ← IO.asTask (prio := .dedicated) do
        try
          Watch.watchDir dir (discard <| reload dir) stop
            (onError := fun err => unless quiet do IO.eprintln s!"重新開啟索引失敗，繼續用舊的：{err}")
        catch err =>
          unless quiet do IO.eprintln s!"無法監看索引目錄，改成每個請求檢查：{err}"
          watchOk.set false
  let getEngine : IO Engine := do
    let some dir := a.opts["-i"]? | return (← ref.get).1
    if ← watchOk.get then return (← ref.get).1
    reload dir
  let backend ← match a.opts["--net"]?.getD "epoll" with
    | "epoll" => pure NetBackend.epoll
    | "uv" => pure NetBackend.uv
    | other => throw <| IO.userError s!"--net 只能是 epoll 或 uv：{other}"
  let workers := (← IO.ofExcept (a.nat "--workers")).getD Net.numCores
  let how := if backend == .epoll && Net.epollSupported then s!"epoll，{max 1 workers} 個工作執行緒" else "libuv"
  serve getEngine { host, port, log := !quiet } backend workers do
    IO.eprintln s!"leansearch {LeanSearch.version}：http://{host}:{port}/ （{eng.numDocs} 份文件，{how}）"
  return 0

def cmdExport (a : Args) : IO UInt32 := do
  let maxN := (← IO.ofExcept (a.nat "--max")).getD 1000000
  let boosts ← match a.opts["--boost"]? with
    | some b => IO.ofExcept (parseBoostList b)
    | none => pure #[]
  let eng ← openEngine a
  let words := if a.opts["-i"]?.isSome then a.pos else a.pos.extract 1 a.pos.size
  let recs ← exportDocs eng (" ".intercalate words.toList) maxN boosts
  let body := String.join (recs.toList.map (·.compress ++ "\n"))
  match a.opts["-o"]? with
  | some out =>
    IO.FS.writeFile out body
    IO.eprintln s!"匯出 {recs.size} 筆到 {out}"
  | none => IO.print body
  return 0

/-- 目前行程用的記憶體（Linux 的 VmRSS），讀不到時是 0。 -/
def rssKB : IO Nat := do
  try
    let s ← IO.FS.readFile "/proc/self/status"
    for l in s.splitOn "\n" do
      if l.startsWith "VmRSS:" then
        return ((l.drop 6).trimAscii.toString.splitOn " ").head!.toNat?.getD 0
    return 0
  catch _ => return 0

def defaultBenchQueries : Array String := #[
  "lean", "tactic", "proof assistant", "theorem prover", "category theory", "\"type theory\"",
  "sat solver", "mathlib tactic", "lean:4 stars:>=100", "parser combinator", "web server",
  "定理", "machine learning", "formal verification", "-mathlib4 algebra", "title:lean"]

def cmdBench (a : Args) : IO UInt32 := do
  let some dir := a.opts["-i"]? | IO.eprintln "請用 -i 指定索引目錄"; return 2
  let reps := (← IO.ofExcept (a.nat "-r")).getD 5
  let queries ← match a.opts["--queries"]? with
    | some f => pure (((← IO.FS.readFile f).splitOn "\n").map (·.trimAscii.toString) |>.filter (!·.isEmpty)).toArray
    | none => pure defaultBenchQueries
  let rss0 ← rssKB
  let t0 ← IO.monoNanosNow
  let mi ← MultiIndex.openDir dir
  let t1 ← IO.monoNanosNow
  let s := mi.searcher
  IO.println s!"索引：{dir}，{mi.numDocs} 份文件，{mi.segs.size} 個分段，內文 {mi.body.toString}，{(← dirSize dir) / 1024} KB"
  IO.println s!"開啟：{(t1 - t0) / 1000000} ms"
  let mut all : Array Nat := #[]
  for q in queries do
    let pq := parseQuery q
    let mut times := #[]
    let mut hits := 0
    for _ in [0:reps] do
      let a0 ← IO.monoNanosNow
      let r ← search s pq {}
      let a1 ← IO.monoNanosNow
      times := times.push ((a1 - a0) / 1000)
      hits := r.matched
    let sorted := times.qsort (· < ·)
    all := all ++ times
    IO.println s!"  {fmtScore (sorted[sorted.size / 2]!.toFloat / 1000) 1} ms  ({hits} 筆)  {q}"
  let sorted := all.qsort (· < ·)
  let pct (p : Nat) : String := fmtScore (sorted[min (sorted.size - 1) (sorted.size * p / 100)]!.toFloat / 1000) 1
  let mean := (all.foldl (· + ·) 0).toFloat / all.size.toFloat / 1000
  IO.println s!"查詢 {queries.size} 個 × {reps} 次：平均 {fmtScore mean 1} ms，中位數 {pct 50} ms，p95 {pct 95} ms，最慢 {pct 100} ms"
  IO.println s!"記憶體：{(← rssKB) / 1024} MB（開啟前 {rss0 / 1024} MB）"
  return 0

def run (cmd : String) (rest : List String) : IO UInt32 := do
  let a ← IO.ofExcept (parseArgs rest)
  match cmd with
  | "index" => cmdIndex a
  | "search" => cmdSearch a
  | "stats" => cmdStats a
  | "fetch" => cmdFetch a
  | "extract" => cmdExtract a
  | "crawl" => cmdCrawl a
  | "github" => cmdGithub a
  | "delete" => cmdDelete a
  | "compact" => cmdCompact a
  | "refresh" => cmdRefresh a
  | "filter" => cmdFilter a
  | "serve" => cmdServe a
  | "export" => cmdExport a
  | "bench" => cmdBench a
  | _ => IO.eprint usage; return 2

def main (args : List String) : IO UInt32 := do
  try
    match args with
    | "tokenize" :: rest =>
      IO.println (" | ".intercalate (tokenize (" ".intercalate rest)).toList)
      return 0
    | ["version"] | ["--version"] => IO.println LeanSearch.version; return 0
    | ["help"] | ["--help"] | ["-h"] | [] => IO.print usage; return 0
    | cmd :: rest => run cmd rest
  catch e =>
    IO.eprintln s!"錯誤：{e}"
    return 1
