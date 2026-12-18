import LeanSearch

open LeanSearch Lean

def usage : String := "leansearch " ++ LeanSearch.version ++ "
用法：
  leansearch index <docs.jsonl…> -o <索引目錄> [--body full|summary|none] [--filter 條件.json] [--shards N] [--chunk N]
                                              建立磁碟索引（同 id 以後面的為準）
                                              --body：內文存全文（預設）、只存開頭摘要、或不存
  leansearch search -i <索引目錄> [-n 筆數] [--json] <查詢…>
  leansearch search <docs.jsonl> [-n 筆數] [--json] <查詢…>
                                              搜尋（不建索引，直接讀 JSONL）
  leansearch stats (-i <索引目錄> | <docs.jsonl>)
  leansearch fetch <網址> [--links] [--json]   抓一個網頁，顯示標題、內文和連結
  leansearch extract <檔案.html> [--base 網址] [--links] [--json]
                                              解析本機 HTML 檔
  leansearch filter <條件.json> <docs.jsonl…> -o <輸出.jsonl> [--verbose]
                                              依過濾條件挑文件（條件檔可以是爬蟲設定檔）
  leansearch github <github.json> -o <repos.jsonl> [--state <state.json>] [--max-repos N] [--query Q] [--quiet]
  leansearch crawl <crawl.json> -o <pages.jsonl> [--state <state.json>] [--max-pages N] [--quiet]
                                              依爬蟲條件爬網頁，文件附加到輸出檔；
                                              有 --state 時可中斷後接著爬
  leansearch tokenize <文字…>                 顯示分詞結果
  leansearch version
"

/-- 命令列參數：`-x 值` 形式的選項、`--旗標`，其餘是位置參數。 -/
structure Args where
  opts : Std.HashMap String String := {}
  flags : Array String := #[]
  pos : Array String := #[]

def valueOpts : List String := ["-o", "-i", "-n", "--shards", "--chunk", "--base", "--body", "--state", "--max-pages", "--filter", "--max-repos", "--query"]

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

def loadDocs (paths : Array String) : IO (Array Doc) := do
  let mut docs := #[]
  for p in paths do
    let (ds, errs) ← readJsonl p
    for e in errs do IO.eprintln s!"略過 {p} {e}"
    docs := docs ++ ds
  return dedupById docs

/-- 有內文就從內文取摘要；沒有內文（--body none）就用 meta 裡的 description。 -/
def docSnippet (d : Doc) (query : String) : String :=
  if d.body.isEmpty then
    match d.extra.getObjValAs? String "description" with
    | .ok s => snippet s query
    | .error _ => ""
  else snippet d.body query

def printHits (query : String) (hits : Array Hit) (docs : Array Doc) (json : Bool) : IO Unit := do
  if json then
    let arr := (hits.zip docs).map fun (h, d) =>
      Json.mkObj [("id", d.id), ("url", d.url), ("title", d.title),
        ("score", toJson h.score), ("snippet", docSnippet d query)]
    IO.println (Json.mkObj [("query", query), ("total", hits.size), ("hits", Json.arr arr)]).compress
  else
    if hits.isEmpty then IO.println s!"找不到「{query}」"
    for (h, d) in hits.zip docs, i in [1:hits.size+1] do
      let title := if d.title.isEmpty then d.id else d.title
      IO.println s!"{i}. {title}  ({fmtScore h.score})"
      unless d.url.isEmpty do IO.println s!"   {d.url}"
      let sn := docSnippet d query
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
  let t0 ← IO.monoMsNow
  let mut docs ← loadDocs a.pos
  if let some fp := a.opts["--filter"]? then
    let f ← loadFilter fp
    let before := docs.size
    docs := docs.filter f.accepts
    IO.println s!"過濾：{before} 份中收 {docs.size} 份"
  let ix := Index.build docs
  let info ← writeIndex ix out shards (chunk.getD 256) body
  let t1 ← IO.monoMsNow
  let size ← dirSize out
  let docsSize ← dirSize (System.FilePath.mk out / "docs")
  IO.println s!"索引完成：{info.numDocs} 份文件、{info.numTerms} 個詞、{info.shards} 個分片，{t1 - t0} ms"
  IO.println s!"大小：共 {size} 位元組，其中文件庫 {docsSize}、索引 {size - docsSize}（內文：{body.toString}）"
  return 0

def cmdSearch (a : Args) : IO UInt32 := do
  let limit := (← IO.ofExcept (a.nat "-n")).getD 10
  let json := a.has "--json"
  match a.opts["-i"]? with
  | some dir =>
    let query := " ".intercalate a.pos.toList
    if query.isEmpty then IO.eprintln "請給查詢字串"; return 2
    let ix ← DiskIndex.openDir dir
    let hits ← ix.search query limit
    let docs ← ix.getDocs (hits.map (·.doc))
    printHits query hits docs json
  | none =>
    let some path := a.pos[0]? | IO.eprint usage; return 2
    let query := " ".intercalate (a.pos.extract 1 a.pos.size).toList
    if query.isEmpty then IO.eprintln "請給查詢字串"; return 2
    let ix := Index.build (← loadDocs #[path])
    let hits := ix.search query limit
    printHits query hits (hits.map fun h => ix.docs[h.doc]!) json
  return 0

def cmdStats (a : Args) : IO UInt32 := do
  match a.opts["-i"]? with
  | some dir =>
    let ix ← DiskIndex.openDir dir
    IO.println s!"文件數：{ix.numDocs}"
    IO.println s!"詞數：{ix.info.numTerms}"
    IO.println s!"postings 數：{← ix.countPostings}"
    IO.println s!"分片數：{ix.info.shards}"
    IO.println s!"內文：{ix.info.body.toString}"
    IO.println s!"平均文件長度：{fmtScore (ix.info.stats.avgLen {})}"
    IO.println s!"索引大小：{← dirSize dir} 位元組"
  | none =>
    let some path := a.pos[0]? | IO.eprint usage; return 2
    let ix := Index.build (← loadDocs #[path])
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

def today : IO String := do
  let out ← IO.Process.output { cmd := "date", args := #["-u", "+%Y-%m-%d"] }
  return out.stdout.trimAscii.toString

def cmdGithub (a : Args) : IO UInt32 := do
  let some (cfgPath : String) := a.pos[0]? | IO.eprintln "請給 GitHub 設定檔"; return 2
  let some out := a.opts["-o"]? | IO.eprintln "請用 -o 指定輸出的 JSONL 檔"; return 2
  let mut cfg ← IO.ofExcept (Json.parse (← IO.FS.readFile cfgPath) >>= GhConfig.fromJson?)
  if let some n ← IO.ofExcept (a.nat "--max-repos") then cfg := { cfg with maxRepos := n }
  if let some q := a.opts["--query"]? then cfg := { cfg with query := q }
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
  | "filter" => cmdFilter a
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
