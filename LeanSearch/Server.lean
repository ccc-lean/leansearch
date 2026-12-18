import Lean.Data.Json
import Std.Internal.UV.TCP
import LeanSearch.Query
import LeanSearch.GitHub
import LeanSearch.Net

/-!
# HTTP 搜尋 API

一個很小的 HTTP/1.1 伺服器（只收 GET、HEAD，每次回應後關閉連線）。Linux 上用 epoll 工作執行緒（`c/sys.c`），
其他平台用 Lean 內建的 libuv TCP。

| 路徑 | 回傳 |
|---|---|
| `/` | 搜尋頁（HTML，不用 JavaScript） |
| `/search?q=…&n=10&offset=0&mode=auto&boost=stars=0.3` | 搜尋結果 JSON |
| `/doc?id=…` | 一份完整文件 JSON |
| `/export?q=…&max=1000&boost=stars` | 匯出 JSONL（給 rupm 之類的網站用） |
| `/stats` | 索引統計 JSON |
| `/health` | `ok` |

請求的解析和每個路徑的處理（`handle`）都不碰網路，測試直接呼叫。
-/

namespace LeanSearch
open Lean

/-! ## 請求與回應 -/

structure HttpRequest where
  method : String
  target : String
  path : String
  params : Array (String × String) := #[]
  headers : Array (String × String) := #[]
  deriving Inhabited, Repr

/-- 查詢字串的值：`+` 是空白，`%XX` 解碼。 -/
def formDecode (s : String) : String := percentDecode (s.map fun c => if c == '+' then ' ' else c)

def parseParams (qs : String) : Array (String × String) := Id.run do
  let mut out := #[]
  for part in qs.splitOn "&" do
    if part.isEmpty then continue
    match part.splitOn "=" with
    | [k] => out := out.push (formDecode k, "")
    | k :: rest => out := out.push (formDecode k, formDecode ("=".intercalate rest))
    | [] => pure ()
  return out

/-- 解析請求開頭（到空行為止）。 -/
def parseRequest (head : String) : Except String HttpRequest := do
  let lines := (head.splitOn "\r\n").map (·.trimAscii.toString)
  let first :: rest := lines | throw "空的請求"
  let [method, target, ver] := first.splitOn " " | throw s!"請求列格式不對：{first}"
  unless ver.startsWith "HTTP/1." do throw s!"不支援的版本：{ver}"
  let (path, qs) := match target.splitOn "?" with
    | p :: q => (p, "?".intercalate q)
    | [] => (target, "")
  let headers := rest.filterMap fun l =>
    match l.splitOn ":" with
    | k :: v@(_ :: _) => some (k.trimAscii.toString.toLower, (":".intercalate v).trimAscii.toString)
    | _ => none
  return { method, target, path := percentDecode path, params := parseParams qs, headers := headers.toArray }

def HttpRequest.param? (r : HttpRequest) (k : String) : Option String :=
  (r.params.find? (·.1 == k)).map (·.2)

structure HttpResponse where
  status : Nat := 200
  contentType : String := "application/json; charset=utf-8"
  body : String := ""
  headers : Array (String × String) := #[]
  deriving Inhabited

def statusText : Nat → String
  | 200 => "OK" | 400 => "Bad Request" | 404 => "Not Found" | 405 => "Method Not Allowed"
  | 413 => "Payload Too Large" | 500 => "Internal Server Error" | _ => "Unknown"

def HttpResponse.render (r : HttpResponse) (head := false) : ByteArray :=
  let body := r.body.toUTF8
  let hs := #[("Content-Type", r.contentType), ("Content-Length", toString body.size),
    ("Connection", "close"), ("Access-Control-Allow-Origin", "*")] ++ r.headers
  let top := s!"HTTP/1.1 {r.status} {statusText r.status}\r\n" ++
    String.join (hs.toList.map fun (k, v) => s!"{k}: {v}\r\n") ++ "\r\n"
  if head then top.toUTF8 else top.toUTF8 ++ body

def jsonResponse (j : Json) (status := 200) : HttpResponse :=
  { status, body := j.compress ++ "\n" }

def errorResponse (status : Nat) (msg : String) : HttpResponse :=
  jsonResponse (Json.mkObj [("error", msg)]) status

def htmlEscape (s : String) : String :=
  s.foldl (fun acc c => acc ++ match c with
    | '<' => "&lt;" | '>' => "&gt;" | '&' => "&amp;" | '"' => "&quot;" | '\'' => "&#39;"
    | c => c.toString) ""

/-! ## 搜尋引擎介面 -/

/-- 伺服器需要的東西：搜尋、用 id 找文件、統計。 -/
structure Engine where
  searcher : Searcher
  numDocs : Nat
  lookup : String → IO (Option Doc)
  info : Json := Json.mkObj []

def Engine.ofIndex (ix : Index) : Engine :=
  let ids : Std.HashMap String Nat := ix.docs.foldl (fun (m, i) d => (m.insert d.id i, i + 1)) ({}, 0) |>.1
  { searcher := .ofIndex ix
    numDocs := ix.numDocs
    lookup := fun id => return ids[id]?.map (ix.docs[·]!)
    info := Json.mkObj [("numDocs", ix.numDocs), ("numTerms", ix.postings.size), ("segments", 0)] }

def Engine.ofMulti (mi : MultiIndex) : IO Engine := do
  let mut ids : Std.HashMap String Nat := {}
  for s in mi.segs do
    let names ← s.disk.readIds
    for id in names, i in [0:names.size] do
      if s.isLive i then ids := ids.insert id (s.base + i)
  let table := ids
  return {
    searcher := mi.searcher
    numDocs := mi.numDocs
    lookup := fun id => do
      match table[id]? with
      | none => return none
      | some g => return (← mi.getDocs #[g])[0]?
    info := Json.mkObj [("numDocs", mi.numDocs), ("segments", mi.segs.size), ("deleted", mi.numDead),
      ("body", mi.body.toString), ("numTerms", toJson (mi.segs.map (·.disk.info.numTerms)))] }

/-! ## 參數 -/

def parseFloatStr? (s : String) : Option Float :=
  match s.splitOn "." with
  | [a] => a.toNat?.map (·.toFloat)
  | [a, b] => do
    let x ← (if a.isEmpty then some 0 else a.toNat?)
    let y ← b.toNat?
    return x.toFloat + y.toFloat / (10 : Float) ^ b.length.toFloat
  | _ => none

/-- `stars` 或 `stars=0.5,forks=0.2`。 -/
def parseBoostList (s : String) : Except String (Array (String × Float)) := do
  let mut out := #[]
  for part in s.splitOn "," do
    let part := part.trimAscii.toString
    if part.isEmpty then continue
    match part.splitOn "=" with
    | [k] => out := out.push (k, 1.0)
    | [k, v] => match parseFloatStr? v with
      | some w => out := out.push (k, w)
      | none => throw s!"boost 的權重不是數字：{v}"
    | _ => throw s!"boost 寫法不對：{part}"
  return out

def parseMode : String → Except String MatchMode
  | "and" | "all" => .ok .all
  | "or" | "any" => .ok .any
  | "" | "auto" => .ok .auto
  | m => .error s!"mode 只能是 and、or、auto：{m}"

private def natParam (r : HttpRequest) (k : String) (dflt maxV : Nat) : Except String Nat :=
  match r.param? k with
  | none | some "" => .ok dflt
  | some v => match v.toNat? with
    | some n => .ok (min n maxV)
    | none => .error s!"{k} 要是數字：{v}"

/-! ## 結果格式 -/

def hitJson (h : Result) (hl : String) : Json :=
  Json.mkObj [("id", h.data.id), ("url", h.data.url), ("title", h.data.title),
    ("score", toJson h.score), ("snippet", docSnippet h.data hl),
    ("tags", toJson h.data.tags), ("meta", h.data.extra)]

private def metaField (d : Doc) (k : String) : Json := (metaValue? d k).getD Json.null

/-- 匯出一筆（`leansearch-export/1`）：網站列表用得到的欄位，不含全文。 -/
def exportRecord (d : Doc) (score : Float) : Json :=
  let desc := match d.extra.getObjValAs? String "description" with
    | .ok s => s
    | .error _ => String.ofList (d.body.toList.take 300)
  Json.mkObj [("id", d.id), ("url", d.url), ("title", d.title), ("description", desc),
    ("tags", toJson d.tags), ("stars", metaField d "stars"), ("forks", metaField d "forks"),
    ("lean", metaField d "lean"), ("toolchain", metaField d "toolchain"),
    ("license", metaField d "license"), ("updated", metaField d "pushedAt"),
    ("score", toJson score)]

/-- 依查詢匯出（查詢是空的就匯出全部），照分數排。 -/
def exportDocs (e : Engine) (query : String) (max : Nat) (boosts : Array (String × Float) := #[]) :
    IO (Array Json) := do
  let r ← search e.searcher (parseQuery query) { limit := max, window := max, boosts }
  return r.hits.map fun h => exportRecord h.data h.score

/-! ## 路徑處理 -/

def searchPage (query : String) (body : String) : String :=
  "<!DOCTYPE html><html lang=\"zh-Hant\"><head><meta charset=\"utf-8\">" ++
  "<meta name=\"viewport\" content=\"width=device-width,initial-scale=1\"><title>" ++
  (if query.isEmpty then "leansearch" else htmlEscape query ++ " - leansearch") ++ "</title>" ++
  "<style>body{font-family:system-ui,sans-serif;max-width:46rem;margin:2rem auto;padding:0 1rem;line-height:1.5}" ++
  "input[type=text]{width:70%;font-size:1.1rem;padding:.3rem}li{margin-bottom:1rem}" ++
  ".u{color:#2a7a2a;font-size:.9rem;word-break:break-all}.s{color:#555}mark{background:#ffe58a}</style></head><body>" ++
  "<form action=\"/\" method=\"get\"><a href=\"/\">leansearch</a> " ++
  "<input type=\"text\" name=\"q\" value=\"" ++ htmlEscape query ++ "\" autofocus> <button>搜尋</button></form>" ++
  body ++ "</body></html>"

def markSnippet (s : String) : String :=
  ((htmlEscape s).replace "【" "<mark>").replace "】" "</mark>"

def handle (e : Engine) (r : HttpRequest) : IO HttpResponse := do
  if r.method != "GET" && r.method != "HEAD" then
    return { errorResponse 405 "只支援 GET" with headers := #[("Allow", "GET, HEAD")] }
  match r.path with
  | "/health" => return { contentType := "text/plain; charset=utf-8", body := "ok\n" }
  | "/stats" => return jsonResponse e.info
  | "/doc" =>
    let some id := r.param? "id" | return errorResponse 400 "要給 id"
    match ← e.lookup id with
    | some d => return jsonResponse d.toJson
    | none => return errorResponse 404 s!"找不到文件：{id}"
  | "/search" | "/export" | "/" =>
    let query := (r.param? "q").getD ""
    let parsed : Except String (Nat × Nat × MatchMode × Array (String × Float)) := do
      let n ← natParam r "n" 10 100
      let offset ← natParam r "offset" 0 1000
      let mode ← parseMode ((r.param? "mode").getD "")
      let boosts ← parseBoostList ((r.param? "boost").getD "")
      return (n, offset, mode, boosts)
    let (n, offset, mode, boosts) ← match parsed with
      | .ok v => pure v
      | .error msg => return errorResponse 400 msg
    let q := parseQuery query
    if r.path == "/export" then
      let max ← match natParam r "max" 1000 100000 with
        | .ok v => pure v
        | .error msg => return errorResponse 400 msg
      let recs ← exportDocs e query max boosts
      let body := String.join (recs.toList.map (·.compress ++ "\n"))
      return { contentType := "application/x-ndjson; charset=utf-8", body }
    if r.path == "/" && q.isEmpty then
      return { contentType := "text/html; charset=utf-8",
               body := searchPage "" s!"<p class=\"s\">{e.numDocs} 份文件</p>" }
    if q.isEmpty then return errorResponse 400 "要給 q"
    let t0 ← IO.monoMsNow
    let res ← search e.searcher q { limit := offset + n, mode, boosts }
    let took := (← IO.monoMsNow) - t0
    let hits := res.hits.extract offset (offset + n)
    let hl := if q.highlight.isEmpty then query else q.highlight
    if r.path == "/search" then
      return jsonResponse <| Json.mkObj [("query", query), ("total", res.matched),
        ("relaxed", res.relaxed), ("offset", offset), ("count", hits.size), ("tookMs", took),
        ("hits", Json.arr (hits.map (hitJson · hl)))]
    -- HTML
    let items := hits.toList.map fun h =>
      let title := if h.data.title.isEmpty then h.data.id else h.data.title
      let link := if h.data.url.isEmpty then s!"/doc?id={percentEncode h.data.id}" else h.data.url
      s!"<li><a href=\"{htmlEscape link}\">{htmlEscape title}</a><br><span class=\"u\">{htmlEscape h.data.url}</span>" ++
      s!"<br><span class=\"s\">{markSnippet (docSnippet h.data hl)}</span></li>"
    let note := if res.relaxed then "<p class=\"s\">沒有文件包含全部的詞，改列出包含部分詞的結果。</p>" else ""
    let next := if offset + n < res.matched && hits.size == n then
        s!"<p><a href=\"/?q={percentEncode query}&amp;offset={offset + n}\">下一頁</a></p>" else ""
    let summary := if hits.isEmpty then s!"<p>找不到「{htmlEscape query}」</p>"
      else s!"<p class=\"s\">約 {res.matched} 筆（{took} 毫秒）</p>"
    return { contentType := "text/html; charset=utf-8",
             body := searchPage query (summary ++ note ++ s!"<ol start=\"{offset + 1}\">" ++ String.join items ++ "</ol>" ++ next) }
  | _ => return errorResponse 404 s!"沒有這個路徑：{r.path}"

/-! ## 網路 -/

open Std.Internal.UV Std.Net

private def await [Nonempty α] (p : IO.Promise (Except IO.Error α)) : IO α := do
  IO.ofExcept (← IO.wait p.result!)

private def findHeaderEnd (b : ByteArray) : Option Nat := Id.run do
  if b.size < 4 then return none
  for i in [0:b.size - 3] do
    if b[i]! == 13 && b[i+1]! == 10 && b[i+2]! == 13 && b[i+3]! == 10 then return some i
  return none

structure ServerConfig where
  host : String := "127.0.0.1"
  port : Nat := 8080
  maxHeader : Nat := 16384
  log : Bool := true
  /-- 處理這麼多個連線後就停（測試用）；`none` 是一直跑。 -/
  maxConns : Option Nat := none

/-- 由讀到的請求開頭（`hdrEnd` 是開頭結束的位置，沒讀完是 `none`）算出要送回的位元組。libuv 和 epoll 兩種伺服器共用。 -/
def respondBytes (getEngine : IO Engine) (cfg : ServerConfig) (buf : ByteArray) (hdrEnd : Option Nat) : IO ByteArray := do
  let resp ← match hdrEnd with
    | none =>
      if buf.size > cfg.maxHeader then pure (errorResponse 413 "請求開頭太長")
      else pure (errorResponse 400 "請求不完整")
    | some i =>
      match String.fromUTF8? (buf.extract 0 i) with
      | none => pure (errorResponse 400 "請求不是 UTF-8")
      | some head =>
        match parseRequest head with
        | .error msg => pure (errorResponse 400 msg)
        | .ok req =>
          let resp ← try handle (← getEngine) req
            catch err => pure (errorResponse 500 (toString err))
          if cfg.log then IO.eprintln s!"{req.method} {req.target} {resp.status}"
          pure resp
  let head := buf.size ≥ 4 && buf.extract 0 4 == "HEAD".toUTF8
  return resp.render head

/-- 處理一個連線（libuv）：讀請求開頭、處理、回應、關閉。 -/
def serveConn (getEngine : IO Engine) (cfg : ServerConfig) (c : TCP.Socket) : IO Unit := do
  try
    let mut buf : ByteArray := .empty
    let mut hdrEnd : Option Nat := none
    while hdrEnd.isNone && buf.size ≤ cfg.maxHeader do
      match ← await (← c.recv? 8192) with
      | none => break
      | some chunk =>
        buf := buf ++ chunk
        hdrEnd := findHeaderEnd buf
    let out ← respondBytes getEngine cfg buf hdrEnd
    let _ ← await (← c.send #[out])
    let _ ← await (← c.shutdown)
  catch err =>
    if cfg.log then IO.eprintln s!"連線錯誤：{err}"
  c.close

/-- 開始聽 `host:port`，一直跑下去（或處理完 `maxConns` 個連線）。用 libuv，每個連線一個執行緒。 -/
def runServer (getEngine : IO Engine) (cfg : ServerConfig) (onReady : IO Unit := pure ()) : IO Unit := do
  let some ip := IPv4Addr.ofString cfg.host
    | throw <| IO.userError s!"只支援 IPv4 位址：{cfg.host}"
  let s ← TCP.Socket.new
  s.bind (.v4 { addr := ip, port := cfg.port.toUInt16 })
  s.listen 128
  onReady
  let mut n := 0
  repeat
    if cfg.maxConns.any (n ≥ ·) then break
    let c ← await (← s.accept)
    n := n + 1
    if cfg.maxConns.isSome then serveConn getEngine cfg c
    else let _ ← IO.asTask (serveConn getEngine cfg c) (prio := .dedicated)
  s.close

/-! ## epoll 伺服器（Linux）

所有工作執行緒共用一個監聽 socket，各有自己的 epoll，用 EPOLLEXCLUSIVE 加入監聽 socket：
有新連線時核心只叫醒一個正在等的執行緒，每次只接一個連線，所以正在算查詢的執行緒不會搶走新連線。
連線的狀態只放在自己執行緒的表裡（不跨執行緒共用，Lean 就不會複製它）。
一個請求在處理時會佔住它的執行緒，所以工作執行緒數預設等於核心數。 -/

/-- 一個 epoll 連線的狀態：讀到的請求、要送的回應、已經送了多少。 -/
structure EConn where
  buf : ByteArray := .empty
  out : ByteArray := .empty
  off : Nat := 0
  writing : Bool := false

/-- 把回應送出去；送完就關閉連線（回傳 `none`），送不完就等可寫事件。 -/
private def flushConn (ep fd : UInt32) (c : EConn) : IO (Option EConn) := do
  let mut off := c.off
  while off < c.out.size do
    let n ← Net.send fd c.out off.toUSize
    if n == 0 then break
    off := off + n.toNat
  if off ≥ c.out.size then
    Net.close fd
    return none
  unless c.writing do Net.epollCtl ep 1 fd Net.evOut
  return some { c with off, writing := true }

/-- 處理一個連線上的事件；連線關閉時回傳 `none`。 -/
private def epollStep (getEngine : IO Engine) (cfg : ServerConfig) (ep fd : UInt32) (c : EConn) :
    IO (Option EConn) := do
  if c.writing then return ← flushConn ep fd c
  let mut buf := c.buf
  let mut eof := false
  let mut hdrEnd : Option Nat := none
  repeat
    match ← Net.recv fd 16384 with
    | none => break
    | some b =>
      if b.isEmpty then
        eof := true
        break
      buf := buf ++ b
      hdrEnd := findHeaderEnd buf
      if hdrEnd.isSome || buf.size > cfg.maxHeader then break
  if hdrEnd.isNone && !eof && buf.size ≤ cfg.maxHeader then
    return some { c with buf }
  if eof && buf.isEmpty then
    Net.close fd
    return none
  let out ← respondBytes getEngine cfg buf hdrEnd
  flushConn ep fd { out }

/-- 一個 epoll 工作執行緒：接連線、讀請求、回應，直到處理完 `maxConns` 個連線（`none` 是一直跑）。 -/
def epollWorker (getEngine : IO Engine) (cfg : ServerConfig) (lfd : UInt32) : IO Unit := do
  let ep ← Net.epollCreate
  Net.epollCtl ep 0 lfd (Net.evIn ||| Net.evExclusive)
  let step (fd : UInt32) (c : EConn) : IO (Option EConn) := do
    try epollStep getEngine cfg ep fd c
    catch err =>
      if cfg.log then IO.eprintln s!"連線錯誤：{err}"
      Net.close fd
      pure none
  let mut conns : Std.HashMap UInt32 EConn := {}
  let mut done := 0
  repeat
    if cfg.maxConns.any (done ≥ ·) then break
    let evs ← Net.epollWait ep 256 1000
    for ev in evs do
      let fd := (ev >>> 32).toUInt32
      if fd == lfd then
        if let some c ← Net.accept lfd then
          Net.epollCtl ep 0 c Net.evIn
          -- 請求通常已經到了，先試一次
          match ← step c {} with
          | some c' => conns := conns.insert c c'
          | none => done := done + 1
        continue
      let some c := conns[fd]? | continue
      conns := conns.erase fd
      match ← step fd c with
      | some c' => conns := conns.insert fd c'
      | none => done := done + 1
  for (fd, _) in conns.toList do Net.close fd
  Net.close ep

/-- 用 epoll 開始聽 `host:port`：`workers` 個工作執行緒（`maxConns` 有設時只用一個）。 -/
def runServerEpoll (getEngine : IO Engine) (cfg : ServerConfig) (workers : Nat)
    (onReady : IO Unit := pure ()) : IO Unit := do
  if (IPv4Addr.ofString cfg.host).isNone then
    throw <| IO.userError s!"只支援 IPv4 位址：{cfg.host}"
  let n := if cfg.maxConns.isSome then 1 else max 1 workers
  let lfd ← Net.listen cfg.host cfg.port.toUInt16 4096
  onReady
  let tasks ← (Array.range n).mapM fun _ =>
    IO.asTask (epollWorker getEngine cfg lfd) (prio := .dedicated)
  for t in tasks do
    match ← IO.wait t with
    | .ok () => pure ()
    | .error e => throw e
  Net.close lfd

/-- 網路後端：`epoll` 只在 Linux 上有，其他平台（或 `uv`）用 libuv。 -/
inductive NetBackend where
  | uv | epoll
  deriving BEq, Repr

/-- 開伺服器：`epoll` 在不支援的平台上自動改用 libuv。 -/
def serve (getEngine : IO Engine) (cfg : ServerConfig) (backend : NetBackend := .epoll)
    (workers : Nat := Net.numCores) (onReady : IO Unit := pure ()) : IO Unit :=
  if backend == .epoll && Net.epollSupported then runServerEpoll getEngine cfg workers onReady
  else runServer getEngine cfg onReady

end LeanSearch
