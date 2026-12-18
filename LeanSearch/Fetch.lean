import Lean.Data.Json
import LeanSearch.Html
import LeanSearch.Doc
import Std.Data.HashSet

/-!
# 抓取網頁

Lean 核心沒有 HTTP client，這裡呼叫系統的 `curl`。
抓取函式的型別是 `Fetcher`，測試時可以換成假的（不連網）。
-/

namespace LeanSearch
open Lean

structure FetchOptions where
  userAgent : String := "leansearch/1.6 (+https://github.com/ccc-lean/leansearch)"
  timeoutSec : Nat := 20
  maxBytes : Nat := 5000000
  maxRedirects : Nat := 5
  /-- 額外的請求標頭，例如 `Authorization: Bearer …`、`If-None-Match: …`。 -/
  headers : Array String := #[]
  deriving Inhabited

structure Response where
  url : String
  finalUrl : String := url
  status : Nat := 0
  contentType : String := ""
  headers : Array (String × String) := #[]
  body : String := ""
  /-- 連線失敗、逾時、檔案太大等錯誤（不是 HTTP 狀態碼）。 -/
  error : Option String := none
  deriving Inhabited, Repr

def Response.ok (r : Response) : Bool := r.error.isNone && 200 ≤ r.status && r.status < 300

def Response.header? (r : Response) (name : String) : Option String :=
  let n := name.toLower
  (r.headers.find? (·.1 == n)).map (·.2)

/-- 抓取函式：給網址和額外標頭，回傳回應。 -/
abbrev Fetcher := String → Array String → IO Response

/-- UTF-8 解碼；遇到不合法的位元組換成 U+FFFD，不會失敗。 -/
def decodeUtf8Lossy (bs : ByteArray) : String := Id.run do
  if let some s := String.fromUTF8? bs then return s
  let mut out : Array Char := #[]
  let mut i := 0
  let n := bs.size
  let cont (k : Nat) : Bool := k < n && bs[k]! &&& 0xC0 == 0x80
  while i < n do
    let b := bs[i]!.toNat
    if b < 0x80 then
      out := out.push (Char.ofNat b); i := i + 1
    else if b &&& 0xE0 == 0xC0 && cont (i+1) then
      out := out.push (Char.ofNat (((b &&& 0x1F) <<< 6) ||| (bs[i+1]!.toNat &&& 0x3F))); i := i + 2
    else if b &&& 0xF0 == 0xE0 && cont (i+1) && cont (i+2) then
      out := out.push (Char.ofNat (((b &&& 0x0F) <<< 12) ||| ((bs[i+1]!.toNat &&& 0x3F) <<< 6) |||
        (bs[i+2]!.toNat &&& 0x3F))); i := i + 3
    else if b &&& 0xF8 == 0xF0 && cont (i+1) && cont (i+2) && cont (i+3) then
      out := out.push (Char.ofNat (((b &&& 0x07) <<< 18) ||| ((bs[i+1]!.toNat &&& 0x3F) <<< 12) |||
        ((bs[i+2]!.toNat &&& 0x3F) <<< 6) ||| (bs[i+3]!.toNat &&& 0x3F))); i := i + 4
    else
      out := out.push '\uFFFD'; i := i + 1
  return String.ofList out.toList

/-- 解析 curl `-D` 寫出的標頭；跟隨轉址時有多段，只取最後一段。 -/
def parseHeaders (raw : String) : Array (String × String) := Id.run do
  let mut cur : Array (String × String) := #[]
  for line in raw.splitOn "\n" do
    let line := line.trimAscii.toString
    if line.startsWith "HTTP/" then cur := #[]
    else match line.splitOn ":" with
      | k :: rest@(_ :: _) =>
        cur := cur.push (k.trimAscii.toString.toLower, (":".intercalate rest).trimAscii.toString)
      | _ => pure ()
  return cur

/-- 依副檔名猜內容型別（給 file:// 用）。 -/
def guessContentType (url : String) : String :=
  let path := ((url.splitOn "?").head!).toLower
  if path.endsWith ".html" || path.endsWith ".htm" || path.endsWith "/" then "text/html"
  else if path.endsWith ".md" || path.endsWith ".markdown" then "text/markdown"
  else if path.endsWith ".txt" then "text/plain"
  else "application/octet-stream"

/-- 用 curl 抓一個網址。 -/
def curlFetch (opts : FetchOptions := {}) (url : String) (extraHeaders : Array String := #[]) :
    IO Response := do
  let (hb, bodyPath) ← IO.FS.createTempFile
  hb.flush
  let (hh, headPath) ← IO.FS.createTempFile
  hh.flush
  let mut args : Array String := #["-sS", "-L", "--max-redirs", toString opts.maxRedirects,
    "--max-time", toString opts.timeoutSec, "--max-filesize", toString opts.maxBytes,
    "-A", opts.userAgent, "-D", headPath.toString, "-o", bodyPath.toString,
    "-w", "%{http_code}\n%{content_type}\n%{url_effective}"]
  for h in opts.headers ++ extraHeaders do
    args := args ++ #["-H", h]
  args := args ++ #["--url", url]
  let out ← IO.Process.output { cmd := "curl", args }
  let body ← try decodeUtf8Lossy <$> IO.FS.readBinFile bodyPath catch _ => pure ""
  let rawHeaders ← try IO.FS.readFile headPath catch _ => pure ""
  try IO.FS.removeFile bodyPath catch _ => pure ()
  try IO.FS.removeFile headPath catch _ => pure ()
  let lines := (out.stdout.splitOn "\n").toArray
  let status := (lines[0]?.getD "0").trimAscii.toString.toNat?.getD 0
  let contentType := (lines[1]?.getD "").trimAscii.toString
  let finalUrl := (lines[2]?.getD url).trimAscii.toString
  let error := if out.exitCode == 0 then none
    else some s!"curl 結束碼 {out.exitCode}：{out.stderr.trimAscii}"
  -- file:// 沒有 HTTP 狀態碼和內容型別：讀得到就當 200，型別看副檔名
  let (status, contentType) :=
    if url.startsWith "file:" && out.exitCode == 0 then (200, guessContentType url)
    else (status, contentType)
  return {
    url := url
    finalUrl := if finalUrl.isEmpty then url else finalUrl
    status := status
    contentType := contentType
    headers := parseHeaders rawHeaders
    body := body
    error := error }

def curlFetcher (opts : FetchOptions := {}) : Fetcher := fun url hs => curlFetch opts url hs

/-- 假的抓取函式：從表格回應，找不到就 404。給測試用。 -/
def mapFetcher (pages : List (String × String × String)) : Fetcher := fun url _ => do
  match pages.find? (·.1 == url) with
  | some (_, ct, body) => return { url, status := 200, contentType := ct, body }
  | none => return { url, status := 404, contentType := "text/plain", body := "not found" }

def isHtmlType (ct : String) : Bool :=
  let ct := ct.toLower
  ct.startsWith "text/html" || ct.startsWith "application/xhtml"

def isTextType (ct : String) : Bool :=
  let ct := ct.toLower
  ct.startsWith "text/plain" || ct.startsWith "text/markdown" || ct.startsWith "text/x-markdown"

/-- 從 Markdown 或純文字抓連結：`[文字](網址)`、`<網址>` 和裸露的 http(s) 網址。 -/
def textLinks (body : String) (base : Option Url) : Array Link := Id.run do
  let cs := body.toList.toArray
  let n := cs.size
  let mut out : Array Link := #[]
  let mut seen : Std.HashSet String := {}
  let mut i := 0
  let stopChar (c : Char) : Bool := c.isWhitespace || c == ')' || c == '>' || c == '"' || c == '\'' || c == ']'
  while i < n do
    let c := cs[i]!
    let mut raw : Option String := none
    let mut next := i + 1
    if c == ']' && i + 1 < n && cs[i+1]! == '(' then
      let mut j := i + 2
      while j < n && !stopChar cs[j]! do j := j + 1
      raw := some (String.ofList (cs.extract (i + 2) j).toList)
      next := j
    else if c == 'h' && (i == 0 || !(cs[i-1]!.isAlphanum || cs[i-1]! == '(' || cs[i-1]! == '<')) then
      let head := String.ofList (cs.extract i (min n (i + 8))).toList
      if head.startsWith "https://" || head.startsWith "http://" then
        let mut j := i
        while j < n && !stopChar cs[j]! do j := j + 1
        raw := some (String.ofList (cs.extract i j).toList)
        next := j
    else if c == '<' then
      let head := String.ofList (cs.extract (i + 1) (min n (i + 9))).toList
      if head.startsWith "https://" || head.startsWith "http://" then
        let mut j := i + 1
        while j < n && !stopChar cs[j]! do j := j + 1
        raw := some (String.ofList (cs.extract (i + 1) j).toList)
        next := j
    if let some r := raw then
      -- 去掉句尾標點
      let r := (r.dropEndWhile fun ch => ch == '.' || ch == ',' || ch == ';' || ch == ':').toString
      let abs := match base with
        | some b => (b.resolve r).map Url.toString
        | none => Url.normalize? r
      if let some u := abs then
        unless seen.contains u do
          seen := seen.insert u
          out := out.push { url := u }
    i := next
  return out

/-- 抓下來的頁面：轉好的文件，加上連結和 robots 標記。 -/
structure Page where
  doc : Doc
  links : Array Link := #[]
  noindex : Bool := false
  nofollow : Bool := false
  deriving Inhabited

/-- 把回應的 ETag、Last-Modified 記到文件的 meta，之後更新時可以用條件請求。 -/
def addValidators (r : Response) (extra : Json) : Json := Id.run do
  let mut fields : List (String × Json) := match extra with
    | .obj kvs => kvs.toList
    | _ => []
  for (h, k) in [("etag", "etag"), ("last-modified", "lastModified")] do
    if let some v := r.header? h then
      fields := fields.filter (·.1 != k) ++ [(k, Json.str v)]
  return if fields.isEmpty then extra else Json.mkObj fields

/-- 把回應轉成頁面；不支援的內容型別回傳 none。 -/
def responseToPage (r : Response) : Option Page :=
  let url := (Url.normalize? r.finalUrl).getD r.finalUrl
  if isHtmlType r.contentType || (r.contentType.isEmpty && (r.body.splitOn "<html").length > 1) then
    let p := parseHtml r.body (Url.parse? url)
    let body := if p.description.isEmpty then p.text else p.description ++ "\n\n" ++ p.text
    let extra := Json.mkObj [("description", p.description), ("lang", p.lang),
      ("canonical", match p.canonical with | some c => Json.str c | none => Json.null)]
    some { doc := { id := url, url, title := p.title, body, extra := addValidators r extra }, links := p.links,
           noindex := p.noindex, nofollow := p.nofollow }
  else if isTextType r.contentType then
    let title := ((r.body.splitOn "\n").find? (!·.trimAscii.isEmpty)).getD ""
    let title := (title.trimAscii.toString.dropWhile (· == '#')).trimAscii.toString
    some { doc := { id := url, url, title, body := r.body, extra := addValidators r Json.null },
           links := textLinks r.body (Url.parse? url) }
  else none

end LeanSearch
