import Lean.Data.Json
import LeanSearch.FastJson
import LeanSearch.Par

/-!
# 文件

所有來源（爬蟲、GitHub 轉接器、匯入工具）都輸出同一種文件格式：JSONL，一行一份文件。

```json
{"id": "...", "url": "...", "title": "...", "body": "...", "tags": ["..."], "meta": {...}}
```

只有 `id` 是必填；沒有 `id` 時用 `url`。
-/

namespace LeanSearch
open Lean

/-- `extra` 對應 JSON 的 `meta` 欄位（`meta` 是 Lean 的保留字）。 -/
structure Doc where
  id : String
  url : String := ""
  title : String := ""
  body : String := ""
  tags : Array String := #[]
  extra : Json := Json.null
  deriving Inhabited

private def strField (j : Json) (k : String) : String :=
  match j.getObjValAs? String k with
  | .ok s => s
  | .error _ => ""

/-- 從一個 JSON 物件讀出文件。 -/
def Doc.fromJson? (j : Json) : Except String Doc := do
  let url := strField j "url"
  let id := strField j "id"
  let id := if id.isEmpty then url else id
  if id.isEmpty then throw "文件缺少 id 和 url"
  let tags := match j.getObjValAs? (Array String) "tags" with
    | .ok ts => ts
    | .error _ => #[]
  let extra := (j.getObjVal? "meta").toOption.getD Json.null
  return { id, url, title := strField j "title", body := strField j "body", tags, extra }

def Doc.toJson (d : Doc) : Json :=
  Json.mkObj [("id", d.id), ("url", d.url), ("title", d.title), ("body", d.body),
    ("tags", Json.arr (d.tags.map Json.str)), ("meta", d.extra)]

/-- 一行 JSON（和 `d.toJson.compress` 完全相同，但直接寫位元組）。 -/
def Doc.toLine (d : Doc) : String := Id.run do
  let lit (out : ByteArray) (s : String) := out ++ s.toUTF8
  let mut out := ByteArray.emptyWithCapacity (d.body.utf8ByteSize + d.title.utf8ByteSize + 128)
  out := lit out "{\"body\":"
  out := FastJson.pushStr out d.body
  out := lit out ",\"id\":"
  out := FastJson.pushStr out d.id
  out := lit out ",\"meta\":"
  out := lit out d.extra.compress
  out := lit out ",\"tags\":["
  for h : i in [0:d.tags.size] do
    if i > 0 then out := out.push 44
    out := FastJson.pushStr out d.tags[i]
  out := lit out "],\"title\":"
  out := FastJson.pushStr out d.title
  out := lit out ",\"url\":"
  out := FastJson.pushStr out d.url
  out := out.push 125
  return String.fromUTF8! out

/-- 一行文件（`b[start:stop]`）。 -/
def Doc.parseBytes (b : ByteArray) (start stop : Nat) : Except String Doc :=
  FastJson.parseBytes b start stop >>= Doc.fromJson?

@[inline] private def isAsciiWs (c : UInt8) : Bool := c == 32 || (9 ≤ c && c ≤ 13)

/-- 解析從 `lo` 開始、在 `hi` 之前開頭的那些行（`lo` 要是某一行的開頭）。
回傳文件、錯誤（段內行號，從 1 起算）和行數。 -/
def parseJsonlRange (b : ByteArray) (lo hi : Nat) : Array Doc × Array (Nat × String) × Nat := Id.run do
  let mut docs := #[]
  let mut errs := #[]
  let mut lineNo := 0
  let mut a := lo
  while a < hi do
    lineNo := lineNo + 1
    let e := FastJson.findByte b b.size a 10
    -- 去掉前後空白
    let mut s := a
    while s < e && isAsciiWs b[s]! do s := s + 1
    let mut t := e
    while t > s && isAsciiWs b[t - 1]! do t := t - 1
    if s < t && b[s]! != 35 then
      match Doc.parseBytes b s t with
      | .ok d => docs := docs.push d
      | .error err => errs := errs.push (lineNo, err)
    a := e + 1
  return (docs, errs, lineNo)

/-- 讀 JSONL 內容（位元組）。空行與 `#` 開頭的行略過。回傳文件和錯誤訊息（含行號）。
`jobs` 是平行解析的段數（0 表示用全部核心）；結果和依序解析一樣。 -/
def parseJsonlBytes (b : ByteArray) (jobs : Nat := 1) : Array Doc × Array String := Id.run do
  let jobs := Par.resolve jobs
  -- 每段從某一行的開頭起算；最後一段到 b.size + 1（檔尾那一行也算）
  let mut starts : Array Nat := #[0]
  if b.size ≥ 1 <<< 16 then
    for k in [1:jobs] do
      let p := FastJson.findByte b b.size (b.size * k / jobs) 10 + 1
      if p > starts.back! && p ≤ b.size then starts := starts.push p
  starts := starts.push (b.size + 1)
  let rs := (Array.range (starts.size - 1)).map fun k => (starts[k]!, starts[k + 1]!)
  let parts := Par.mapRanges jobs rs fun lo hi => parseJsonlRange b lo hi
  let mut docs := Array.mkEmpty (parts.foldl (· + ·.1.size) 0)
  let mut errs := #[]
  let mut base := 0
  for (ds, es, n) in parts do
    docs := docs ++ ds
    for (l, err) in es do errs := errs.push s!"第 {base + l} 行：{err}"
    base := base + n
  return (docs, errs)

/-- 讀 JSONL 內容。空行與 `#` 開頭的行略過。回傳文件和錯誤訊息（含行號）。 -/
def parseJsonl (content : String) : Array Doc × Array String :=
  parseJsonlBytes content.toUTF8

def readJsonl (path : System.FilePath) (jobs : Nat := 1) : IO (Array Doc × Array String) := do
  return parseJsonlBytes (← IO.FS.readBinFile path) jobs

end LeanSearch
