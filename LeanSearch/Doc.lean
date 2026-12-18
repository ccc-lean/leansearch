import Lean.Data.Json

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

/-- 讀 JSONL 內容。空行與 `#` 開頭的行略過。回傳文件和錯誤訊息（含行號）。 -/
def parseJsonl (content : String) : Array Doc × Array String := Id.run do
  let mut docs := #[]
  let mut errs := #[]
  let mut lineNo := 0
  for line in content.splitOn "\n" do
    lineNo := lineNo + 1
    let line := line.trimAscii.toString
    if line.isEmpty || line.startsWith "#" then continue
    match Json.parse line >>= Doc.fromJson? with
    | .ok d => docs := docs.push d
    | .error e => errs := errs.push s!"第 {lineNo} 行：{e}"
  return (docs, errs)

def readJsonl (path : System.FilePath) : IO (Array Doc × Array String) := do
  return parseJsonl (← IO.FS.readFile path)

end LeanSearch
