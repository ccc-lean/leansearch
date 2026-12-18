/-!
# URL 解析與正規化

只處理爬蟲需要的部分：`scheme://host[:port]/path?query#fragment`。

正規化規則：
- scheme 和 host 轉小寫，去掉預設埠（http 80、https 443）。
- 去掉 `#` 片段。
- 路徑空白時補 `/`，並處理 `.` 和 `..`。
- 支援 http、https、file 三種 scheme，其他（mailto、javascript…）一律不收。
-/

namespace LeanSearch

structure Url where
  scheme : String
  host : String
  port : Option Nat := none
  path : String := "/"
  query : String := ""
  deriving Inhabited, BEq, Repr

namespace Url

def defaultPort (scheme : String) : Option Nat :=
  if scheme == "http" then some 80 else if scheme == "https" then some 443 else none

def supportedSchemes : List String := ["http", "https", "file"]

/-- 處理路徑中的 `.` 和 `..`。 -/
def normalizePath (path : String) : String := Id.run do
  let segs := path.splitOn "/"
  let mut out : Array String := #[]
  for s in segs.drop 1 do
    if s == "." then continue
    else if s == ".." then out := out.pop
    else out := out.push s
  -- 路徑以 `/.` 或 `/..` 結尾時，結果仍是目錄
  let last := segs.getLast?.getD ""
  if last == "." || last == ".." then out := out.push ""
  return "/" ++ "/".intercalate out.toList

def authority (u : Url) : String :=
  match u.port with
  | some p => s!"{u.host}:{p}"
  | none => u.host

def toString (u : Url) : String :=
  let q := if u.query.isEmpty then "" else "?" ++ u.query
  s!"{u.scheme}://{u.authority}{u.path}{q}"

instance : ToString Url := ⟨Url.toString⟩

/-- 以 `scheme://` 開頭才算絕對網址。 -/
def schemeOf? (s : String) : Option String :=
  match s.splitOn ":" with
  | sch :: _ :: _ =>
    if !sch.isEmpty && sch.all (fun c => c.isAlphanum || c == '+' || c == '-' || c == '.')
       && sch.front.isAlpha then some sch.toLower else none
  | _ => none

private def dropFragment (s : String) : String := (s.splitOn "#").head!

private def splitQuery (s : String) : String × String :=
  match s.splitOn "?" with
  | p :: rest => (p, "?".intercalate rest)
  | [] => (s, "")

/-- 解析絕對網址。 -/
def parse? (s : String) : Option Url := do
  let s := dropFragment s.trimAscii.toString
  let sch ← schemeOf? s
  unless supportedSchemes.contains sch do none
  let rest := s.drop (sch.length + 1) |>.toString
  unless rest.startsWith "//" do none
  let rest := rest.drop 2 |>.toString
  -- authority 到第一個 / 或 ? 為止
  let authEnd := (rest.toList.findIdx? fun c => c == '/' || c == '?').getD rest.length
  let auth := (rest.take authEnd).toString
  let after := (rest.drop authEnd).toString
  -- 去掉 user:pass@
  let auth := (auth.splitOn "@").getLast!
  let (host, port) ← match auth.splitOn ":" with
    | [h] => some (h, none)
    | [h, p] => if p.isEmpty then some (h, none) else p.toNat?.map fun n => (h, some n)
    | _ => none
  let host := host.toLower
  if host.isEmpty && sch != "file" then none
  let port := if port == defaultPort sch then none else port
  let (path, query) := splitQuery after
  let path := if path.isEmpty then "/" else normalizePath path
  return { scheme := sch, host, port, path, query }

/-- 目前網址所在的目錄（到最後一個 `/` 為止）。 -/
def dirPath (u : Url) : String :=
  let segs := u.path.splitOn "/"
  "/".intercalate (segs.dropLast) ++ "/"

/-- 把頁面上的連結（可能是相對路徑）解析成絕對網址。 -/
def resolve (base : Url) (ref : String) : Option Url :=
  let ref := ref.trimAscii.toString
  if ref.isEmpty then some { base with }
  else if (schemeOf? ref).isSome then parse? ref
  else if ref.startsWith "//" then parse? (base.scheme ++ ":" ++ ref)
  else if ref.startsWith "#" then some base
  else
    let ref := dropFragment ref
    let origin := s!"{base.scheme}://{base.authority}"
    if ref.startsWith "/" then parse? (origin ++ ref)
    else if ref.startsWith "?" then parse? (origin ++ base.path ++ ref)
    else parse? (origin ++ base.dirPath ++ ref)

/-- 正規化一個網址字串；不合法時回傳 none。 -/
def normalize? (s : String) : Option String := (parse? s).map Url.toString

end Url
end LeanSearch
