import LeanSearch

open LeanSearch Lean

def usage : String := "leansearch " ++ LeanSearch.version ++ "
用法：
  leansearch search <docs.jsonl> [-n 筆數] [--json] <查詢…>   搜尋文件
  leansearch stats <docs.jsonl>                               顯示索引統計
  leansearch tokenize <文字…>                                 顯示分詞結果
  leansearch version
"

structure SearchOpts where
  limit : Nat := 10
  json : Bool := false
  words : Array String := #[]

partial def parseSearchOpts (args : List String) (o : SearchOpts := {}) : Except String SearchOpts :=
  match args with
  | [] => .ok o
  | "-n" :: n :: rest =>
    match n.toNat? with
    | some k => parseSearchOpts rest { o with limit := k }
    | none => .error s!"-n 後面要接數字，收到 {n}"
  | "--json" :: rest => parseSearchOpts rest { o with json := true }
  | w :: rest => parseSearchOpts rest { o with words := o.words.push w }

def loadIndex (path : String) : IO Index := do
  let (docs, errs) ← readJsonl path
  for e in errs do IO.eprintln s!"略過 {path} {e}"
  return Index.build docs

def cmdSearch (path : String) (args : List String) : IO UInt32 := do
  let o ← match parseSearchOpts args with
    | .ok o => pure o
    | .error e => IO.eprintln e; return 2
  let query := " ".intercalate o.words.toList
  if query.isEmpty then
    IO.eprintln "請給查詢字串"
    return 2
  let ix ← loadIndex path
  let hits := ix.search query o.limit
  if o.json then
    let arr := hits.map fun h =>
      let d := ix.docs[h.doc]!
      Json.mkObj [("id", d.id), ("url", d.url), ("title", d.title),
        ("score", toJson h.score), ("snippet", snippet d.body query)]
    IO.println (Json.mkObj [("query", query), ("total", hits.size), ("hits", Json.arr arr)]).compress
  else
    if hits.isEmpty then
      IO.println s!"找不到「{query}」"
    for h in hits, i in [1:hits.size+1] do
      let d := ix.docs[h.doc]!
      let title := if d.title.isEmpty then d.id else d.title
      IO.println s!"{i}. {title}  ({fmtScore h.score})"
      unless d.url.isEmpty do IO.println s!"   {d.url}"
      let sn := snippet d.body query
      unless sn.isEmpty do IO.println s!"   {sn}"
  return 0

def cmdStats (path : String) : IO UInt32 := do
  let ix ← loadIndex path
  IO.println s!"文件數：{ix.numDocs}"
  IO.println s!"詞數：{ix.postings.size}"
  let np := ix.postings.fold (fun acc _ ps => acc + ps.size) 0
  IO.println s!"postings 數：{np}"
  IO.println s!"平均文件長度：{ix.avgLen}"
  return 0

def main (args : List String) : IO UInt32 := do
  match args with
  | "search" :: path :: rest => cmdSearch path rest
  | "stats" :: path :: _ => cmdStats path
  | "tokenize" :: rest =>
    IO.println (" | ".intercalate (tokenize (" ".intercalate rest)).toList)
    return 0
  | ["version"] | ["--version"] => IO.println LeanSearch.version; return 0
  | ["help"] | ["--help"] | ["-h"] | [] => IO.print usage; return 0
  | _ => IO.eprint usage; return 2
