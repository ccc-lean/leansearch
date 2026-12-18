import Lean.Data.Json
import LeanSearch.Doc
import LeanSearch.Glob
import LeanSearch.Tokenize

/-!
# 過濾條件

決定一份文件要不要收進索引。爬蟲（收錄前）、`leansearch filter`、`leansearch index --filter`
都用同一套條件。所有條件都要符合才收；沒設定的條件不檢查。

```json
{
  "minChars": 50,                       內文（含標題）至少幾個字
  "maxChars": 200000,                   最多幾個字
  "mustContainAny": ["lean", "lean4"],  至少出現其中一個詞（以分詞比對，不分大小寫）
  "mustContainAll": ["theorem"],        每個詞都要出現
  "mustNotContain": ["lean3"],          出現任何一個就不收
  "include": ["https://github.com/*"],  網址要符合其中一個樣式
  "exclude": ["*/issues/*"],            網址符合就不收
  "languages": ["en", "zh"],            meta.lang 的開頭（沒有 lang 的文件照收）
  "tagsAny": ["lean4", "lean"],         標籤至少有一個
  "meta": {"language": "Lean*"},        meta 欄位要符合樣式（字串）
  "metaMin": {"stars": 1}               meta 數值欄位的下限
}
```
-/

namespace LeanSearch
open Lean

structure DocFilter where
  minChars : Nat := 0
  maxChars : Option Nat := none
  mustContainAny : Array String := #[]
  mustContainAll : Array String := #[]
  mustNotContain : Array String := #[]
  includeUrls : Array String := #[]
  excludeUrls : Array String := #[]
  languages : Array String := #[]
  tagsAny : Array String := #[]
  metaGlob : Array (String × String) := #[]
  metaMin : Array (String × Float) := #[]
  deriving Inhabited, Repr

namespace DocFilter

def isEmpty (f : DocFilter) : Bool :=
  f.minChars == 0 && f.maxChars.isNone && f.mustContainAny.isEmpty && f.mustContainAll.isEmpty &&
  f.mustNotContain.isEmpty && f.includeUrls.isEmpty && f.excludeUrls.isEmpty && f.languages.isEmpty &&
  f.tagsAny.isEmpty && f.metaGlob.isEmpty && f.metaMin.isEmpty

private def getOr {α} [FromJson α] (j : Json) (k : String) (d : α) : Except String α :=
  match j.getObjVal? k with
  | .ok v => Lean.fromJson? v |>.mapError (s!"filter.{k}：" ++ ·)
  | .error _ => .ok d

private def objPairs (j : Json) (k : String) : Except String (Array (String × Json)) :=
  match j.getObjVal? k with
  | .ok (.obj kvs) => .ok (kvs.toArray.map fun ⟨a, b⟩ => (a, b))
  | .ok _ => .error s!"filter.{k} 要是物件"
  | .error _ => .ok #[]

def fromJson? (j : Json) : Except String DocFilter := do
  let metaGlob ← (← objPairs j "meta").mapM fun (k, v) => match v with
    | .str s => pure (k, s)
    | _ => throw s!"filter.meta.{k} 要是字串"
  let metaMin ← (← objPairs j "metaMin").mapM fun (k, v) => match v with
    | .num n => pure (k, n.toFloat)
    | _ => throw s!"filter.metaMin.{k} 要是數字"
  let maxChars : Option Nat ← match j.getObjVal? "maxChars" with
    | .ok v => some <$> ((Lean.fromJson? v : Except String Nat).mapError ("filter.maxChars：" ++ ·))
    | .error _ => pure none
  return {
    minChars := ← getOr j "minChars" 0
    maxChars := maxChars
    mustContainAny := ← getOr j "mustContainAny" #[]
    mustContainAll := ← getOr j "mustContainAll" #[]
    mustNotContain := ← getOr j "mustNotContain" #[]
    includeUrls := ← getOr j "include" #[]
    excludeUrls := ← getOr j "exclude" #[]
    languages := ← getOr j "languages" #[]
    tagsAny := ← getOr j "tagsAny" #[]
    metaGlob := metaGlob
    metaMin := metaMin }

/-- 文件裡的詞（標題、標籤、內文）。 -/
private def docTerms (d : Doc) : Std.HashSet String :=
  let all := d.title ++ " " ++ " ".intercalate d.tags.toList ++ " " ++ d.body
  Std.HashSet.ofArray (tokenize all)

/-- 一個詞（可能被切成多個 token，例如 `lean4` 或中文）是否出現：每個 token 都要在文件裡。 -/
private def hasWord (terms : Std.HashSet String) (w : String) : Bool :=
  let ts := tokenize w
  !ts.isEmpty && ts.all terms.contains

private def metaStr (d : Doc) (k : String) : Option String :=
  match d.extra.getObjVal? k with
  | .ok (.str s) => some s
  | .ok (.num n) => some (toString n)
  | .ok (.bool b) => some (toString b)
  | _ => none

private def metaNum (d : Doc) (k : String) : Option Float :=
  match d.extra.getObjVal? k with
  | .ok (.num n) => some n.toFloat
  | _ => none

private def fmtNum (x : Float) : String :=
  if x == x.floor && x ≥ 0 && x < 1e15 then toString x.toUInt64 else toString x

/-- 檢查文件；收的話回傳 none，不收時回傳原因。 -/
def check (f : DocFilter) (d : Doc) : Option String := Id.run do
  let chars := d.title.length + d.body.length
  if chars < f.minChars then return some s!"太短（{chars} 字）"
  if let some m := f.maxChars then
    if chars > m then return some s!"太長（{chars} 字）"
  if !f.includeUrls.isEmpty && !globAny f.includeUrls d.url then return some "網址不符合 include"
  if globAny f.excludeUrls d.url then return some "網址符合 exclude"
  if !f.languages.isEmpty then
    if let some lang := metaStr d "lang" then
      let lang := lang.toLower
      if !lang.isEmpty && !f.languages.any (fun l => lang.startsWith l.toLower) then
        return some s!"語言 {lang}"
  if !f.tagsAny.isEmpty then
    let tags := d.tags.map (·.toLower)
    unless f.tagsAny.any (fun t => tags.contains t.toLower) do return some "沒有指定的標籤"
  for (k, pat) in f.metaGlob do
    match metaStr d k with
    | some v => unless globMatch pat v do return some s!"meta.{k} = {v}"
    | none => return some s!"沒有 meta.{k}"
  for (k, lo) in f.metaMin do
    match metaNum d k with
    | some v => if v < lo then return some s!"meta.{k} = {fmtNum v} 小於 {fmtNum lo}"
    | none => return some s!"沒有 meta.{k}"
  if f.mustContainAny.isEmpty && f.mustContainAll.isEmpty && f.mustNotContain.isEmpty then return none
  let terms := docTerms d
  if !f.mustContainAny.isEmpty && !f.mustContainAny.any (hasWord terms) then
    return some "沒有出現任何必要的詞"
  for w in f.mustContainAll do
    unless hasWord terms w do return some s!"沒有出現「{w}」"
  for w in f.mustNotContain do
    if hasWord terms w then return some s!"出現排除的詞「{w}」"
  return none

def accepts (f : DocFilter) (d : Doc) : Bool := (f.check d).isNone

/-- 讀過濾條件檔：可以是過濾條件物件本身，或含 `filter` 欄位的爬蟲設定檔。 -/
def fromConfigJson? (j : Json) : Except String DocFilter :=
  match j.getObjVal? "filter" with
  | .ok f => fromJson? f
  | .error _ => fromJson? j

end DocFilter
end LeanSearch
