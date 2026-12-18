import LeanSearch.Tokenize

/-!
# 摘要

在內文裡找第一個查詢詞出現的地方，取前後一段文字，並用【】標出命中的詞。
-/

namespace LeanSearch

private def lowerArr (s : String) : Array Char :=
  (s.toList.map normalizeChar).toArray

/-- 在 `hay` 從 `start` 開始找 `needle`，回傳位置。 -/
def findFrom (hay needle : Array Char) (start : Nat := 0) : Option Nat := Id.run do
  if needle.isEmpty || needle.size > hay.size then return none
  for i in [start:hay.size - needle.size + 1] do
    let mut ok := true
    for j in [0:needle.size] do
      if hay[i + j]! != needle[j]! then
        ok := false
        break
    if ok then return some i
  return none

private def collapseSpaces (cs : List Char) : String := Id.run do
  let mut out : Array Char := #[]
  let mut prevSpace := false
  for c in cs do
    if c.isWhitespace then
      unless prevSpace do out := out.push ' '
      prevSpace := true
    else
      out := out.push c
      prevSpace := false
  return String.ofList out.toList

/-- 產生摘要：`width` 是大約的字元數。 -/
def snippet (body query : String) (width : Nat := 160) : String := Id.run do
  let orig := body.toList.toArray
  if orig.isEmpty then return ""
  let lower := lowerArr body
  let terms := (uniqueTokens query).map fun t => t.toList.toArray
  -- 查詢有中文雙字詞時，不單獨標出中文單字，避免整段都是【】
  let hasBigram := terms.any fun t => t.size == 2 && t.all isCJK
  let terms := if hasBigram then terms.filter (fun t => !(t.size == 1 && isCJK t[0]!)) else terms
  -- 找最早出現的詞
  let mut best : Option Nat := none
  for t in terms do
    if let some i := findFrom lower t then
      best := match best with
        | some b => some (min b i)
        | none => some i
  let center := best.getD 0
  let start := if center > width / 3 then center - width / 3 else 0
  let stop := min orig.size (start + width)
  -- 標出命中的詞（較長的詞優先）
  let terms := terms.qsort (fun a b => a.size > b.size)
  let mut out : Array Char := #[]
  let mut i := start
  while i < stop do
    let mut matched := 0
    for t in terms do
      if matched == 0 && i + t.size ≤ stop then
        if (List.range t.size).all (fun j => lower[i + j]! == t[j]!) then
          -- 英數字的詞要在詞邊界上才算
          let leftOk := i == 0 || !(isWordChar lower[i-1]!) || !(isWordChar t[0]!)
          let rightOk := i + t.size ≥ lower.size || !(isWordChar lower[i + t.size]!) || !(isWordChar t[t.size-1]!)
          if leftOk && rightOk then matched := t.size
    if matched > 0 then
      out := out.push '【'
      for j in [0:matched] do out := out.push orig[i + j]!
      out := out.push '】'
      i := i + matched
    else
      out := out.push orig[i]!
      i := i + 1
  let pre := if start > 0 then "…" else ""
  let post := if stop < orig.size then "…" else ""
  return pre ++ (collapseSpaces out.toList).trimAscii.toString ++ post

end LeanSearch
