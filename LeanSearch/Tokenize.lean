import Std.Data.HashSet
/-!
# 分詞器

- 英數字：轉小寫，遇到空白、標點就切開（`_` 和 `.` 也算分隔，`Nat.add_comm` 會切成 `nat`、`add`、`comm`）。
- 中日韓文字：一段連續的 CJK 字切成單字（unigram）加相鄰雙字（bigram）。
- 其他非 ASCII 字元（例如 `ℕ`、`α`、`é`）當成一般文字的一部分。
-/

namespace LeanSearch

/-- 是否為中日韓文字（漢字、假名、諺文）。 -/
def isCJK (c : Char) : Bool :=
  let n := c.toNat
  (0x4E00 ≤ n && n ≤ 0x9FFF) ||   -- CJK 統一漢字
  (0x3400 ≤ n && n ≤ 0x4DBF) ||   -- 擴充 A
  (0xF900 ≤ n && n ≤ 0xFAFF) ||   -- 相容漢字
  (0x20000 ≤ n && n ≤ 0x2FA1F) || -- 擴充 B 以後
  (0x3040 ≤ n && n ≤ 0x30FF) ||   -- 平假名、片假名
  (0xAC00 ≤ n && n ≤ 0xD7AF)      -- 諺文

/-- 非 ASCII 的分隔字元：一般標點、CJK 標點、全形標點、不換行空白等。 -/
def isUnicodeSeparator (c : Char) : Bool :=
  let n := c.toNat
  n == 0xA0 || n == 0xAB || n == 0xBB || n == 0xB7 ||
  (0x2000 ≤ n && n ≤ 0x206F) ||   -- 一般標點（含各種空白、引號、破折號）
  (0x3000 ≤ n && n ≤ 0x303F) ||   -- CJK 符號與標點
  (0xFF00 ≤ n && n ≤ 0xFF0F) || (0xFF1A ≤ n && n ≤ 0xFF20) ||
  (0xFF3B ≤ n && n ≤ 0xFF40) || (0xFF5B ≤ n && n ≤ 0xFF65) ||
  n == 0xFEFF

/-- 一般文字（非 CJK）的字元。 -/
def isWordChar (c : Char) : Bool :=
  if c.toNat < 0x80 then c.isAlphanum
  else !isCJK c && !isUnicodeSeparator c && !c.isWhitespace

/-- 全形英數字轉半形，ASCII 轉小寫。 -/
def normalizeChar (c : Char) : Char :=
  let n := c.toNat
  let c := if 0xFF10 ≤ n && n ≤ 0xFF5A then Char.ofNat (n - 0xFEE0) else c
  c.toLower

/-- 單一詞的長度上限（字元數），太長的詞（例如 base64）直接丟掉。 -/
def maxTokenLen : Nat := 64

private def flushWord (word : Array Char) (out : Array String) : Array String :=
  if word.isEmpty || word.size > maxTokenLen then out
  else out.push (String.ofList word.toList)

private def flushCJK (run : Array Char) (out : Array String) : Array String := Id.run do
  let mut out := out
  for c in run do
    out := out.push (String.singleton c)
  for i in [1:run.size] do
    out := out.push (String.ofList [run[i-1]!, run[i]!])
  return out

/-- 把文字切成詞。 -/
def tokenize (s : String) : Array String := Id.run do
  let mut out : Array String := #[]
  let mut word : Array Char := #[]
  let mut run : Array Char := #[]
  for c0 in s.toList do
    let c := normalizeChar c0
    if isCJK c then
      out := flushWord word out
      word := #[]
      run := run.push c
    else if isWordChar c then
      out := flushCJK run out
      run := #[]
      word := word.push c
    else
      out := flushWord word out
      word := #[]
      out := flushCJK run out
      run := #[]
  out := flushWord word out
  out := flushCJK run out
  return out

/-- 比對片語和詞距用的「字」序列：英數字詞（規則同 `tokenize`）和單一個 CJK 字，依原文順序。 -/
def wordUnits (s : String) (maxUnits : Nat := 1000000) : Array String := Id.run do
  let mut out : Array String := #[]
  let mut word := ""
  let mut wlen := 0
  let mut i : String.Pos.Raw := 0
  let stop := s.rawEndPos
  while i < stop && out.size < maxUnits do
    let c0 := i.get s
    i := i.next s
    let c := if c0.toNat < 0x80 then (if c0.isUpper then c0.toLower else c0) else normalizeChar c0
    if isWordChar c then
      word := word.push c
      wlen := wlen + 1
    else
      if wlen > 0 && wlen ≤ maxTokenLen then out := out.push word
      word := ""
      wlen := 0
      if c0.toNat ≥ 0x80 && isCJK c then out := out.push (String.singleton c)
  if wlen > 0 && wlen ≤ maxTokenLen then out := out.push word
  return out

/-- 分詞後去掉重複，保留第一次出現的順序。 -/
def uniqueTokens (s : String) : Array String := Id.run do
  let mut seen : Std.HashSet String := {}
  let mut out := #[]
  for t in tokenize s do
    unless seen.contains t do
      seen := seen.insert t
      out := out.push t
  return out

end LeanSearch
