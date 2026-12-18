import Std.Data.HashSet
import Std.Data.HashMap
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

/-! ## 掃描

分詞和片語比對都用同一個掃描器：直接讀 UTF-8 位元組，ASCII 走快速路徑，
只有非 ASCII 字元才解碼。掃到一個詞（一般文字）或一個 CJK 字時呼叫對應的函式。 -/

/-- 解一個 UTF-8 字元（輸入來自 String，一定合法）：碼點和位元組數。 -/
@[inline] def decodeUtf8At (b : ByteArray) (i : Nat) : UInt32 × Nat :=
  let c0 := b[i]!
  if c0 < 0x80 then (c0.toUInt32, 1)
  else if c0 < 0xE0 then
    (((c0 &&& 0x1F).toUInt32 <<< 6) ||| (b[i+1]! &&& 0x3F).toUInt32, 2)
  else if c0 < 0xF0 then
    (((c0 &&& 0x0F).toUInt32 <<< 12) ||| ((b[i+1]! &&& 0x3F).toUInt32 <<< 6) |||
      (b[i+2]! &&& 0x3F).toUInt32, 3)
  else
    (((c0 &&& 0x07).toUInt32 <<< 18) ||| ((b[i+1]! &&& 0x3F).toUInt32 <<< 12) |||
      ((b[i+2]! &&& 0x3F).toUInt32 <<< 6) ||| (b[i+3]! &&& 0x3F).toUInt32, 4)

@[inline] def isAsciiAlnum (x : UInt8) : Bool :=
  (x ≥ 48 && x ≤ 57) || (x ≥ 65 && x ≤ 90) || (x ≥ 97 && x ≤ 122)

/-- 從 `i` 起連續的 ASCII 英數字到哪裡為止；`up` 記錄有沒有大寫字母。 -/
partial def asciiWordEnd (b : ByteArray) (i : USize) (up : Bool) : USize × Bool :=
  if h : i.toNat < b.size then
    let x := b.uget i h
    if x ≥ 97 && x ≤ 122 then asciiWordEnd b (i + 1) up
    else if (x ≥ 48 && x ≤ 57) then asciiWordEnd b (i + 1) up
    else if (x ≥ 65 && x ≤ 90) then asciiWordEnd b (i + 1) true
    else (i, up)
  else (i, up)

/-- 從 `i` 起連續的 ASCII 分隔字元（非英數字）到哪裡為止。 -/
partial def asciiSepEnd (b : ByteArray) (i : USize) : USize :=
  if h : i.toNat < b.size then
    let x := b.uget i h
    if x < 0x80 && !isAsciiAlnum x then asciiSepEnd b (i + 1) else i
  else i

/-- 非 ASCII 字元的分類：0 分隔、1 一般文字、2 CJK、3 全形英數字（正規化後是一般文字）。 -/
@[inline] private def classifyWide (n : UInt32) : UInt8 :=
  if 0xFF10 ≤ n && n ≤ 0xFF5A then
    if (Char.ofNat (n - 0xFEE0).toNat).isAlphanum then 3 else 0
  else
    let c := Char.ofNat n.toNat
    if isCJK c then 2 else if isUnicodeSeparator c then 0 else 1

/-- 掃描器本體；見 `foldUnits`。`n` 是位元組數，「無詞」用 `ws = n + 1` 表示。 -/
@[specialize] partial def foldUnitsGo {α : Type}
    (word : α → Nat → Nat → Nat → Bool → Bool → α)
    (cjk : α → Nat → Nat → Nat → UInt32 → Bool → α)
    (b : ByteArray) (limit n : Nat)
    (acc : α) (i k ws wc : Nat) (up fw prev : Bool) : α × Nat :=
  if k ≥ limit then (acc, k)
  else if h : i < b.size then
    let x := b[i]'h
    if x < 0x80 then
      if isAsciiAlnum x then
        let (e, up') := asciiWordEnd b (USize.ofNat i) false
        let e := e.toNat
        if ws ≤ n then foldUnitsGo word cjk b limit n acc e k ws (wc + (e - i)) (up || up') fw false
        else foldUnitsGo word cjk b limit n acc e k i (e - i) up' false false
      else
        let e := (asciiSepEnd b (USize.ofNat i)).toNat
        if ws ≤ n && wc > 0 && wc ≤ maxTokenLen then
          foldUnitsGo word cjk b limit n (word acc k ws i up fw) e (k + 1) (n + 1) 0 false false false
        else foldUnitsGo word cjk b limit n acc e k (n + 1) 0 false false false
    else
      let (cp, len) := decodeUtf8At b i
      let cls := classifyWide cp
      if cls == 1 || cls == 3 then
        if ws ≤ n then foldUnitsGo word cjk b limit n acc (i + len) k ws (wc + 1) up (fw || cls == 3) false
        else foldUnitsGo word cjk b limit n acc (i + len) k i 1 false (cls == 3) false
      else
        let (acc, k) :=
          if ws ≤ n && wc > 0 && wc ≤ maxTokenLen then (word acc k ws i up fw, k + 1) else (acc, k)
        if cls == 2 then
          if k ≥ limit then (acc, k)
          else foldUnitsGo word cjk b limit n (cjk acc k i (i + len) cp prev) (i + len) (k + 1) (n + 1) 0 false false true
        else foldUnitsGo word cjk b limit n acc (i + len) k (n + 1) 0 false false false
  else if ws ≤ n && wc > 0 && wc ≤ maxTokenLen then (word acc k ws i up fw, k + 1) else (acc, k)

/-- 掃描文字的位元組。`word acc 位置 起 訖 有大寫 有全形`：位元組範圍 `[起, 訖)` 是一個詞（尚未正規化）。
`cjk acc 位置 起 訖 碼點 接續`：一個 CJK 字，`接續` 表示緊接在前一個 CJK 字後面。
最多產生 `limit` 個字；回傳結果和字數。 -/
@[inline] def foldUnits {α : Type} (b : ByteArray) (limit : Nat) (init : α)
    (word : α → Nat → Nat → Nat → Bool → Bool → α)
    (cjk : α → Nat → Nat → Nat → UInt32 → Bool → α) : α × Nat :=
  foldUnitsGo word cjk b limit b.size init 0 0 (b.size + 1) 0 false false false

/-- 正規化後的詞：ASCII 轉小寫、全形英數字轉半形。 -/
def wordString (b : ByteArray) (a e : Nat) (up fw : Bool) : String :=
  if fw then Id.run do
    let raw := String.fromUTF8! (b.extract a e)
    let mut out := ""
    for c in raw.toList do out := out.push (normalizeChar c)
    return out
  else if up then Id.run do
    let mut bs := b.extract a e
    for j in [0:bs.size] do
      let x := bs[j]!
      if x ≥ 65 && x ≤ 90 then bs := bs.set! j (x + 32)
    return String.fromUTF8! bs
  else String.fromUTF8! (b.extract a e)

/-- FNV-1a（64 位元）雜湊。 -/
@[inline] def fnvStep (h : UInt64) (x : UInt8) : UInt64 := (h ^^^ x.toUInt64) * 1099511628211
def fnvInit : UInt64 := 14695981039346656037

def fnvString (s : String) : UInt64 := s.toUTF8.foldl fnvStep fnvInit

/-- 正規化後的詞的雜湊，不建字串（有全形字時才建）。 -/
def wordHash (b : ByteArray) (a e : Nat) (fw : Bool) : UInt64 := Id.run do
  if fw then return fnvString (wordString b a e false true)
  let mut h := fnvInit
  for j in [a:e] do
    let x := b[j]!
    h := fnvStep h (if x ≥ 65 && x ≤ 90 then x + 32 else x)
  return h

private def cjkString (cp : UInt32) : String := String.singleton (Char.ofNat cp.toNat)

private def flushRun (run : Array UInt32) (out : Array String) : Array String := Id.run do
  let mut out := out
  for c in run do
    out := out.push (cjkString c)
  for i in [1:run.size] do
    out := out.push (String.ofList [Char.ofNat run[i-1]!.toNat, Char.ofNat run[i]!.toNat])
  return out

/-- 把文字切成詞。 -/
def tokenize (s : String) : Array String :=
  let b := s.toUTF8
  let ((out, run), _) := foldUnits b (b.size + 1) ((#[] : Array String), (#[] : Array UInt32))
    (fun (out, run) _ a e up fw => ((flushRun run out).push (wordString b a e up fw), #[]))
    (fun (out, run) _ _ _ cp cont =>
      if cont then (out, run.push cp) else (flushRun run out, #[cp]))
  flushRun run out

/-- 比對片語和詞距用的「字」序列：英數字詞（規則同 `tokenize`）和單一個 CJK 字，依原文順序。 -/
def wordUnits (s : String) (maxUnits : Nat := 1000000) : Array String :=
  let b := s.toUTF8
  (foldUnits b maxUnits (#[] : Array String)
    (fun out _ a e up fw => out.push (wordString b a e up fw))
    (fun out _ _ _ cp _ => out.push (cjkString cp))).1

/-- 要找的字（`wordUnits` 的單位），依雜湊分組。 -/
structure UnitTable where
  targets : Array String
  table : Std.HashMap UInt64 (Array (String × Nat))

def UnitTable.ofArray (targets : Array String) : UnitTable := Id.run do
  let mut table : Std.HashMap UInt64 (Array (String × Nat)) := {}
  for t in targets, j in [0:targets.size] do
    table := table.alter (fnvString t) fun old => some ((old.getD #[]).push (t, j))
  return { targets, table }

@[inline] private def lookHit (t : UnitTable) (hits : Array (Nat × Nat)) (k : Nat) (h : UInt64)
    (mk : Unit → String) : Array (Nat × Nat) :=
  match t.table[h]? with
  | none => hits
  | some cands =>
    let w := mk ()
    cands.foldl (fun hs (s, j) => if s == w then hs.push (k, j) else hs) hits

/-- 只找表裡的字出現的位置（不建其他字的字串）。回傳 (位置, 字的編號) 依位置排列，
以及看過的字數（到 `maxUnits` 為止）。 -/
def UnitTable.scan (t : UnitTable) (s : String) (maxUnits : Nat := 1000000) :
    Array (Nat × Nat) × Nat :=
  let b := s.toUTF8
  foldUnits b maxUnits (#[] : Array (Nat × Nat))
    (fun hits k a e up fw => lookHit t hits k (wordHash b a e fw) fun _ => wordString b a e up fw)
    (fun hits k a e cp _ =>
      let h := Id.run do
        let mut h := fnvInit
        for j in [a:e] do h := fnvStep h b[j]!
        return h
      lookHit t hits k h fun _ => cjkString cp)

/-- 同 `UnitTable.scan`，表只用一次時方便。 -/
def scanUnits (s : String) (targets : Array String) (maxUnits : Nat := 1000000) :
    Array (Nat × Nat) × Nat :=
  (UnitTable.ofArray targets).scan s maxUnits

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
