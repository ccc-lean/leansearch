import Lean.Data.Json

/-!
# 快速 JSON 解析與輸出

直接掃 UTF-8 位元組的 JSON 解析器，給文件塊、內文塊和 JSONL 輸入用。

它只處理常見的情況，結果和 `Lean.Json.parse` 完全一樣；
遇到不常見的寫法（指數、代理對 `\uD8xx`、重複的鍵、很深的巢狀、任何錯誤）
就交回 `Lean.Json.parse`，所以接受與拒絕的輸入、錯誤訊息都和原本相同。
-/

namespace LeanSearch.FastJson
open Lean

/-- 解析時的狀態：位元組、結尾位置。回傳 `none` 表示交回慢速解析器。 -/
structure Src where
  b : ByteArray
  stop : Nat

@[inline] def Src.at (s : Src) (i : Nat) : UInt8 :=
  if i < s.stop then s.b.get! i else 0

@[inline] def isWs (c : UInt8) : Bool := c == 32 || c == 10 || c == 13 || c == 9

@[inline] partial def skipWs (s : Src) (i : Nat) : Nat :=
  if i < s.stop && isWs (s.b.get! i) then skipWs s (i + 1) else i

theorem bound_le (b : ByteArray) (stop : Nat) : (min stop b.size).toUSize.toNat ≤ b.size := by
  simp only [Nat.toUSize]
  exact Nat.le_trans (Nat.mod_le _ _) (Nat.min_le_right _ _)

theorem idx_lt {i n : USize} {s : Nat} (h : i < n) (hn : n.toNat ≤ s) : i.toNat < s :=
  Nat.lt_of_lt_of_le (USize.lt_iff_toNat_lt.mp h) hn

/-- 從 `i` 起第一個是引號、反斜線或控制字元的位置（沒有就是 `n`）。
用 `USize` 迴圈，每個位元組只比較，不做 `Nat` 運算。 -/
partial def specialEndU (b : ByteArray) (n : USize) (hn : n.toNat ≤ b.size) (i : USize) : USize :=
  if h : i < n then
    let c := b.uget i (idx_lt h hn)
    if c == 34 || c == 92 || c < 32 then i else specialEndU b n hn (i + 1)
  else n

partial def findByteU (b : ByteArray) (n : USize) (hn : n.toNat ≤ b.size) (i : USize) (c : UInt8) : USize :=
  if h : i < n then
    if b.uget i (idx_lt h hn) == c then i else findByteU b n hn (i + 1) c
  else n

/-- `b[i:stop]` 裡第一個引號、反斜線或控制字元的位置（沒有就是 `min stop b.size`）。 -/
@[inline] def specialEnd (b : ByteArray) (stop i : Nat) : Nat :=
  (specialEndU b (min stop b.size).toUSize (bound_le b stop) i.toUSize).toNat

/-- `b[i:stop]` 裡第一個 `c` 的位置（沒有就是 `min stop b.size`）。 -/
@[inline] def findByte (b : ByteArray) (stop i : Nat) (c : UInt8) : Nat :=
  (findByteU b (min stop b.size).toUSize (bound_le b stop) i.toUSize c).toNat

/-- 找字串結尾，看有沒有跳脫字元；遇到控制字元回傳 none。 -/
partial def scanStr (s : Src) (i : Nat) (esc : Bool) : Option (Nat × Bool) :=
  let j := specialEnd s.b s.stop i
  if j < s.stop then
    let c := s.b.get! j
    if c == 34 then some (j, esc)
    else if c == 92 then scanStr s (j + 2) true
    else none
  else none

@[inline] def hexVal (c : UInt8) : Option UInt32 :=
  if 48 ≤ c && c ≤ 57 then some (c - 48).toUInt32
  else if 97 ≤ c && c ≤ 102 then some (c - 87).toUInt32
  else if 65 ≤ c && c ≤ 70 then some (c - 55).toUInt32
  else none

/-- 把一個字元的 UTF-8 加到位元組陣列。 -/
def pushUtf8 (out : ByteArray) (n : UInt32) : ByteArray :=
  let u (x : UInt32) : UInt8 := x.toUInt8
  let cont (x : UInt32) : UInt8 := u ((0x80 : UInt32) ||| (x &&& 0x3F))
  if n < 0x80 then out.push (u n)
  else if n < 0x800 then
    (out.push (u ((0xC0 : UInt32) ||| (n >>> 6)))).push (cont n)
  else if n < 0x10000 then
    ((out.push (u ((0xE0 : UInt32) ||| (n >>> 12)))).push (cont (n >>> 6))).push (cont n)
  else
    (((out.push (u ((0xF0 : UInt32) ||| (n >>> 18)))).push (cont (n >>> 12))).push (cont (n >>> 6))).push (cont n)

/-- 下一個反斜線的位置（沒有就是 `e`）。 -/
@[inline] def nextEsc (s : Src) (i e : Nat) : Nat :=
  findByte s.b e i 92

/-- 解開跳脫字元（`i` 到 `e` 是引號裡面）。代理對交回慢速解析器。 -/
partial def unescape (s : Src) (i e : Nat) (out : ByteArray) : Option ByteArray :=
  if i ≥ e then some out
  else
    let j := nextEsc s i e
    let out := if j > i then s.b.copySlice i out out.size (j - i) else out
    if j ≥ e then some out
    else
      let i := j
      let d := s.at (i + 1)
      match d with
      | 34 => unescape s (i + 2) e (out.push 34)
      | 92 => unescape s (i + 2) e (out.push 92)
      | 47 => unescape s (i + 2) e (out.push 47)
      | 98 => unescape s (i + 2) e (out.push 8)
      | 102 => unescape s (i + 2) e (out.push 12)
      | 110 => unescape s (i + 2) e (out.push 10)
      | 114 => unescape s (i + 2) e (out.push 13)
      | 116 => unescape s (i + 2) e (out.push 9)
      | 117 =>
        if i + 6 > e then none else do
        let h1 ← hexVal (s.at (i + 2)); let h2 ← hexVal (s.at (i + 3))
        let h3 ← hexVal (s.at (i + 4)); let h4 ← hexVal (s.at (i + 5))
        let v := (h1 <<< 12) ||| (h2 <<< 8) ||| (h3 <<< 4) ||| h4
        if 0xD800 ≤ v && v < 0xE000 then none
        else unescape s (i + 6) e (pushUtf8 out v)
      | _ => none

/-- 讀一個字串，`i` 指在開頭的引號之後。回傳字串和結尾引號之後的位置。 -/
@[inline] def readStr (s : Src) (i : Nat) : Option (String × Nat) := do
  let (e, esc) ← scanStr s i false
  let bytes ← if esc then unescape s i e (ByteArray.emptyWithCapacity (e - i)) else some (s.b.extract i e)
  let str ← String.fromUTF8? bytes
  some (str, e + 1)

/-- 讀一串數字，回傳值和位數。 -/
partial def digits (s : Src) (i : Nat) (acc n : Nat) : Nat × Nat × Nat :=
  let c := s.at i
  if 48 ≤ c && c ≤ 57 then digits s (i + 1) (acc * 10 + (c - 48).toNat) (n + 1) else (acc, n, i)

/-- 數字：整數和小數，有指數時交回慢速解析器。 -/
def readNum (s : Src) (i : Nat) : Option (JsonNumber × Nat) := do
  let neg := s.at i == 45
  let i := if neg then i + 1 else i
  let c := s.at i
  let (whole, i) ←
    if c == 48 then some (0, i + 1)
    else if 49 ≤ c && c ≤ 57 then let (v, _, j) := digits s i 0 0; some (v, j)
    else none
  let sign : Int := if neg then -1 else 1
  let c := s.at i
  if c == 101 || c == 69 then none
  else if c == 46 then
    let (n, d, j) := digits s (i + 1) 0 0
    if d == 0 then none
    let c := s.at j
    if c == 101 || c == 69 then none
    some (⟨sign * (whole * 10 ^ d + n), d⟩, j)
  else some (JsonNumber.fromInt (sign * whole), i)

@[inline] def matchLit (s : Src) (i : Nat) (lit : List UInt8) : Option Nat :=
  let rec go (i : Nat) : List UInt8 → Option Nat
    | [] => some i
    | c :: cs => if s.at i == c then go (i + 1) cs else none
  go i lit

mutual
  /-- 一個值，`i` 指在值的第一個字元。回傳值和值之後（略過空白）的位置。 -/
  partial def value (s : Src) (depth : Nat) (i : Nat) : Option (Json × Nat) :=
    let c := s.at i
    if c == 34 then do
      let (str, j) ← readStr s (i + 1)
      some (.str str, skipWs s j)
    else if c == 123 then
      if depth == 0 then none else
      let j := skipWs s (i + 1)
      if s.at j == 125 then some (.obj ∅, skipWs s (j + 1))
      else obj s (depth - 1) j ∅
    else if c == 91 then
      if depth == 0 then none else
      let j := skipWs s (i + 1)
      if s.at j == 93 then some (.arr #[], skipWs s (j + 1))
      else arr s (depth - 1) j (Array.mkEmpty 4)
    else if c == 116 then do let j ← matchLit s i [116, 114, 117, 101]; some (.bool true, skipWs s j)
    else if c == 102 then do let j ← matchLit s i [102, 97, 108, 115, 101]; some (.bool false, skipWs s j)
    else if c == 110 then do let j ← matchLit s i [110, 117, 108, 108]; some (.null, skipWs s j)
    else if c == 45 || (48 ≤ c && c ≤ 57) then do
      let (n, j) ← readNum s i
      some (.num n, skipWs s j)
    else none

  partial def obj (s : Src) (depth : Nat) (i : Nat) (kvs : Std.TreeMap.Raw String Json) :
      Option (Json × Nat) := do
    if s.at i != 34 then none
    let (k, j) ← readStr s (i + 1)
    let j := skipWs s j
    if s.at j != 58 then none
    let (v, j) ← value s depth (skipWs s (j + 1))
    let (dup, kvs) := kvs.containsThenInsert k v
    if dup then none
    let c := s.at j
    if c == 125 then some (.obj kvs, skipWs s (j + 1))
    else if c == 44 then obj s depth (skipWs s (j + 1)) kvs
    else none

  partial def arr (s : Src) (depth : Nat) (i : Nat) (acc : Array Json) : Option (Json × Nat) := do
    let (v, j) ← value s depth i
    let acc := acc.push v
    let c := s.at j
    if c == 93 then some (.arr acc, skipWs s (j + 1))
    else if c == 44 then arr s depth (skipWs s (j + 1)) acc
    else none
end

/-- 快速解析 `b[start:stop]`；不確定時回傳 `none`。 -/
def parseFast? (b : ByteArray) (start stop : Nat) : Option Json := do
  let s : Src := ⟨b, min stop b.size⟩
  let (v, j) ← value s 512 (skipWs s start)
  if j == s.stop then some v else none

/-- 解析 `b[start:stop]`，結果和 `Json.parse` 相同。 -/
def parseBytes (b : ByteArray) (start stop : Nat) : Except String Json :=
  match parseFast? b start stop with
  | some v => .ok v
  | none =>
    match String.fromUTF8? (b.extract start stop) with
    | some str => Json.parse str
    | none => .error "不是合法的 UTF-8"

/-- 解析字串，結果和 `Json.parse` 相同。 -/
def parse (str : String) : Except String Json :=
  let b := str.toUTF8
  match parseFast? b 0 b.size with
  | some v => .ok v
  | none => Json.parse str

/-- 只讀一個 JSON 字串值（內文塊、`ids.txt` 用）。 -/
def parseStrBytes (b : ByteArray) (start stop : Nat) : Except String String :=
  let s : Src := ⟨b, min stop b.size⟩
  let i := skipWs s start
  let fast : Option String := do
    if s.at i != 34 then none
    let (str, j) ← readStr s (i + 1)
    if skipWs s j == s.stop then some str else none
  match fast with
  | some str => .ok str
  | none => parseBytes b start stop >>= fromJson?

/-! ## 輸出 -/

/-- 加上 JSON 字串（含引號），和 `Json.compress` 的寫法相同。 -/
def pushStr (out : ByteArray) (str : String) : ByteArray := Id.run do
  let b := str.toUTF8
  let mut out := out.push 34
  let mut i : Nat := 0
  while i < b.size do
    let j := specialEnd b b.size i
    if j > i then out := b.copySlice i out out.size (j - i)
    if j ≥ b.size then break
    let c := b[j]!
    let hex (n : UInt8) : UInt8 := if n < 10 then 48 + n else 87 + n
    out := match c with
      | 34 => (out.push 92).push 34
      | 92 => (out.push 92).push 92
      | 10 => (out.push 92).push 110
      | 13 => (out.push 92).push 114
      | _ => ((((out.push 92).push 117).push 48).push 48 |>.push (hex (c >>> 4))).push (hex (c &&& 15))
    i := j + 1
  return out.push 34

end LeanSearch.FastJson
