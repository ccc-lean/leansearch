/-!
# 二進位編碼

- 無號整數用 varint（LEB128）：每個位元組放 7 位元，最高位元表示後面還有。
- 字串：varint 長度加 UTF-8 位元組。
- 讀取用 `Reader`，從 `ByteArray` 依序讀出；格式錯誤時回傳 `none`。
-/

namespace LeanSearch

def _root_.ByteArray.pushVarint (b : ByteArray) (n : Nat) : ByteArray := Id.run do
  let mut b := b
  let mut n := n
  while n ≥ 0x80 do
    b := b.push ((n % 0x80 + 0x80).toUInt8)
    n := n / 0x80
  return b.push n.toUInt8

def _root_.ByteArray.pushStr (b : ByteArray) (s : String) : ByteArray :=
  let u := s.toUTF8
  (b.pushVarint u.size) ++ u

def _root_.ByteArray.pushMagic (b : ByteArray) (m : String) : ByteArray := b ++ m.toUTF8

structure Reader where
  data : ByteArray
  pos : Nat := 0

namespace Reader

def atEnd (r : Reader) : Bool := r.pos ≥ r.data.size

def varint (r : Reader) : Option (Nat × Reader) := Id.run do
  let mut pos := r.pos
  let mut n := 0
  let mut shift := 1
  for _ in [0:10] do
    if pos ≥ r.data.size then return none
    let byte := r.data[pos]!.toNat
    pos := pos + 1
    n := n + (byte % 0x80) * shift
    if byte < 0x80 then return some (n, { r with pos })
    shift := shift * 0x80
  return none

def bytes (r : Reader) (len : Nat) : Option (ByteArray × Reader) :=
  if r.pos + len ≤ r.data.size then
    some (r.data.extract r.pos (r.pos + len), { r with pos := r.pos + len })
  else none

def str (r : Reader) : Option (String × Reader) := do
  let (len, r) ← r.varint
  let (bs, r) ← r.bytes len
  let s ← String.fromUTF8? bs
  return (s, r)

def skip (r : Reader) (len : Nat) : Option Reader :=
  if r.pos + len ≤ r.data.size then some { r with pos := r.pos + len } else none

def magic (r : Reader) (m : String) : Option Reader := do
  let (bs, r) ← r.bytes m.utf8ByteSize
  if bs == m.toUTF8 then some r else none

end Reader

/-- FNV-1a 32 位元雜湊，用來把詞分到分片。 -/
def fnv1a (s : String) : UInt32 := Id.run do
  let mut h : UInt32 := 2166136261
  for b in s.toUTF8 do
    h := (h ^^^ b.toUInt32) * 16777619
  return h

end LeanSearch
