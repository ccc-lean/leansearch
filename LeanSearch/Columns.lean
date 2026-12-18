import Lean.Data.Json
import LeanSearch.Binary
import LeanSearch.Doc

/-!
# meta 欄位檔

只有條件、沒有詞的查詢（例如 `lean:4 stars:>=100`）要看每一份文件的 `meta`。
以前要讀出每份文件、解析 JSON；現在建索引時另外把每個 `meta` 鍵存成一個欄位檔，
查詢只讀用到的鍵。

```
cols/keys.txt     每行一個鍵（JSON 字串），第 i 行的欄位在 cols/i.bin
cols/i.bin        "COL1"、文件數，再來是有這個鍵的文件：與上一筆的編號差、值
cols/url.bin      文件的 url（格式同上）
```

值只存短的純量：字串（64 位元組以內）、數字、布林，和這些組成的小陣列。
其他的（長字串、物件、大陣列）記成「看文件」，查詢時那幾份照舊讀文件判斷，
所以結果和不用欄位檔完全一樣。值是 `null` 時當成沒有這個鍵（同 `metaValue?`）。
沒有 `cols/` 的舊索引照舊讀文件。
-/

namespace LeanSearch
open Lean System

/-- 欄位檔裡一份文件的值。 -/
inductive MetaCell where
  /-- 沒有這個鍵（或值是 null）。 -/
  | missing
  | val (j : Json)
  /-- 值太長或太複雜，沒有存，要讀文件。 -/
  | unknown
  deriving Inhabited

/-- 欄位檔裡字串的長度上限（位元組）。 -/
def colMaxStr : Nat := 64

private def zigzag (i : Int) : Nat :=
  if i ≥ 0 then i.toNat * 2 else (-i).toNat * 2 - 1

private def unzigzag (n : Nat) : Int :=
  if n % 2 == 0 then Int.ofNat (n / 2) else -Int.ofNat ((n + 1) / 2)

private def pushScalar? (b : ByteArray) (j : Json) (limit : Nat) : Option ByteArray :=
  match j with
  | .str s => if s.utf8ByteSize ≤ limit then some ((b.pushVarint 1).pushStr s) else none
  | .num n => some (((b.pushVarint 2).pushVarint (zigzag n.mantissa)).pushVarint n.exponent)
  | .bool true => some (b.pushVarint 3)
  | .bool false => some (b.pushVarint 4)
  | _ => none

/-- 一個值編成位元組；存不下的編成「看文件」。 -/
def encodeCell (j : Json) (limit : Nat := colMaxStr) : ByteArray :=
  let unknown := ByteArray.empty.pushVarint 6
  match j with
  | .arr xs =>
    if xs.size > 32 then unknown
    else
      let start := (ByteArray.empty.pushVarint 5).pushVarint xs.size
      match xs.foldlM (fun b x => pushScalar? b x limit) start with
      | some b => if b.size > 512 then unknown else b
      | none => unknown
  | j => (pushScalar? .empty j limit).getD unknown

private def readScalar (tag : Nat) (r : Reader) : Option (Json × Reader) :=
  match tag with
  | 1 => do let (s, r) ← r.str; return (.str s, r)
  | 2 => do
    let (m, r) ← r.varint
    let (e, r) ← r.varint
    return (.num ⟨unzigzag m, e⟩, r)
  | 3 => some (.bool true, r)
  | 4 => some (.bool false, r)
  | _ => none

def decodeCell (r : Reader) : Option (MetaCell × Reader) := do
  let (tag, r) ← r.varint
  match tag with
  | 5 =>
    let (n, r) ← r.varint
    let mut r := r
    let mut xs := Array.mkEmpty n
    for _ in [0:n] do
      let (t, r1) ← r.varint
      let (x, r2) ← readScalar t r1
      xs := xs.push x
      r := r2
    return (.val (.arr xs), r)
  | 6 => return (.unknown, r)
  | t =>
    let (x, r) ← readScalar t r
    return (.val x, r)

/-- 一份文件要存的欄位值：`none` 是 url，`some k` 是 `meta` 的鍵 `k`。 -/
def docCells (d : Doc) : Array (Option String × ByteArray) := Id.run do
  let mut out := #[]
  unless d.url.isEmpty do
    out := out.push (none, encodeCell (.str d.url) d.url.utf8ByteSize)
  if let .obj kvs := d.extra then
    for (k, v) in kvs do
      unless v matches .null do out := out.push (some k, encodeCell v)
  return out

/-- 一個欄位：有值的文件依序接起來。 -/
structure ColBuf where
  bytes : ByteArray := .empty
  /-- 下一筆的編號從這裡算差值。 -/
  next : Nat := 0
  deriving Inhabited

/-- 建索引時收集各欄位。文件要依編號順序加。 -/
structure ColWriter where
  n : Nat := 0
  cols : Std.HashMap (Option String) ColBuf := {}
  deriving Inhabited

def ColWriter.add (w : ColWriter) (cells : Array (Option String × ByteArray)) : ColWriter := Id.run do
  let ⟨n, cols⟩ := w
  let mut cols := cols
  for (k, v) in cells do
    cols := cols.alter k fun
      | some ⟨bytes, next⟩ => some ⟨(bytes.pushVarint (n - next)) ++ v, n + 1⟩
      | none => some ⟨(ByteArray.empty.pushVarint n) ++ v, n + 1⟩
  return ⟨n + 1, cols⟩

private def colFile (numDocs : Nat) (b : ColBuf) : ByteArray :=
  ((ByteArray.empty.pushMagic "COL1").pushVarint numDocs) ++ b.bytes

/-- 寫出 `dir/cols/`。 -/
def ColWriter.finish (w : ColWriter) (dir : FilePath) : IO Unit := do
  let cdir := dir / "cols"
  if ← cdir.pathExists then IO.FS.removeDirAll cdir
  IO.FS.createDirAll cdir
  let keys := (w.cols.toArray.filterMap fun (k, _) => k).qsort (· < ·)
  let mut lines := ""
  for k in keys, i in [0:keys.size] do
    lines := lines ++ (Json.str k).compress ++ "\n"
    IO.FS.writeBinFile (cdir / s!"{i}.bin") (colFile w.n (w.cols.getD (some k) {}))
  if let some b := w.cols[(none : Option String)]? then
    IO.FS.writeBinFile (cdir / "url.bin") (colFile w.n b)
  IO.FS.writeFile (cdir / "keys.txt") lines

/-- 解開一個欄位檔，得到每份文件的值。 -/
def decodeColumn (data : ByteArray) (numDocs : Nat) : Except String (Array MetaCell) := do
  let some r := (Reader.magic { data } "COL1") | throw "欄位檔格式錯誤"
  let some (n, r) := r.varint | throw "欄位檔格式錯誤"
  if n != numDocs then throw "欄位檔的文件數不一致"
  let mut out : Array MetaCell := Array.replicate n .missing
  let mut r := r
  let mut next := 0
  while !r.atEnd do
    let some (gap, r1) := r.varint | throw "欄位檔格式錯誤"
    let some (c, r2) := decodeCell r1 | throw "欄位檔格式錯誤"
    let i := next + gap
    if i ≥ n then throw "欄位檔格式錯誤"
    out := out.set! i c
    next := i + 1
    r := r2
  return out

/-- 讀分段 `dir` 裡鍵 `key`（`none` 是 url）的欄位。沒有欄位檔（舊索引）時是 `none`；
沒有任何文件有這個鍵時，每份都是 `missing`。 -/
def readColumn (dir : FilePath) (numDocs : Nat) (key : Option String) :
    IO (Option (Array MetaCell)) := do
  let cdir := dir / "cols"
  let keysPath := cdir / "keys.txt"
  unless ← keysPath.pathExists do return none
  let path? ← match key with
    | none => pure (some (cdir / "url.bin"))
    | some k => do
      let lines := (← IO.FS.readFile keysPath).splitOn "\n"
      let want := (Json.str k).compress
      pure <| (lines.findIdx? (· == want)).map fun i => cdir / s!"{i}.bin"
  match path? with
  | some p =>
    if ← p.pathExists then
      return some (← IO.ofExcept (decodeColumn (← IO.FS.readBinFile p) numDocs))
    else return some (Array.replicate numDocs .missing)
  | none => return some (Array.replicate numDocs .missing)

end LeanSearch
