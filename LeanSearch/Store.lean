import Lean.Data.Json
import LeanSearch.Index
import LeanSearch.Binary
import LeanSearch.Par
import LeanSearch.Columns
import LeanSearch.ReadAt

/-!
# 磁碟索引

一個分段（見 `Segments.lean`）目錄的內容：

```
meta.json            格式版本、文件數、分片數、每塊文件數、欄位總長度
docs.bin             每份文件的欄位長度（varint），排名時要用
ids.txt              每份文件的 id（每行一個 JSON 字串），增量更新時判斷哪些文件被蓋掉
terms/NNNN.bin       詞典與 postings，依詞的 FNV-1a 雜湊分片
docs/NNNNN.jsonl     文件（不含內文），每塊 `chunk` 份，一行一份
docs.off             每份文件在所屬文件塊裡的起始位元組（"LSO1" 加 UInt32 LE）
body/NNNNN.jsonl     內文，一行一個 JSON 字串，和文件塊一一對應（`body` 為 `none` 時沒有）
body.off             每份內文在所屬內文塊裡的起始位元組
```

完整格式說明見 `doc/format.md`。格式 1（v0.9 以前）沒有位置檔和 `body/`，內文在文件塊裡，照樣讀得懂。

`meta.json` 的 `body` 記錄內文存了多少：`full` 全文、`summary` 只留開頭一段、`none` 不留內文。
不論哪一種，倒排索引都是用全文建的，所以搜尋結果一樣，差別只在摘要。

`terms/NNNN.bin` 格式：
`"LST1"`、詞數，接著每個詞：字串、df、postings 位元組數、postings。
postings 每筆是：`文件編號差值 × 2 + 旗標`、內文次數，旗標為 1 時再接標題次數、標籤次數（全部 varint）。
大部分 posting 只出現在內文，這樣每筆通常只要 2 個位元組。
詞在分片內依字典順序排列。

搜尋時只讀 `meta.json`、`docs.bin`、位置檔，加上查詢詞所在的分片和結果所在的文件塊，
所以不必把整個索引讀進記憶體。條件過濾只讀文件塊；需要片語或詞距時才讀內文。
-/

namespace LeanSearch
open Lean System

/-- 寫出的格式版本。1：v0.5–v0.9（內文在文件塊裡，沒有位置檔）；2：v1.0 起（`docs.off`，內文另存 `body/`）。 -/
def storeFormat : Nat := 2

/-- 讀得懂的格式版本。 -/
def readableFormats : List Nat := [1, 2]

/-- 文件原文要存多少。 -/
inductive BodyMode where
  /-- 保留全文，摘要可以標出命中的地方。 -/
  | full
  /-- 只留內文開頭一段（`summaryChars` 字），當作摘要。 -/
  | summary
  /-- 不留內文，只建索引；結果只有標題、網址、標籤和 meta。 -/
  | none
  deriving Inhabited, BEq, Repr

/-- 留得越少越小：none < summary < full。 -/
def BodyMode.level : BodyMode → Nat
  | .none => 0 | .summary => 1 | .full => 2

def BodyMode.toString : BodyMode → String
  | .full => "full" | .summary => "summary" | .none => "none"

def BodyMode.parse? : String → Option BodyMode
  | "full" => some .full | "summary" => some .summary | "none" => some .none | _ => Option.none

def summaryChars : Nat := 300

/-- 依存放模式處理文件內文。 -/
def BodyMode.apply (m : BodyMode) (d : Doc) : Doc :=
  match m with
  | .full => d
  | .summary => Id.run do
    -- 只走前 summaryChars 個字，不把整篇內文轉成字元串列
    let s := d.body
    let mut p : String.Pos.Raw := 0
    for _ in [0:summaryChars] do
      if String.Pos.Raw.atEnd s p then return d
      p := String.Pos.Raw.next s p
    if String.Pos.Raw.atEnd s p then return d
    return { d with body := String.Pos.Raw.extract s 0 p ++ "…" }
  | .none => { d with body := "" }

structure StoreInfo where
  format : Nat := storeFormat
  numDocs : Nat := 0
  numTerms : Nat := 0
  shards : Nat := 1
  chunk : Nat := 256
  totalLen : FieldCounts := {}
  body : BodyMode := .full
  deriving Inhabited, Repr

def StoreInfo.toJson (s : StoreInfo) : Json :=
  Json.mkObj [("format", s.format), ("numDocs", s.numDocs), ("numTerms", s.numTerms),
    ("shards", s.shards), ("chunk", s.chunk), ("body", s.body.toString),
    ("totalLen", Json.mkObj [("title", s.totalLen.title), ("tags", s.totalLen.tags),
      ("body", s.totalLen.body)])]

def StoreInfo.fromJson? (j : Json) : Except String StoreInfo := do
  let tl ← j.getObjVal? "totalLen"
  return {
    format := ← j.getObjValAs? Nat "format"
    numDocs := ← j.getObjValAs? Nat "numDocs"
    numTerms := ← j.getObjValAs? Nat "numTerms"
    shards := ← j.getObjValAs? Nat "shards"
    chunk := ← j.getObjValAs? Nat "chunk"
    body := ((j.getObjValAs? String "body").toOption.bind BodyMode.parse?).getD .full
    totalLen := ⟨← tl.getObjValAs? Nat "title", ← tl.getObjValAs? Nat "tags", ← tl.getObjValAs? Nat "body"⟩ }

def StoreInfo.stats (s : StoreInfo) : CorpusStats := { numDocs := s.numDocs, totalLen := s.totalLen }

def pad (n width : Nat) : String :=
  let s := toString n
  "".pushn '0' (width - s.length) ++ s

def shardPath (dir : FilePath) (i : Nat) : FilePath := dir / "terms" / s!"{pad i 4}.bin"
def chunkPath (dir : FilePath) (i : Nat) : FilePath := dir / "docs" / s!"{pad i 5}.jsonl"
/-- v1.0 起內文分開存：`body/NNNNN.jsonl`，一行一個 JSON 字串，順序同文件塊。 -/
def bodyChunkPath (dir : FilePath) (i : Nat) : FilePath := dir / "body" / s!"{pad i 5}.jsonl"

def shardOf (term : String) (shards : Nat) : Nat := (fnv1a term).toNat % shards

/-- 預設分片數：每片大約 2000 個詞，查一個詞只要讀幾十 KB。 -/
def defaultShards (numTerms : Nat) : Nat := max 1 (min 4096 (numTerms / 2000))

/-- 預設每個文件塊幾份文件：留全文時塊小一點，讀一份文件不用讀太多。 -/
def BodyMode.defaultChunk : BodyMode → Nat
  | .full => 32
  | .summary => 128
  | .none => 256

/-- `docs.off`：每份文件在自己文件塊裡的開始位置（4 位元組，小端序）。 -/
def encodeOffsets (offs : Array Nat) : ByteArray := Id.run do
  let mut b := ByteArray.emptyWithCapacity (8 + 4 * offs.size)
  b := b ++ "LSO1".toUTF8
  for o in offs do
    let v := o.toUInt32
    b := b.push (v &&& 0xFF).toUInt8 |>.push ((v >>> 8) &&& 0xFF).toUInt8
      |>.push ((v >>> 16) &&& 0xFF).toUInt8 |>.push ((v >>> 24) &&& 0xFF).toUInt8
  return b

def decodeOffsets (b : ByteArray) : Option (Array Nat) := Id.run do
  if b.size < 4 || b.extract 0 4 != "LSO1".toUTF8 || (b.size - 4) % 4 != 0 then return none
  let n := (b.size - 4) / 4
  let mut out := Array.mkEmpty n
  for i in [0:n] do
    let p := 4 + 4 * i
    out := out.push (b[p]!.toNat ||| (b[p+1]!.toNat <<< 8) ||| (b[p+2]!.toNat <<< 16) ||| (b[p+3]!.toNat <<< 24))
  return some out

/-- 寫文件塊和 `docs.off`。`lines` 是每份文件一行 JSON。 -/
structure ChunkWriter where
  dir : FilePath
  chunk : Nat
  /-- 文件塊的路徑。 -/
  path : FilePath → Nat → FilePath := chunkPath
  /-- 位置檔的名字。 -/
  offName : String := "docs.off"
  buf : Array String := #[]
  next : Nat := 0
  offsets : Array Nat := #[]

def ChunkWriter.flush (w : ChunkWriter) : IO ChunkWriter := do
  if w.buf.isEmpty then return w
  let mut offs := w.offsets
  let mut pos := 0
  for l in w.buf do
    offs := offs.push pos
    pos := pos + l.utf8ByteSize + 1
  IO.FS.writeFile (w.path w.dir w.next) ("\n".intercalate w.buf.toList ++ "\n")
  return { w with buf := #[], next := w.next + 1, offsets := offs }

def ChunkWriter.add (w : ChunkWriter) (line : String) : IO ChunkWriter := do
  let w := { w with buf := w.buf.push line }
  if w.buf.size ≥ w.chunk then w.flush else return w

def ChunkWriter.finish (w : ChunkWriter) : IO Unit := do
  let w ← w.flush
  IO.FS.writeBinFile (w.dir / w.offName) (encodeOffsets w.offsets)

/-- 一份文件寫進文件庫：留內文時文件塊不含內文，內文另寫一行到 `body/`。 -/
structure DocWriter where
  docs : ChunkWriter
  bodies : Option ChunkWriter
  cols : ColWriter := {}

def DocWriter.new (dir : FilePath) (chunk : Nat) (body : BodyMode) : IO DocWriter := do
  IO.FS.createDirAll (dir / "docs")
  if body == .none then return { docs := { dir, chunk }, bodies := none }
  IO.FS.createDirAll (dir / "body")
  return { docs := { dir, chunk }, bodies := some { dir, chunk, path := bodyChunkPath, offName := "body.off" } }

/-- 一份文件要寫的東西：文件塊一行，留內文時再加內文塊一行，還有 meta 欄位的值。 -/
structure DocRow where
  line : String
  body : Option String
  cells : Array (Option String × ByteArray)

/-- `d` 已經依 BodyMode 處理過。 -/
def docRow (separateBody : Bool) (d : Doc) : DocRow :=
  let cells := docCells d
  if separateBody then
    { line := { d with body := "" }.toLine, body := some (String.fromUTF8! (FastJson.pushStr .empty d.body)), cells }
  else { line := d.toLine, body := none, cells }

def DocWriter.addRow (w : DocWriter) (r : DocRow) : IO DocWriter := do
  let { docs, bodies, cols } := w
  let docs ← docs.add r.line
  let cols := cols.add r.cells
  match bodies, r.body with
  | some b, some bl => return { docs, bodies := some (← b.add bl), cols }
  | _, _ => return { docs, bodies, cols }

/-- `d` 已經依 BodyMode 處理過。 -/
def DocWriter.add (w : DocWriter) (d : Doc) : IO DocWriter :=
  w.addRow (docRow w.bodies.isSome d)

/-- 依序寫入多份文件；每批的處理和轉成 JSON 分給 `jobs` 個核心做。 -/
def DocWriter.addAll (w : DocWriter) (body : BodyMode) (docs : Array Doc) (jobs : Nat := 1) :
    IO DocWriter := do
  let sep := w.bodies.isSome
  let batch := 4096
  let mut w := w
  let mut lo := 0
  while lo < docs.size do
    let hi := min docs.size (lo + batch)
    let rows := Par.map jobs (docs.extract lo hi) fun d => docRow sep (body.apply d)
    for r in rows do w ← w.addRow r
    lo := hi
  return w

def DocWriter.finish (w : DocWriter) : IO Unit := do
  w.docs.finish
  if let some b := w.bodies then b.finish
  w.cols.finish w.docs.dir

def encodePostings (ps : Array Posting) : ByteArray := Id.run do
  let mut b := ByteArray.empty
  let mut prev := 0
  for p in ps do
    let other := p.title != 0 || p.tags != 0
    b := b.pushVarint ((p.doc - prev) * 2 + (if other then 1 else 0))
    b := b.pushVarint p.body
    if other then
      b := (b.pushVarint p.title).pushVarint p.tags
    prev := p.doc
  return b

def decodePostings (bs : ByteArray) (df : Nat) : Option (Array Posting) := Id.run do
  -- 逐位元組讀，不經 `Reader`（每讀一個 varint 就配置一次物件太慢）。
  -- k 是正在讀這筆 posting 的第幾個數：0 文件差值×2+旗標、1 內文、2 標題、3 標籤。
  let mut out := Array.mkEmpty df
  let mut prev := 0
  let mut k := 0
  let mut cur := 0
  let mut shift := 1
  let mut d := 0
  let mut b := 0
  let mut t := 0
  for i in [0:bs.size] do
    let byte := bs[i]!.toNat
    if byte ≥ 0x80 then
      cur := cur + (byte - 0x80) * shift
      shift := shift * 0x80
    else
      let v := cur + byte * shift
      cur := 0
      shift := 1
      if k == 0 then
        d := v
        k := 1
      else if k == 1 then
        b := v
        if d % 2 == 1 then k := 2
        else
          prev := prev + d / 2
          out := out.push ⟨prev, 0, 0, b⟩
          k := 0
      else if k == 2 then
        t := v
        k := 3
      else
        prev := prev + d / 2
        out := out.push ⟨prev, t, v, b⟩
        k := 0
  if k != 0 || shift != 1 || out.size != df then return none
  return some out

/-- 把一個分片內的詞（已排序）編成位元組；每個詞給 df 和編碼好的 postings。 -/
def encodeShardBlocks (terms : Array (String × Nat × ByteArray)) : ByteArray := Id.run do
  let mut b := ByteArray.empty.pushMagic "LST1"
  b := b.pushVarint terms.size
  for (t, df, block) in terms do
    b := b.pushStr t
    b := b.pushVarint df
    b := b.pushVarint block.size
    b := b ++ block
  return b

/-- 把一個分片內的詞（已排序）編成位元組。 -/
def encodeShard (terms : Array (String × Array Posting)) : ByteArray :=
  encodeShardBlocks (terms.map fun (t, ps) => (t, ps.size, encodePostings ps))

/-- 一個詞編碼好的 postings（格式同 `encodePostings`）。建索引時直接存成位元組，
一筆只要兩三個位元組，不必每筆配置一個物件。 -/
structure TermBuf where
  bytes : ByteArray := .empty
  df : Nat := 0
  /-- 最後一筆的文件編號（下一筆從這裡算差值）。 -/
  last : Nat := 0
  deriving Inhabited

/-- 加一筆；文件編號要比之前的都大。 -/
@[inline] def TermBuf.push (b : TermBuf) (doc : Nat) (c : FieldCounts) : TermBuf :=
  -- 先拆開 b，位元組陣列只剩一個參照，才會就地加在後面（不然每加一筆就整個複製）
  let ⟨bytes, df, last⟩ := b
  let other := c.title != 0 || c.tags != 0
  let bs := (bytes.pushVarint ((doc - last) * 2 + (if other then 1 else 0))).pushVarint c.body
  let bs := if other then (bs.pushVarint c.title).pushVarint c.tags else bs
  { bytes := bs, df := df + 1, last := doc }

/-- 接上另一段（文件編號都比 `a` 的大）。`b` 的第一筆是絕對編號，改成相對 `a` 的最後一筆，其餘照抄。 -/
def TermBuf.append (a b : TermBuf) : TermBuf := Id.run do
  if b.df == 0 then return a
  if a.df == 0 then return b
  let some (v, r) := Reader.varint { data := b.bytes } | return a
  let ⟨bytes, df, last⟩ := a
  let bs := bytes.pushVarint ((v / 2 - last) * 2 + v % 2)
  let bs := b.bytes.copySlice r.pos bs bs.size (b.bytes.size - r.pos)
  return { bytes := bs, df := df + b.df, last := b.last }

/-- 詞 → 編碼好的 postings。 -/
abbrev PostingsBuilder := Std.HashMap String TermBuf

/-- 加入一份文件的詞頻。 -/
def PostingsBuilder.addDoc (pb : PostingsBuilder) (doc : Nat) (tf : Std.HashMap String FieldCounts) :
    PostingsBuilder := Id.run do
  let mut pb := pb
  for (t, c) in tf do
    pb := pb.alter t fun
      | some b => some (b.push doc c)
      | none => some (TermBuf.push {} doc c)
  return pb

/-- 接上另一個 builder（文件編號都比較大）。 -/
def PostingsBuilder.merge (pb other : PostingsBuilder) : PostingsBuilder := Id.run do
  let mut pb := pb
  for (t, b) in other do
    pb := pb.alter t fun
      | some a => some (a.append b)
      | none => some b
  return pb

/-- 依詞的雜湊分成幾份的 `PostingsBuilder`，好讓合併分給多個核心做。 -/
abbrev PartedBuilder := Array PostingsBuilder

/-- 詞 `t` 放在 `parts` 份裡的哪一份。 -/
@[inline] def partOf (t : String) (parts : Nat) : Nat :=
  (hash t).toNat % parts.max 1

def PartedBuilder.empty (parts : Nat) : PartedBuilder :=
  Array.replicate (parts.max 1) {}

def PartedBuilder.addDoc (pbs : PartedBuilder) (doc : Nat) (tf : Std.HashMap String FieldCounts) :
    PartedBuilder := Id.run do
  let mut pbs := pbs
  for (t, c) in tf do
    pbs := pbs.modify (partOf t pbs.size) fun pb => pb.alter t fun
      | some b => some (b.push doc c)
      | none => some (TermBuf.push {} doc c)
  return pbs

/-- 把幾份合成一個 `PostingsBuilder`（各份的詞不重複）。 -/
def PartedBuilder.toBuilder (pbs : PartedBuilder) : PostingsBuilder :=
  pbs.foldl (fun acc pb => pb.fold (fun acc t b => acc.insert t b) acc) {}

/-- 在分片裡找一個詞的 postings；找不到時回傳空陣列。 -/
def lookupShard (data : ByteArray) (term : String) : Except String (Array Posting) := do
  let some r := (Reader.magic { data } "LST1") | throw "分片檔格式錯誤"
  let some (n, r) := r.varint | throw "分片檔格式錯誤"
  let key := term.toUTF8
  let mut r := r
  for _ in [0:n] do
    let some (o, r1) := r.cmpStr key | throw "分片檔格式錯誤"
    let some (df, r2) := r1.varint | throw "分片檔格式錯誤"
    let some (len, r3) := r2.varint | throw "分片檔格式錯誤"
    match o with
    | .eq =>
      let some (bs, _) := r3.bytes len | throw "分片檔格式錯誤"
      let some ps := decodePostings bs df | throw "postings 格式錯誤"
      return ps
    | .gt => return #[]   -- 已排序，後面不會有
    | .lt =>
      let some r4 := r3.skip len | throw "分片檔格式錯誤"
      r := r4
  return #[]

/-- 把分片裡所有的詞和 df 列出來（給統計和合併用）。 -/
def listShard (data : ByteArray) : Except String (Array (String × Nat)) := do
  let some r := (Reader.magic { data } "LST1") | throw "分片檔格式錯誤"
  let some (n, r) := r.varint | throw "分片檔格式錯誤"
  let mut r := r
  let mut out := #[]
  for _ in [0:n] do
    let some (t, r1) := r.str | throw "分片檔格式錯誤"
    let some (df, r2) := r1.varint | throw "分片檔格式錯誤"
    let some (len, r3) := r2.varint | throw "分片檔格式錯誤"
    let some r4 := r3.skip len | throw "分片檔格式錯誤"
    out := out.push (t, df)
    r := r4
  return out

def encodeDocLens (lens : Array FieldCounts) : ByteArray := Id.run do
  let mut b := ByteArray.empty.pushMagic "LSD1"
  b := b.pushVarint lens.size
  for c in lens do
    b := ((b.pushVarint c.title).pushVarint c.tags).pushVarint c.body
  return b

def decodeDocLens (data : ByteArray) : Except String (Array FieldCounts) := do
  let some r := (Reader.magic { data } "LSD1") | throw "docs.bin 格式錯誤"
  let some (n, r) := r.varint | throw "docs.bin 格式錯誤"
  let mut r := r
  let mut out := Array.mkEmpty n
  for _ in [0:n] do
    let some (t, r1) := r.varint | throw "docs.bin 格式錯誤"
    let some (g, r2) := r1.varint | throw "docs.bin 格式錯誤"
    let some (b, r3) := r2.varint | throw "docs.bin 格式錯誤"
    out := out.push ⟨t, g, b⟩
    r := r3
  return out

/-- `ids.txt`：每行一個文件 id（JSON 字串，避免 id 裡有換行）。 -/
def idsText (ids : Array String) : String :=
  String.fromUTF8! <| ids.foldl (init := .empty) fun out i => (FastJson.pushStr out i).push 10

def parseIdsBytes (b : ByteArray) : Except String (Array String) := do
  let mut out := #[]
  let mut a := 0
  while a < b.size do
    let e := FastJson.findByte b b.size a 10
    if e > a then out := out.push (← FastJson.parseStrBytes b a e)
    a := e + 1
  return out

def parseIds (s : String) : Except String (Array String) := parseIdsBytes s.toUTF8

/-- 把分片裡所有的詞和 postings 解出來（給合併用）。 -/
def decodeShard (data : ByteArray) : Except String (Array (String × Array Posting)) := do
  let some r := (Reader.magic { data } "LST1") | throw "分片檔格式錯誤"
  let some (n, r) := r.varint | throw "分片檔格式錯誤"
  let mut r := r
  let mut out := #[]
  for _ in [0:n] do
    let some (t, r1) := r.str | throw "分片檔格式錯誤"
    let some (df, r2) := r1.varint | throw "分片檔格式錯誤"
    let some (len, r3) := r2.varint | throw "分片檔格式錯誤"
    let some (bs, r4) := r3.bytes len | throw "分片檔格式錯誤"
    let some ps := decodePostings bs df | throw "postings 格式錯誤"
    out := out.push (t, ps)
    r := r4
  return out

/-- 寫分段的其餘部分（文件塊以外）：docs.bin、ids.txt、詞典分片，最後寫 meta.json。`enc` 把一個詞的 postings 變成 df 和編碼好的位元組。 -/
def writeSegmentWith {α : Type} (dir : FilePath) (postings : Std.HashMap String α)
    (enc : α → Nat × ByteArray)
    (docLen : Array FieldCounts) (ids : Array String) (shards chunk : Nat) (body : BodyMode)
    (jobs : Nat := 1) : IO StoreInfo := do
  IO.FS.createDirAll (dir / "terms")
  IO.FS.writeBinFile (dir / "docs.bin") (encodeDocLens docLen)
  IO.FS.writeFile (dir / "ids.txt") (idsText ids)
  let mut buckets : Array (Array (String × α)) := Array.replicate shards #[]
  for (t, ps) in postings do
    let s := shardOf t shards
    buckets := buckets.modify s (·.push (t, ps))
  -- 排序和編碼分給多個核心；一批最多 jobs × 4 個分片，免得全部分片同時留在記憶體
  let jobs := Par.resolve jobs
  let per := jobs * 4
  let mut lo := 0
  while lo < shards do
    let hi := min shards (lo + per)
    let encoded := Par.map jobs (buckets.extract lo hi) fun bk =>
      encodeShardBlocks ((bk.qsort (fun a b => a.1 < b.1)).map fun (t, x) => let (df, bs) := enc x; (t, df, bs))
    for e in encoded, s in [lo:hi] do
      IO.FS.writeBinFile (shardPath dir s) e
    lo := hi
  let info : StoreInfo := {
    numDocs := docLen.size
    numTerms := postings.size
    shards := shards
    chunk := chunk
    totalLen := docLen.foldl FieldCounts.add {}
    body := body }
  -- meta.json 最後寫，代表這個分段完整
  IO.FS.writeFile (dir / "meta.json") (info.toJson.pretty ++ "\n")
  return info

def writeSegmentRest (dir : FilePath) (postings : Std.HashMap String (Array Posting))
    (docLen : Array FieldCounts) (ids : Array String) (shards chunk : Nat) (body : BodyMode)
    (jobs : Nat := 1) : IO StoreInfo :=
  writeSegmentWith dir postings (fun ps => (ps.size, encodePostings ps)) docLen ids shards chunk body jobs

/-- 準備寫分段的目錄：裡面若已有舊索引（有 meta.json）就清掉；
若目錄非空又不是索引，就拒絕寫入，避免蓋掉別的檔案。 -/
def prepareSegmentDir (dir : FilePath) : IO Unit := do
  if ← dir.pathExists then
    if ← (dir / "meta.json").pathExists then
      for sub in ["terms", "docs", "body", "cols"] do
        if ← (dir / sub).pathExists then IO.FS.removeDirAll (dir / sub)
      for f in ["docs.bin", "ids.txt", "docs.off", "body.off"] do
        if ← (dir / f).pathExists then IO.FS.removeFile (dir / f)
      IO.FS.removeFile (dir / "meta.json")
    else if !(← dir.readDir).isEmpty then
      throw <| IO.userError s!"{dir} 不是空目錄，也不是 leansearch 索引，不寫入"
  IO.FS.createDirAll (dir / "terms")
  IO.FS.createDirAll (dir / "docs")

/-- 把記憶體內的索引寫到目錄 `dir`。目錄裡若已有舊索引（有 meta.json）會整個換掉；
若目錄非空又不是索引，就拒絕寫入，避免蓋掉別的檔案。 -/
def writeIndex (ix : Index) (dir : FilePath) (shards : Option Nat := none) (chunk : Option Nat := none)
    (body : BodyMode := .full) (jobs : Nat := 1) : IO StoreInfo := do
  let shards := (shards.getD (defaultShards ix.postings.size)).max 1
  let chunk := (chunk.getD body.defaultChunk).max 1
  prepareSegmentDir dir
  -- 文件原文
  let w ← (← DocWriter.new dir chunk body).addAll body ix.docs jobs
  w.finish
  writeSegmentRest dir ix.postings ix.docLen (ix.docs.map (·.id)) shards chunk body jobs

/-- 從磁碟開啟的索引。只載入文件長度，其他部分搜尋時才讀。 -/
structure DiskIndex where
  dir : FilePath
  info : StoreInfo
  docLen : Array FieldCounts
  /-- 每份文件在文件塊裡的位置；舊版索引沒有 `docs.off` 時是空的。 -/
  offsets : Array Nat := #[]
  /-- 內文分開存（`body/`）時，每份內文在內文塊裡的位置。v0.9 以前的索引內文在文件塊裡，這裡是 none。 -/
  bodyOffsets : Option (Array Nat) := none

namespace DiskIndex

def openDir (dir : FilePath) : IO DiskIndex := do
  let metaPath := dir / "meta.json"
  unless ← metaPath.pathExists do throw <| IO.userError s!"{dir} 裡沒有 meta.json，不是索引目錄"
  let info ← IO.ofExcept (Json.parse (← IO.FS.readFile metaPath) >>= StoreInfo.fromJson?)
  unless readableFormats.contains info.format do
    throw <| IO.userError s!"索引格式 {info.format} 不支援（這版讀 {readableFormats}）"
  let docLen ← IO.ofExcept (decodeDocLens (← IO.FS.readBinFile (dir / "docs.bin")))
  if docLen.size != info.numDocs then throw <| IO.userError "docs.bin 和 meta.json 的文件數不一致"
  let offPath := dir / "docs.off"
  let offsets ← if ← offPath.pathExists then
      pure (((decodeOffsets (← IO.FS.readBinFile offPath)).filter (·.size == info.numDocs)).getD #[])
    else pure #[]
  let bodyOffPath := dir / "body.off"
  let bodyOffsets ← if ← bodyOffPath.pathExists then
      match decodeOffsets (← IO.FS.readBinFile bodyOffPath) with
      | some o => if o.size == info.numDocs then pure (some o)
                  else throw <| IO.userError "body.off 和 meta.json 的文件數不一致"
      | none => throw <| IO.userError "body.off 格式錯誤"
    else pure none
  return { dir, info, docLen, offsets, bodyOffsets }

def numDocs (ix : DiskIndex) : Nat := ix.info.numDocs

/-- 讀多個詞的 postings，同一個分片只讀一次。 -/
def postingsFor (ix : DiskIndex) (terms : Array String) : IO (Array (Array Posting)) := do
  let mut cache : Std.HashMap Nat ByteArray := {}
  let mut out := #[]
  for t in terms do
    let s := shardOf t ix.info.shards
    let data ← match cache[s]? with
      | some d => pure d
      | none => do
        let d ← IO.FS.readBinFile (shardPath ix.dir s)
        cache := cache.insert s d
        pure d
    out := out.push (← IO.ofExcept (lookupShard data t))
  return out

def postings (ix : DiskIndex) (term : String) : IO (Array Posting) := do
  return (← ix.postingsFor #[term])[0]!

/-- 讀每份文件的 id：有 `ids.txt` 就用，沒有（舊版索引）就從文件塊讀。 -/
def readIds (ix : DiskIndex) : IO (Array String) := do
  let p := ix.dir / "ids.txt"
  if ← p.pathExists then
    let ids ← IO.ofExcept (parseIdsBytes (← IO.FS.readBinFile p))
    if ids.size == ix.numDocs then return ids
  let mut out := #[]
  let numChunks := (ix.numDocs + ix.info.chunk - 1) / ix.info.chunk
  for c in [0:numChunks] do
    for line in (← IO.FS.readFile (chunkPath ix.dir c)).splitOn "\n" do
      if line.isEmpty then continue
      out := out.push (← IO.ofExcept (FastJson.parse line >>= Doc.fromJson?)).id
  return out

def search (ix : DiskIndex) (query : String) (limit : Nat := 10) (w : Weights := {}) (p : Bm25 := {}) :
    IO (Array Hit) := do
  let tps ← ix.postingsFor (uniqueTokens query)
  return rank ix.info.stats (fun i => ix.docLen[i]!) tps limit w p

/-- 位元組陣列裡每一行的開始位置。 -/
def lineStarts (b : ByteArray) : Array Nat := Id.run do
  let mut out := #[0]
  for i in [0:b.size] do
    if b[i]! == 10 && i + 1 < b.size then out := out.push (i + 1)
  return out

/-- 文件塊第 `k` 行的位元組範圍。 -/
private def lineRange (data : ByteArray) (starts : Array Nat) (k : Nat) : Nat × Nat :=
  let a := starts[k]?.getD data.size
  let b := (starts[k + 1]?.map (· - 1)).getD
    (if data.size > 0 && data[data.size - 1]! == 10 then data.size - 1 else data.size)
  (a, b)

/-- 用位置檔只讀文件塊第 `k` 行（不含換行）。`starts` 是這一塊每行的開始位置。 -/
private def readLineAt (path : FilePath) (starts : Array Nat) (k : Nat) : IO ByteArray := do
  let a := starts[k]?.getD 0
  match starts[k + 1]? with
  | some b => ReadAt.read path a (some (b - a - 1))
  | none =>
    let d ← ReadAt.read path a none
    return if d.size > 0 && d[d.size - 1]! == 10 then d.extract 0 (d.size - 1) else d

/-- 讀多份文件，同一塊只讀一次；有位置檔時只解析需要的那幾行。
Unix 上有位置檔時只讀需要的那一行（`pread`），不把整個塊讀進來。
`body := false` 時不讀內文（內文分開存的索引才省得到）。 -/
def getDocs (ix : DiskIndex) (ids : Array Nat) (body : Bool := true) : IO (Array Doc) := do
  let mut cache : Std.HashMap Nat (ByteArray × Array Nat) := {}
  let mut bcache : Std.HashMap Nat (ByteArray × Array Nat) := {}
  let mut out := #[]
  for i in ids do
    if i ≥ ix.numDocs then throw <| IO.userError s!"文件編號 {i} 超出範圍"
    let c := i / ix.info.chunk
    let k := i % ix.info.chunk
    if ReadAt.supported && !ix.offsets.isEmpty && (!body || ix.bodyOffsets.isSome) then
      let line ← readLineAt (chunkPath ix.dir c) (ix.offsets.extract (c * ix.info.chunk) ((c + 1) * ix.info.chunk)) k
      let mut d ← IO.ofExcept (Doc.parseBytes line 0 line.size |>.mapError (s!"文件塊 {c}：" ++ ·))
      if body then
        if let some boffs := ix.bodyOffsets then
          let bline ← readLineAt (bodyChunkPath ix.dir c) (boffs.extract (c * ix.info.chunk) ((c + 1) * ix.info.chunk)) k
          d := { d with body := ← IO.ofExcept (FastJson.parseStrBytes bline 0 bline.size |>.mapError (s!"內文塊 {c}：" ++ ·)) }
      out := out.push d
      continue
    let (data, starts) ← match cache[c]? with
      | some v => pure v
      | none => do
        let data ← IO.FS.readBinFile (chunkPath ix.dir c)
        let starts := if ix.offsets.isEmpty then lineStarts data
          else ix.offsets.extract (c * ix.info.chunk) ((c + 1) * ix.info.chunk)
        cache := cache.insert c (data, starts)
        pure (data, starts)
    let (a, e) := lineRange data starts k
    let mut d ← IO.ofExcept (Doc.parseBytes data a e |>.mapError (s!"文件塊 {c}：" ++ ·))
    if body then
      if let some boffs := ix.bodyOffsets then
        let (bdata, bstarts) ← match bcache[c]? with
          | some v => pure v
          | none => do
            let v := (← IO.FS.readBinFile (bodyChunkPath ix.dir c), boffs.extract (c * ix.info.chunk) ((c + 1) * ix.info.chunk))
            bcache := bcache.insert c v
            pure v
        let (a, e) := lineRange bdata bstarts k
        d := { d with body := ← IO.ofExcept (FastJson.parseStrBytes bdata a e |>.mapError (s!"內文塊 {c}：" ++ ·)) }
    out := out.push d
  return out

/-- 一個 meta 鍵（`none` 是 url）的欄位；沒有欄位檔的舊索引是 `none`。 -/
def column (ix : DiskIndex) (key : Option String) : IO (Option (Array MetaCell)) :=
  readColumn ix.dir ix.numDocs key

def getDoc (ix : DiskIndex) (i : Nat) : IO Doc := do
  return (← ix.getDocs #[i])[0]!

/-- 所有詞的數量與總 postings 數（會讀全部分片）。 -/
def countPostings (ix : DiskIndex) : IO Nat := do
  let mut total := 0
  for s in [0:ix.info.shards] do
    let ts ← IO.ofExcept (listShard (← IO.FS.readBinFile (shardPath ix.dir s)))
    total := ts.foldl (fun acc (_, df) => acc + df) total
  return total

end DiskIndex

/-- 同一個 id 出現多次時只留最後一份（後面的來源較新）。 -/
def dedupById (docs : Array Doc) : Array Doc := Id.run do
  let mut last : Std.HashMap String Nat := {}
  for d in docs, i in [0:docs.size] do
    last := last.insert d.id i
  let mut out := #[]
  for d in docs, i in [0:docs.size] do
    if last[d.id]? == some i then out := out.push d
  return out

/-- 目錄裡所有檔案的總大小。 -/
partial def dirSize (dir : FilePath) : IO Nat := do
  let mut total := 0
  for e in ← dir.readDir do
    if ← e.path.isDir then total := total + (← dirSize e.path)
    else total := total + (← e.path.metadata).byteSize.toNat
  return total

end LeanSearch
