import Lean.Data.Json
import LeanSearch.Index
import LeanSearch.Binary

/-!
# 磁碟索引

一個分段（見 `Segments.lean`）目錄的內容：

```
meta.json            格式版本、文件數、分片數、每塊文件數、欄位總長度
docs.bin             每份文件的欄位長度（varint），排名時要用
ids.txt              每份文件的 id（每行一個 JSON 字串），增量更新時判斷哪些文件被蓋掉
terms/NNNN.bin       詞典與 postings，依詞的 FNV-1a 雜湊分片
docs/NNNNN.jsonl     文件原文，每塊 `chunk` 份
```

`meta.json` 的 `body` 記錄內文存了多少：`full` 全文、`summary` 只留開頭一段、`none` 不留內文。
不論哪一種，倒排索引都是用全文建的，所以搜尋結果一樣，差別只在摘要。

`terms/NNNN.bin` 格式：
`"LST1"`、詞數，接著每個詞：字串、df、postings 位元組數、postings。
postings 每筆是：`文件編號差值 × 2 + 旗標`、內文次數，旗標為 1 時再接標題次數、標籤次數（全部 varint）。
大部分 posting 只出現在內文，這樣每筆通常只要 2 個位元組。
詞在分片內依字典順序排列。

搜尋時只讀 `meta.json`、`docs.bin`，加上查詢詞所在的分片和結果所在的文件塊，
所以不必把整個索引讀進記憶體。
-/

namespace LeanSearch
open Lean System

def storeFormat : Nat := 1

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
  | .summary =>
    let cs := d.body.toList
    if cs.length ≤ summaryChars then d
    else { d with body := String.ofList (cs.take summaryChars) ++ "…" }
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

def shardOf (term : String) (shards : Nat) : Nat := (fnv1a term).toNat % shards

/-- 依文件數挑分片數：大約每 512 份文件一個分片，最多 1024。 -/
def defaultShards (numDocs : Nat) : Nat := max 1 (min 1024 (numDocs / 512))

def encodePostings (ps : Array Posting) : ByteArray := Id.run do
  let mut b := ByteArray.empty
  let mut prev := 0
  for p in ps do
    let other := p.counts.title != 0 || p.counts.tags != 0
    b := b.pushVarint ((p.doc - prev) * 2 + (if other then 1 else 0))
    b := b.pushVarint p.counts.body
    if other then
      b := (b.pushVarint p.counts.title).pushVarint p.counts.tags
    prev := p.doc
  return b

def decodePostings (bs : ByteArray) (df : Nat) : Option (Array Posting) := do
  let mut r : Reader := { data := bs }
  let mut out := Array.mkEmpty df
  let mut prev := 0
  for _ in [0:df] do
    let (d, r1) ← r.varint
    let (b, r2) ← r1.varint
    r := r2
    let mut t := 0
    let mut g := 0
    if d % 2 == 1 then
      let (t', r3) ← r.varint
      let (g', r4) ← r3.varint
      t := t'
      g := g'
      r := r4
    prev := prev + d / 2
    out := out.push { doc := prev, counts := ⟨t, g, b⟩ }
  return out

/-- 把一個分片內的詞（已排序）編成位元組。 -/
def encodeShard (terms : Array (String × Array Posting)) : ByteArray := Id.run do
  let mut b := ByteArray.empty.pushMagic "LST1"
  b := b.pushVarint terms.size
  for (t, ps) in terms do
    let block := encodePostings ps
    b := b.pushStr t
    b := b.pushVarint ps.size
    b := b.pushVarint block.size
    b := b ++ block
  return b

/-- 在分片裡找一個詞的 postings；找不到時回傳空陣列。 -/
def lookupShard (data : ByteArray) (term : String) : Except String (Array Posting) := do
  let some r := (Reader.magic { data } "LST1") | throw "分片檔格式錯誤"
  let some (n, r) := r.varint | throw "分片檔格式錯誤"
  let mut r := r
  for _ in [0:n] do
    let some (t, r1) := r.str | throw "分片檔格式錯誤"
    let some (df, r2) := r1.varint | throw "分片檔格式錯誤"
    let some (len, r3) := r2.varint | throw "分片檔格式錯誤"
    if t == term then
      let some (bs, _) := r3.bytes len | throw "分片檔格式錯誤"
      let some ps := decodePostings bs df | throw "postings 格式錯誤"
      return ps
    if t > term then return #[]   -- 已排序，後面不會有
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
  String.join (ids.toList.map fun i => (Json.str i).compress ++ "\n")

def parseIds (s : String) : Except String (Array String) := do
  let mut out := #[]
  for line in s.splitOn "\n" do
    if line.isEmpty then continue
    out := out.push (← Json.parse line >>= fromJson?)
  return out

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

/-- 寫分段的其餘部分（文件塊以外）：docs.bin、ids.txt、詞典分片，最後寫 meta.json。 -/
def writeSegmentRest (dir : FilePath) (postings : Std.HashMap String (Array Posting))
    (docLen : Array FieldCounts) (ids : Array String) (shards chunk : Nat) (body : BodyMode) :
    IO StoreInfo := do
  IO.FS.createDirAll (dir / "terms")
  IO.FS.writeBinFile (dir / "docs.bin") (encodeDocLens docLen)
  IO.FS.writeFile (dir / "ids.txt") (idsText ids)
  let mut buckets : Array (Array (String × Array Posting)) := Array.replicate shards #[]
  for (t, ps) in postings do
    let s := shardOf t shards
    buckets := buckets.modify s (·.push (t, ps))
  for s in [0:shards] do
    let sorted := buckets[s]!.qsort (fun a b => a.1 < b.1)
    IO.FS.writeBinFile (shardPath dir s) (encodeShard sorted)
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

/-- 把記憶體內的索引寫到目錄 `dir`。目錄裡若已有舊索引（有 meta.json）會整個換掉；
若目錄非空又不是索引，就拒絕寫入，避免蓋掉別的檔案。 -/
def writeIndex (ix : Index) (dir : FilePath) (shards : Option Nat := none) (chunk : Nat := 256)
    (body : BodyMode := .full) : IO StoreInfo := do
  let shards := (shards.getD (defaultShards ix.numDocs)).max 1
  let chunk := chunk.max 1
  if ← dir.pathExists then
    if ← (dir / "meta.json").pathExists then
      for sub in ["terms", "docs"] do
        if ← (dir / sub).pathExists then IO.FS.removeDirAll (dir / sub)
      for f in ["docs.bin", "ids.txt"] do
        if ← (dir / f).pathExists then IO.FS.removeFile (dir / f)
      IO.FS.removeFile (dir / "meta.json")
    else if !(← dir.readDir).isEmpty then
      throw <| IO.userError s!"{dir} 不是空目錄，也不是 leansearch 索引，不寫入"
  IO.FS.createDirAll (dir / "terms")
  IO.FS.createDirAll (dir / "docs")
  -- 文件原文
  let numChunks := (ix.numDocs + chunk - 1) / chunk
  for c in [0:numChunks] do
    let lines := (ix.docs.extract (c * chunk) ((c + 1) * chunk)).map (fun d => (body.apply d).toJson.compress)
    IO.FS.writeFile (chunkPath dir c) ("\n".intercalate lines.toList ++ "\n")
  writeSegmentRest dir ix.postings ix.docLen (ix.docs.map (·.id)) shards chunk body

/-- 從磁碟開啟的索引。只載入文件長度，其他部分搜尋時才讀。 -/
structure DiskIndex where
  dir : FilePath
  info : StoreInfo
  docLen : Array FieldCounts

namespace DiskIndex

def openDir (dir : FilePath) : IO DiskIndex := do
  let metaPath := dir / "meta.json"
  unless ← metaPath.pathExists do throw <| IO.userError s!"{dir} 裡沒有 meta.json，不是索引目錄"
  let info ← IO.ofExcept (Json.parse (← IO.FS.readFile metaPath) >>= StoreInfo.fromJson?)
  if info.format != storeFormat then
    throw <| IO.userError s!"索引格式 {info.format} 不支援（這版讀 {storeFormat}）"
  let docLen ← IO.ofExcept (decodeDocLens (← IO.FS.readBinFile (dir / "docs.bin")))
  if docLen.size != info.numDocs then throw <| IO.userError "docs.bin 和 meta.json 的文件數不一致"
  return { dir, info, docLen }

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
    let ids ← IO.ofExcept (parseIds (← IO.FS.readFile p))
    if ids.size == ix.numDocs then return ids
  let mut out := #[]
  let numChunks := (ix.numDocs + ix.info.chunk - 1) / ix.info.chunk
  for c in [0:numChunks] do
    for line in (← IO.FS.readFile (chunkPath ix.dir c)).splitOn "\n" do
      if line.isEmpty then continue
      out := out.push (← IO.ofExcept (Json.parse line >>= Doc.fromJson?)).id
  return out

def search (ix : DiskIndex) (query : String) (limit : Nat := 10) (w : Weights := {}) (p : Bm25 := {}) :
    IO (Array Hit) := do
  let tps ← ix.postingsFor (uniqueTokens query)
  return rank ix.info.stats (fun i => ix.docLen[i]!) tps limit w p

/-- 讀多份文件，同一塊只讀一次。 -/
def getDocs (ix : DiskIndex) (ids : Array Nat) : IO (Array Doc) := do
  let mut cache : Std.HashMap Nat (Array String) := {}
  let mut out := #[]
  for i in ids do
    if i ≥ ix.numDocs then throw <| IO.userError s!"文件編號 {i} 超出範圍"
    let c := i / ix.info.chunk
    let lines ← match cache[c]? with
      | some ls => pure ls
      | none => do
        let ls := ((← IO.FS.readFile (chunkPath ix.dir c)).splitOn "\n").toArray
        cache := cache.insert c ls
        pure ls
    let line := lines[i % ix.info.chunk]?.getD ""
    out := out.push (← IO.ofExcept (Json.parse line >>= Doc.fromJson?))
  return out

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
