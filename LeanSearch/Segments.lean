import Lean.Data.Json
import LeanSearch.Store

/-!
# 分段索引（增量更新）

索引目錄由幾個「分段」組成，每個分段是一個完整的小索引（格式見 `Store.lean`）。
`index.json` 列出分段的順序：

```json
{"format": 2, "next": 4,
 "segments": [{"name": "seg-000001", "deletes": []},
              {"name": "seg-000002", "deletes": ["github:a/b"]},
              {"name": "", "deletes": ["https://x.org/gone"]}]}
```

- **新增 / 更新**：新文件寫成一個新分段。新分段裡的 id 會蓋掉舊分段裡同 id 的文件。
- **刪除**：分段的 `deletes` 會刪掉它之前所有分段裡的這些 id；只刪不加時分段名稱是空的。
- **搜尋**：每個分段各自查 postings，去掉被蓋掉或刪掉的文件，再用全部有效文件的統計
  （文件數、各詞的 df、平均長度）一起算 BM25，所以分數跟整個重建一模一樣。
- **合併**（compact）：把所有有效文件的 postings 直接合成一個分段，不需要原始 JSONL，
  所以「不留內文」的索引也能合併。分段的內文存法不同時，用留得最少的那種。

舊版（v0.6 以前）的索引目錄沒有 `index.json`，只有 `meta.json`，視為只有一個分段（名稱 `.`）。
-/

namespace LeanSearch
open Lean System

def manifestFormat : Nat := 2

structure SegEntry where
  /-- 分段目錄名稱；空字串表示這一項只有刪除；`.` 表示舊版索引的根目錄。 -/
  name : String
  /-- 刪掉之前分段裡的這些 id。 -/
  deletes : Array String := #[]
  deriving Inhabited, Repr

structure Manifest where
  segments : Array SegEntry := #[]
  next : Nat := 1
  deriving Inhabited, Repr

def Manifest.toJson (m : Manifest) : Json :=
  Json.mkObj [("format", manifestFormat), ("next", m.next),
    ("segments", Json.arr (m.segments.map fun e =>
      Json.mkObj [("name", e.name), ("deletes", Json.arr (e.deletes.map Json.str))]))]

def Manifest.fromJson? (j : Json) : Except String Manifest := do
  let f ← j.getObjValAs? Nat "format"
  if f != manifestFormat then throw s!"index.json 格式 {f} 不支援（這版讀 {manifestFormat}）"
  let segs ← j.getObjValAs? (Array Json) "segments"
  let segments ← segs.mapM fun s => do
    return { name := ← s.getObjValAs? String "name",
             deletes := (s.getObjValAs? (Array String) "deletes").toOption.getD #[] : SegEntry }
  return { segments, next := ← j.getObjValAs? Nat "next" }

def segName (n : Nat) : String := s!"seg-{pad n 6}"

def segDir (dir : FilePath) (name : String) : FilePath :=
  if name == "." then dir else dir / name

def manifestPath (dir : FilePath) : FilePath := dir / "index.json"

def isIndexDir (dir : FilePath) : IO Bool := do
  return (← (manifestPath dir).pathExists) || (← (dir / "meta.json").pathExists)

def readManifest (dir : FilePath) : IO Manifest := do
  if ← (manifestPath dir).pathExists then
    IO.ofExcept (Json.parse (← IO.FS.readFile (manifestPath dir)) >>= Manifest.fromJson?)
  else if ← (dir / "meta.json").pathExists then
    return { segments := #[{ name := "." }], next := 1 }
  else throw <| IO.userError s!"{dir} 不是 leansearch 索引目錄"

/-- 先寫到暫存檔再改名，寫到一半中斷也不會留下壞掉的 index.json。 -/
def writeManifest (dir : FilePath) (m : Manifest) : IO Unit := do
  let tmp := dir / "index.json.tmp"
  IO.FS.writeFile tmp (m.toJson.pretty ++ "\n")
  IO.FS.rename tmp (manifestPath dir)

/-- 刪掉舊版索引放在根目錄的檔案。 -/
def removeRootSegment (dir : FilePath) : IO Unit := do
  for sub in ["terms", "docs", "body", "cols"] do
    if ← (dir / sub).pathExists then IO.FS.removeDirAll (dir / sub)
  for f in ["meta.json", "docs.bin", "ids.txt", "docs.off", "body.off"] do
    if ← (dir / f).pathExists then IO.FS.removeFile (dir / f)

/-- 清空索引目錄，只刪 leansearch 自己的檔案；目錄不是索引又不是空的就拒絕。 -/
def clearIndexDir (dir : FilePath) : IO Unit := do
  unless ← dir.pathExists do
    IO.FS.createDirAll dir
    return
  if ← isIndexDir dir then
    for e in ← dir.readDir do
      if e.fileName.startsWith "seg-" && (← e.path.isDir) then IO.FS.removeDirAll e.path
    removeRootSegment dir
    for f in ["index.json", "index.json.tmp"] do
      if ← (dir / f).pathExists then IO.FS.removeFile (dir / f)
  else if !(← dir.readDir).isEmpty then
    throw <| IO.userError s!"{dir} 不是空目錄，也不是 leansearch 索引，不寫入"

/-- 建一個全新的索引（一個分段），舊的索引整個換掉。`write` 把分段寫到給它的目錄。 -/
def createIndexWith (dir : FilePath) (write : FilePath → IO StoreInfo) : IO StoreInfo := do
  clearIndexDir dir
  let name := segName 1
  let info ← write (dir / name)
  writeManifest dir { segments := #[{ name }], next := 2 }
  return info

/-- 建一個全新的索引（一個分段），舊的索引整個換掉。 -/
def createIndex (ix : Index) (dir : FilePath) (shards : Option Nat := none) (chunk : Option Nat := none)
    (body : BodyMode := .full) (jobs : Nat := 1) : IO StoreInfo :=
  createIndexWith dir (writeIndex ix · shards chunk body jobs)

/-- 加一個分段：新文件（`numDocs` 份，由 `write` 寫到給它的目錄）蓋掉舊的同 id 文件，
`deletes` 刪掉舊文件。目錄還不是索引時就建新的。回傳新分段的資訊（只刪不加時是 `none`）。 -/
def addSegmentWith (dir : FilePath) (numDocs : Nat) (write : FilePath → IO StoreInfo)
    (deletes : Array String := #[]) : IO (Option StoreInfo) := do
  unless ← isIndexDir dir do
    if !deletes.isEmpty && numDocs == 0 then
      throw <| IO.userError s!"{dir} 還不是索引，沒有東西可以刪"
    return some (← createIndexWith dir write)
  let m ← readManifest dir
  let mut entry : SegEntry := { name := "", deletes }
  let mut info := none
  if numDocs > 0 then
    let name := segName m.next
    info := some (← write (dir / name))
    entry := { entry with name }
  writeManifest dir { segments := m.segments.push entry, next := m.next + 1 }
  return info

/-- 加一個分段：`ix` 裡的文件蓋掉舊的同 id 文件，`deletes` 刪掉舊文件。
目錄還不是索引時就建新的。回傳新分段的資訊（只刪不加時是 `none`）。 -/
def addSegment (ix : Index) (dir : FilePath) (deletes : Array String := #[])
    (shards : Option Nat := none) (chunk : Option Nat := none) (body : BodyMode := .full)
    (jobs : Nat := 1) : IO (Option StoreInfo) :=
  addSegmentWith dir ix.numDocs (writeIndex ix · shards chunk body jobs) deletes

/-- 開啟的一個分段。 -/
structure Seg where
  name : String
  disk : DiskIndex
  /-- 被後面的分段蓋掉或刪掉的文件（分段內的編號）。 -/
  dead : Std.HashSet Nat := {}
  /-- 這個分段第一份文件的全域編號。 -/
  base : Nat := 0

def Seg.isLive (s : Seg) (i : Nat) : Bool := !s.dead.contains i

/-- 從磁碟開啟的分段索引。全域文件編號 = 分段的 `base` + 分段內編號（含已刪除的）。 -/
structure MultiIndex where
  dir : FilePath
  manifest : Manifest
  segs : Array Seg
  docLen : Array FieldCounts
  /-- 只算有效文件。 -/
  stats : CorpusStats
  numDead : Nat

namespace MultiIndex

def openDir (dir : FilePath) : IO MultiIndex := do
  let m ← readManifest dir
  let needIds := m.segments.size > 1 || m.segments.any (!·.deletes.isEmpty)
  -- 從最新的分段往回算哪些文件被蓋掉或刪掉
  let mut killed : Std.HashSet String := {}
  let mut opened : Array (Option Seg) := Array.replicate m.segments.size none
  for k in (List.range m.segments.size).reverse do
    let e := m.segments[k]!
    if e.name != "" then
      let disk ← DiskIndex.openDir (segDir dir e.name)
      let mut dead : Std.HashSet Nat := {}
      if needIds then
        let ids ← disk.readIds
        if !killed.isEmpty then
          for id in ids, i in [0:ids.size] do
            if killed.contains id then dead := dead.insert i
        killed := killed.insertMany ids
      opened := opened.set! k (some { name := e.name, disk, dead })
    killed := killed.insertMany e.deletes
  let mut segs := #[]
  let mut base := 0
  let mut docLen := #[]
  let mut stats : CorpusStats := {}
  let mut numDead := 0
  for o in opened do
    let some s := o | continue
    segs := segs.push { s with base }
    base := base + s.disk.numDocs
    docLen := docLen ++ s.disk.docLen
    numDead := numDead + s.dead.size
    for l in s.disk.docLen, i in [0:s.disk.numDocs] do
      if s.isLive i then
        stats := { numDocs := stats.numDocs + 1, totalLen := stats.totalLen.add l }
  return { dir, manifest := m, segs, docLen, stats, numDead }

def numDocs (mi : MultiIndex) : Nat := mi.stats.numDocs

/-- 內文存法：所有分段一樣時就是那一種，不一樣時取留得最少的。 -/
def body (mi : MultiIndex) : BodyMode :=
  mi.segs.foldl (fun m s => if s.disk.info.body.level < m.level then s.disk.info.body else m) .full

/-- 多個詞的有效 postings（全域編號）。 -/
def postingsFor (mi : MultiIndex) (terms : Array String) : IO (Array (Array Posting)) := do
  let mut acc : Array (Array Posting) := terms.map fun _ => #[]
  for s in mi.segs do
    let tps ← s.disk.postingsFor terms
    for ps in tps, j in [0:tps.size] do
      let live :=
        if s.base == 0 && s.dead.isEmpty then ps
        else ps.filterMap fun p =>
          if s.isLive p.doc then some { p with doc := p.doc + s.base } else none
      acc := acc.modify j fun a => if a.isEmpty then live else a ++ live
  return acc

def search (mi : MultiIndex) (query : String) (limit : Nat := 10) (w : Weights := {})
    (p : Bm25 := {}) : IO (Array Hit) := do
  let tps ← mi.postingsFor (uniqueTokens query)
  return rank mi.stats (fun i => mi.docLen[i]!) tps limit w p

/-- 全域編號 → (分段, 分段內編號)。 -/
def locate (mi : MultiIndex) (g : Nat) : Option (Nat × Nat) := Id.run do
  for s in mi.segs, k in [0:mi.segs.size] do
    if s.base ≤ g && g < s.base + s.disk.numDocs then return some (k, g - s.base)
  return none

def getDocs (mi : MultiIndex) (ids : Array Nat) (body : Bool := true) : IO (Array Doc) := do
  -- 依分段分組讀，同一塊文件只讀一次
  let mut groups : Std.HashMap Nat (Array (Nat × Nat)) := {}
  for g in ids, pos in [0:ids.size] do
    let some (k, l) := mi.locate g | throw <| IO.userError s!"文件編號 {g} 超出範圍"
    groups := groups.alter k fun a => some ((a.getD #[]).push (pos, l))
  let mut out : Array Doc := Array.replicate ids.size default
  for (k, items) in groups do
    let some seg := mi.segs[k]? | continue
    let docs ← seg.disk.getDocs (items.map (·.2)) body
    for (pos, _) in items, d in docs do
      out := out.set! pos d
  return out

/-- 一個 meta 鍵（`none` 是 url）的欄位，用全域文件編號查。有分段沒有欄位檔時是 `none`。 -/
def column (mi : MultiIndex) (key : Option String) : IO (Option (Nat → MetaCell)) := do
  let mut cols : Array (Array MetaCell) := #[]
  for s in mi.segs do
    let some c ← s.disk.column key | return none
    cols := cols.push c
  -- 全域編號 = 分段的 base + 分段內編號，分段依序接起來，所以直接把各分段的欄位接成一個陣列
  let all := if h : cols.size = 1 then cols[0] else cols.foldl (· ++ ·) #[]
  return some fun g => all[g]?.getD .unknown

/-- 所有分段的總 postings 數（含已刪除的）。 -/
def countPostings (mi : MultiIndex) : IO Nat :=
  mi.segs.foldlM (fun acc s => return acc + (← s.disk.countPostings)) 0

/-- 有效文件的 id。 -/
def liveIds (mi : MultiIndex) : IO (Array String) := do
  let mut out := #[]
  for s in mi.segs do
    let ids ← s.disk.readIds
    for id in ids, i in [0:ids.size] do
      if s.isLive i then out := out.push id
  return out

end MultiIndex

/-- 把所有分段合成一個。不需要原始文件：postings 直接重新編號後合併。
回傳新分段的資訊。 -/
def compactIndex (dir : FilePath) (shards : Option Nat := none) (jobs : Nat := 1) : IO StoreInfo := do
  let mi ← MultiIndex.openDir dir
  let body := mi.body
  let chunk := body.defaultChunk
  let name := segName mi.manifest.next
  let out := dir / name
  if ← out.pathExists then IO.FS.removeDirAll out
  IO.FS.createDirAll (out / "docs")
  -- 新編號：依分段順序、分段內順序，跳過無效文件
  let mut newNum : Array (Array (Option Nat)) := #[]
  let mut n := 0
  for s in mi.segs do
    let mut a := Array.mkEmpty s.disk.numDocs
    for i in [0:s.disk.numDocs] do
      if s.isLive i then
        a := a.push (some n)
        n := n + 1
      else a := a.push none
    newNum := newNum.push a
  -- 文件塊、長度、id
  let mut w ← DocWriter.new out chunk body
  let mut lens : Array FieldCounts := #[]
  let mut ids : Array String := #[]
  for s in mi.segs do
    let numChunks := (s.disk.numDocs + s.disk.info.chunk - 1) / s.disk.info.chunk
    for c in [0:numChunks] do
      let lo := c * s.disk.info.chunk
      let hi := min s.disk.numDocs (lo + s.disk.info.chunk)
      let live := (Array.range (hi - lo)).map (· + lo) |>.filter s.isLive
      if live.isEmpty then continue
      let docs ← s.disk.getDocs live
      w ← w.addAll body docs jobs
      for d in docs, i in live do
        ids := ids.push d.id
        lens := lens.push s.disk.docLen[i]!
  w.finish
  -- postings：一次只解開一個分片，重新編號後直接編碼接上，不留整批 posting 物件
  let mut post : PostingsBuilder := {}
  for s in mi.segs, k in [0:mi.segs.size] do
    let nn := newNum[k]!
    for sh in [0:s.disk.info.shards] do
      let terms ← IO.ofExcept (decodeShard (← IO.FS.readBinFile (shardPath s.disk.dir sh)))
      for (t, ps) in terms do
        let mut b : TermBuf := {}
        for p in ps do
          if let some d := nn[p.doc]?.join then b := b.push d p.counts
        if b.df > 0 then
          post := post.alter t fun
            | some a => some (a.append b)
            | none => some b
  let shards := (shards.getD (defaultShards post.size)).max 1
  let info ← writeSegmentWith out post (fun b => (b.df, b.bytes)) lens ids shards chunk body jobs
  -- 先換 index.json，再刪舊分段
  writeManifest dir { segments := #[{ name }], next := mi.manifest.next + 1 }
  for e in mi.manifest.segments do
    if e.name == "." then removeRootSegment dir
    else if e.name != "" then
      let p := dir / e.name
      if ← p.pathExists then IO.FS.removeDirAll p
  return info

end LeanSearch
