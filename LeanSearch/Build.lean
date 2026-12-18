import LeanSearch.Segments
import Std.Sync.Channel

/-!
# 串流建索引

從 JSONL 建一個分段，不把整批文件和 postings 留在記憶體：

1. 第一遍一塊一塊讀檔，只記下每份文件的 id 和是否通過過濾，算出要收哪些
   （同 id 以最後一份為準，跟 `dedupById` 一樣）。
2. 第二遍再讀一次，每塊收下的文件分給多個核心分詞、轉成 JSON，
   依序寫進文件塊；postings 直接編碼成位元組接起來（`PostingsBuilder`）。
3. 最後依分片排序、寫出。

結果和先載入全部文件再 `Index.build`、`writeIndex` 逐位元組相同。
-/

namespace LeanSearch
open System

/-- 第一遍的結果。 -/
structure DocScan where
  /-- 依檔案順序、檔內順序，每份解析成功的文件要不要收。 -/
  keep : Array Bool := #[]
  /-- 去掉重複 id 後的文件數。 -/
  unique : Nat := 0
  /-- 去掉重複 id、再過濾後要收的文件數。 -/
  kept : Nat := 0

/-- 第一遍：讀過所有檔案，決定收哪些文件。解析錯誤印到 stderr（同 `loadDocs`）。 -/
def scanJsonl (paths : Array String) (accept : Doc → Bool) (jobs : Nat := 0)
    (blockSize : Nat := 32 <<< 20) : IO DocScan := do
  let mut ids : Array String := #[]
  let mut ok : Array Bool := #[]
  for p in paths do
    let (ids', ok', _) ← foldJsonlBlocks p (ids, ok, 0) (blockSize := blockSize)
      fun (ids, ok, base) b hi => do
        let (docs, errs, n) := parseJsonlBlock b hi jobs
        for (l, err) in errs do IO.eprintln s!"略過 {p} 第 {base + l} 行：{err}"
        let flags := Par.map jobs docs accept
        return (ids ++ docs.map (·.id), ok ++ flags, base + n)
    ids := ids'
    ok := ok'
  let mut last : Std.HashMap String Nat := {}
  for id in ids, i in [0:ids.size] do
    last := last.insert id i
  let mut keep := Array.mkEmpty ids.size
  let mut kept := 0
  for id in ids, i in [0:ids.size] do
    let k := last[id]? == some i && ok[i]!
    keep := keep.push k
    if k then kept := kept + 1
  return { keep, unique := last.size, kept }

/-- 第二遍處理一段文件（`docs[lo:hi]`，文件編號從 `base + lo` 起）：
分詞後的 postings、各欄位長度、要寫進文件塊的行。 -/
def processRange (docs : Array Doc) (base lo hi : Nat) (sep : Bool) (body : BodyMode)
    (parts : Nat) : PartedBuilder × Array FieldCounts × Array (String × Option String) := Id.run do
  let mut pb := PartedBuilder.empty parts
  let mut lens := Array.mkEmpty (hi - lo)
  let mut lines := Array.mkEmpty (hi - lo)
  for i in [lo:hi] do
    let d := docs[i]!
    let (tf, len) := analyze d
    pb := pb.addDoc (base + i) tf
    lens := lens.push len
    lines := lines.push (docLines sep (body.apply d))
  return (pb, lens, lines)

/-- 合併 postings 的背景工作：每一份（依詞的雜湊分）各有一條專用執行緒，
從通道依序收到各塊的 builder 接在後面。

累積的 builder 一直留在那條執行緒裡：Lean 會把交給其他執行緒的物件標成多執行緒共用，
之後就不能就地更新、每改一次都得複製，所以不在執行緒之間傳來傳去。 -/
structure MergeWorkers where
  chans : Array (Std.CloseableChannel.Sync (Array PostingsBuilder))
  tasks : Array (Task (Except IO.Error PostingsBuilder))

def MergeWorkers.start (n : Nat) : IO MergeWorkers := do
  let mut chans := #[]
  let mut tasks := #[]
  for _ in [0:n.max 1] do
    -- 容量有限：合併跟不上時主執行緒會等，暫存的 builder 不會越積越多
    let ch ← Std.CloseableChannel.Sync.new (some 2)
    let t ← IO.asTask (prio := .dedicated) do
      let mut acc : PostingsBuilder := {}
      for ps in ch do
        for p in ps do acc := acc.merge p
      return acc
    chans := chans.push ch
    tasks := tasks.push t
  return { chans, tasks }

/-- 把一塊的各段結果（每段已依詞的雜湊分好）送給對應的合併工作。 -/
def MergeWorkers.send (mw : MergeWorkers) (parts : Array PartedBuilder) : IO Unit := do
  for ch in mw.chans, i in [0:mw.chans.size] do
    let ps := parts.map fun p => p[i]?.getD {}
    discard <| (ch.send ps).toBaseIO

/-- 等全部合併完，接成一個 `PostingsBuilder`（各份的詞不重複）。 -/
def MergeWorkers.finish (mw : MergeWorkers) : IO PostingsBuilder := do
  for ch in mw.chans do discard <| ch.close.toBaseIO
  let mut pbs : PartedBuilder := #[]
  for t in mw.tasks do pbs := pbs.push (← IO.ofExcept (← IO.wait t))
  return pbs.toBuilder

structure StreamState where
  w : DocWriter
  lens : Array FieldCounts := #[]
  ids : Array String := #[]
  /-- 目前讀到第幾份解析成功的文件（對應 `DocScan.keep`）。 -/
  ord : Nat := 0

/-- 第二遍：把 `keep` 標記要收的文件寫成分段目錄 `dir`。 -/
def writeSegmentStream (paths : Array String) (keep : Array Bool) (dir : FilePath)
    (shards : Option Nat := none) (chunk : Option Nat := none) (body : BodyMode := .full)
    (jobs : Nat := 0) (blockSize : Nat := 32 <<< 20) : IO StoreInfo := do
  let chunk := (chunk.getD body.defaultChunk).max 1
  prepareSegmentDir dir
  let w ← DocWriter.new dir chunk body
  let sep := w.bodies.isSome
  -- 依詞的雜湊分成幾份，合併時每份各用一個核心
  let nparts := Par.resolve jobs
  let mw ← MergeWorkers.start nparts
  let mut st : StreamState := { w }
  for p in paths do
    st ← foldJsonlBlocks p st (blockSize := blockSize) fun st b hi => do
      let (docs, _, _) := parseJsonlBlock b hi jobs
      let mut sel := #[]
      for d in docs, j in [0:docs.size] do
        if keep[st.ord + j]?.getD false then sel := sel.push d
      -- 先拆開狀態，各欄位只有一個參照，寫入和合併時才會就地更新
      let { w, lens, ids, ord } := st
      let base := ids.size
      let parts := Par.mapChunks jobs sel.size fun lo hi => processRange sel base lo hi sep body nparts
      let mut w := w
      let mut lens := lens
      for (_, lens', lines) in parts do
        for l in lines do w ← w.addLines l
        lens := lens ++ lens'
      mw.send (parts.map (·.1))
      return { w, lens, ids := ids ++ sel.map (·.id), ord := ord + docs.size }
  st.w.finish
  let pb ← mw.finish
  let shards := (shards.getD (defaultShards pb.size)).max 1
  writeSegmentWith dir pb (fun b => (b.df, b.bytes)) st.lens st.ids shards chunk body jobs

end LeanSearch
