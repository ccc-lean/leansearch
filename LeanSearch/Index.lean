import Std.Data.HashMap
import LeanSearch.Tokenize
import LeanSearch.Doc
import LeanSearch.Par

/-!
# 倒排索引與 BM25

每個詞對應一串 posting：文件編號，加上這個詞在標題、標籤、內文各出現幾次。
排名用簡化的 BM25F：加權詞頻 = 標題次數 × 標題權重 + 標籤次數 × 標籤權重 + 內文次數 × 內文權重，
文件長度也用同樣的權重計算。權重在搜尋時才套用，所以改權重不必重建索引。
-/

namespace LeanSearch

structure Weights where
  title : Float := 3.0
  tags : Float := 2.0
  body : Float := 1.0
  deriving Inhabited, Repr

structure Bm25 where
  k1 : Float := 1.2
  b : Float := 0.75
  deriving Inhabited, Repr

/-- 各欄位的詞數。 -/
structure FieldCounts where
  title : Nat := 0
  tags : Nat := 0
  body : Nat := 0
  deriving Inhabited, Repr, BEq

def FieldCounts.add (a b : FieldCounts) : FieldCounts :=
  ⟨a.title + b.title, a.tags + b.tags, a.body + b.body⟩

def FieldCounts.weighted (c : FieldCounts) (w : Weights) : Float :=
  w.title * c.title.toFloat + w.tags * c.tags.toFloat + w.body * c.body.toFloat

/-- 一筆 posting：文件編號和這個詞在各欄位的次數。
欄位直接放在 posting 裡（不另外包一個 `FieldCounts` 物件），
每筆只要配置一個物件，建索引時省記憶體，用完釋放也快。 -/
structure Posting where
  doc : Nat
  title : Nat
  tags : Nat
  body : Nat
  deriving Inhabited, Repr, BEq

@[inline] def Posting.ofCounts (doc : Nat) (c : FieldCounts) : Posting := ⟨doc, c.title, c.tags, c.body⟩

@[inline] def Posting.counts (p : Posting) : FieldCounts := ⟨p.title, p.tags, p.body⟩

/-- 一份文件分詞後的結果：每個詞在各欄位的次數，以及各欄位長度。 -/
def analyze (d : Doc) : Std.HashMap String FieldCounts × FieldCounts := Id.run do
  -- 舊值直接改（不先 getD 再複製），HashMap 和計數物件都只有一個參照時就地更新
  let mut tf : Std.HashMap String FieldCounts := {}
  let ts := tokenize d.title
  for t in ts do
    tf := tf.alter t fun | some c => some { c with title := c.title + 1 } | none => some ⟨1, 0, 0⟩
  let gs := tokenize (" ".intercalate d.tags.toList)
  for t in gs do
    tf := tf.alter t fun | some c => some { c with tags := c.tags + 1 } | none => some ⟨0, 1, 0⟩
  let bs := tokenize d.body
  for t in bs do
    tf := tf.alter t fun | some c => some { c with body := c.body + 1 } | none => some ⟨0, 0, 1⟩
  return (tf, ⟨ts.size, gs.size, bs.size⟩)

/-- 排名需要的整體統計。 -/
structure CorpusStats where
  numDocs : Nat := 0
  totalLen : FieldCounts := {}
  deriving Inhabited, Repr

def CorpusStats.avgLen (s : CorpusStats) (w : Weights) : Float :=
  if s.numDocs == 0 then 1 else s.totalLen.weighted w / s.numDocs.toFloat

/-- BM25 的 idf，加 1 避免負值。 -/
def idf (numDocs df : Nat) : Float :=
  let n := numDocs.toFloat
  let df := df.toFloat
  Float.log (1 + (n - df + 0.5) / (df + 0.5))

structure Hit where
  doc : Nat
  score : Float
  deriving Inhabited, Repr

/-- 依照每個查詢詞的 postings 算分，回傳分數最高的前 `limit` 筆。
`docLen i` 是第 i 份文件的各欄位長度。 -/
def rank (stats : CorpusStats) (docLen : Nat → FieldCounts) (termPostings : Array (Array Posting))
    (limit : Nat) (w : Weights := {}) (p : Bm25 := {}) : Array Hit := Id.run do
  let avg := stats.avgLen w
  let mut scores : Std.HashMap Nat Float := {}
  for ps in termPostings do
    if ps.isEmpty then continue
    let idf := idf stats.numDocs ps.size
    for post in ps do
      let tf := post.counts.weighted w
      let len := (docLen post.doc).weighted w
      let norm := tf * (p.k1 + 1) / (tf + p.k1 * (1 - p.b + p.b * len / avg))
      scores := scores.insert post.doc (scores.getD post.doc 0 + idf * norm)
  let hits := scores.toArray.map fun (d, s) => ({ doc := d, score := s } : Hit)
  -- 分數高的在前；同分時文件編號小的在前，讓結果穩定。
  let sorted := hits.qsort fun a b => a.score > b.score || (a.score == b.score && a.doc < b.doc)
  return sorted.extract 0 limit

/-- 記憶體內的索引。 -/
structure Index where
  docs : Array Doc := #[]
  postings : Std.HashMap String (Array Posting) := {}
  docLen : Array FieldCounts := #[]
  stats : CorpusStats := {}
  deriving Inhabited

namespace Index

def numDocs (ix : Index) : Nat := ix.docs.size

/-- 某個詞出現在幾份文件裡。 -/
def docFreq (ix : Index) (term : String) : Nat :=
  (ix.postings.getD term #[]).size

def avgLen (ix : Index) (w : Weights := {}) : Float := ix.stats.avgLen w

/-- 加入一份文件。 -/
def add (ix : Index) (d : Doc) : Index := Id.run do
  let docId := ix.docs.size
  let (tf, len) := analyze d
  let mut postings := ix.postings
  for (t, c) in tf do
    postings := postings.alter t fun ps => some ((ps.getD #[]).push (Posting.ofCounts docId c))
  return { ix with
    docs := ix.docs.push d, postings, docLen := ix.docLen.push len,
    stats := { numDocs := ix.stats.numDocs + 1, totalLen := ix.stats.totalLen.add len } }

/-- 把 `docs[lo:hi]` 分詞，postings 用全域的文件編號。 -/
def analyzeRange (docs : Array Doc) (lo hi : Nat) :
    Std.HashMap String (Array Posting) × Array FieldCounts := Id.run do
  let mut postings : Std.HashMap String (Array Posting) := {}
  let mut lens := Array.mkEmpty (hi - lo)
  for i in [lo:hi] do
    let (tf, len) := analyze docs[i]!
    for (t, c) in tf do
      postings := postings.alter t fun ps => some ((ps.getD #[]).push (Posting.ofCounts i c))
    lens := lens.push len
  return (postings, lens)

/-- 建索引。`jobs` 是平行分詞的段數（0 表示用全部核心）。
各段的 postings 依段的順序接起來，所以每個詞的 postings 仍依文件編號排好，
結果和依序建的一樣。 -/
def build (docs : Array Doc) (jobs : Nat := 1) : Index := Id.run do
  let jobs := Par.resolve jobs
  -- 文件少時不值得開執行緒
  let parts := if docs.size < 64 then #[analyzeRange docs 0 docs.size]
    else Par.mapChunks jobs docs.size (analyzeRange docs)
  -- 轉成 List 再拆開，第一段的 postings 才不會被複製一份
  let l := parts.toList
  let docLen := l.foldl (fun acc p => acc ++ p.2) (Array.mkEmpty docs.size)
  let (postings, rest) := match l with
    | [] => (({} : Std.HashMap String (Array Posting)), [])
    | (m0, _) :: r => (m0, r)
  let mut postings := postings
  for (m, _) in rest do
    for (t, ps) in m do
      postings := postings.alter t fun old => some (match old with
        | some o => o ++ ps
        | none => ps)
  return { docs, postings, docLen,
           stats := { numDocs := docs.size, totalLen := docLen.foldl FieldCounts.add {} } }

/-- 用 BM25 搜尋，回傳分數最高的前 `limit` 筆。 -/
def search (ix : Index) (query : String) (limit : Nat := 10) (w : Weights := {}) (p : Bm25 := {}) :
    Array Hit :=
  let tps := (uniqueTokens query).map fun t => ix.postings.getD t #[]
  rank ix.stats (fun i => ix.docLen[i]!) tps limit w p

end Index

/-- 把分數印成小數點後 `digits` 位。 -/
def fmtScore (x : Float) (digits : Nat := 3) : String :=
  let scale := (10 : Float) ^ digits.toFloat
  let n := (x * scale).round.toUInt64.toNat
  let ip := n / (10 ^ digits)
  let fp := toString (n % (10 ^ digits))
  s!"{ip}.{"".pushn '0' (digits - fp.length) ++ fp}"

end LeanSearch
