import Std.Data.HashMap
import LeanSearch.Tokenize
import LeanSearch.Doc

/-!
# 倒排索引與 BM25

每個詞對應一串 posting（文件編號、加權詞頻）。
欄位加權用簡化的 BM25F：加權詞頻 = 標題詞頻 × 標題權重 + 標籤詞頻 × 標籤權重 + 內文詞頻，
文件長度也用同樣的權重計算。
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

structure Posting where
  doc : Nat
  tf : Float
  deriving Inhabited, Repr

structure Index where
  docs : Array Doc := #[]
  postings : Std.HashMap String (Array Posting) := {}
  docLen : Array Float := #[]
  totalLen : Float := 0
  weights : Weights := {}
  deriving Inhabited

namespace Index

def numDocs (ix : Index) : Nat := ix.docs.size

def avgLen (ix : Index) : Float :=
  if ix.docs.isEmpty then 1 else ix.totalLen / ix.docs.size.toFloat

/-- 某個詞出現在幾份文件裡。 -/
def docFreq (ix : Index) (term : String) : Nat :=
  (ix.postings.getD term #[]).size

private def addField (tf : Std.HashMap String Float) (text : String) (w : Float) :
    Std.HashMap String Float × Float := Id.run do
  let mut tf := tf
  let mut len := 0.0
  for t in tokenize text do
    tf := tf.insert t (tf.getD t 0 + w)
    len := len + w
  return (tf, len)

/-- 加入一份文件。 -/
def add (ix : Index) (d : Doc) : Index := Id.run do
  let w := ix.weights
  let docId := ix.docs.size
  let (tf, l1) := addField {} d.title w.title
  let (tf, l2) := addField tf (" ".intercalate d.tags.toList) w.tags
  let (tf, l3) := addField tf d.body w.body
  let len := l1 + l2 + l3
  let mut postings := ix.postings
  for (t, f) in tf do
    postings := postings.insert t ((postings.getD t #[]).push { doc := docId, tf := f })
  return { ix with
    docs := ix.docs.push d, postings, docLen := ix.docLen.push len, totalLen := ix.totalLen + len }

def build (docs : Array Doc) (weights : Weights := {}) : Index :=
  docs.foldl add { weights }

/-- BM25 的 idf，加 1 避免負值。 -/
def idf (ix : Index) (df : Nat) : Float :=
  let n := ix.numDocs.toFloat
  let df := df.toFloat
  Float.log (1 + (n - df + 0.5) / (df + 0.5))

end Index

structure Hit where
  doc : Nat
  score : Float
  deriving Inhabited, Repr

namespace Index

/-- 用 BM25 搜尋，回傳分數最高的前 `limit` 筆。 -/
def search (ix : Index) (query : String) (limit : Nat := 10) (p : Bm25 := {}) : Array Hit := Id.run do
  let terms := uniqueTokens query
  let avg := ix.avgLen
  let mut scores : Std.HashMap Nat Float := {}
  for t in terms do
    let ps := ix.postings.getD t #[]
    if ps.isEmpty then continue
    let idf := ix.idf ps.size
    for post in ps do
      let len := ix.docLen[post.doc]!
      let norm := post.tf * (p.k1 + 1) / (post.tf + p.k1 * (1 - p.b + p.b * len / avg))
      scores := scores.insert post.doc (scores.getD post.doc 0 + idf * norm)
  let hits := scores.toArray.map fun (d, s) => ({ doc := d, score := s } : Hit)
  -- 分數高的在前；同分時文件編號小的在前，讓結果穩定。
  let sorted := hits.qsort fun a b => a.score > b.score || (a.score == b.score && a.doc < b.doc)
  return sorted.extract 0 limit

end Index
end LeanSearch

namespace LeanSearch

/-- 把分數印成小數點後 `digits` 位。 -/
def fmtScore (x : Float) (digits : Nat := 3) : String :=
  let scale := (10 : Float) ^ digits.toFloat
  let n := (x * scale).round.toUInt64.toNat
  let ip := n / (10 ^ digits)
  let fp := toString (n % (10 ^ digits))
  s!"{ip}.{"".pushn '0' (digits - fp.length) ++ fp}"

end LeanSearch
