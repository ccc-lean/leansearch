import Lean.Data.Json
import LeanSearch.Index
import LeanSearch.Glob
import LeanSearch.Url
import LeanSearch.Segments
import LeanSearch.Snippet

/-!
# 查詢語法與排名

| 寫法 | 意思 |
|---|---|
| `lean tactic` | 預設每個詞都要有；都有的文件一份也沒有時，改成有任一個詞就算 |
| `tactic OR proof` | 兩個詞有一個就好 |
| `+word` | 一定要有 |
| `-word`、`-"a b"` | 有就不要 |
| `"proof assistant"` | 片語：這幾個字要連在一起出現 |
| `title:word`、`tag:word` | 詞要出現在標題 / 標籤 |
| `site:github.com` | 網址的主機是它或它的子網域 |
| `stars:>=100`、`lean:4`、`license:MIT`、`language:Lean*` | `meta` 欄位條件：數字可用 `> >= < <= =`，字串不分大小寫、可用 `*` |

排名：先用 BM25F 算分，再對前 `window` 名做第二輪：
片語整段出現加分、查詢詞在內文靠得越近加分越多，另外可以依 `meta` 的數值（例如 stars）加權。
片語和詞距要看內文，用 `--body none` 建的索引沒有內文，只能看標題和描述。
-/

namespace LeanSearch
open Lean

inductive CmpOp where
  | eq | lt | le | gt | ge
  deriving Inhabited, BEq, Repr

structure MetaCond where
  key : String
  op : CmpOp := .eq
  value : String
  deriving Inhabited, BEq, Repr

structure Query where
  /-- 一般詞。每個子句是幾個可以互換（OR）的詞組，每個詞組是一個詞分出來的 token。 -/
  clauses : Array (Array (Array String)) := #[]
  required : Array (Array String) := #[]
  excluded : Array (Array String) := #[]
  /-- 片語（`wordUnits`），比對連續出現用。 -/
  phrases : Array (Array String) := #[]
  /-- 片語分出來的 token，查 postings 用。 -/
  phraseTokens : Array (Array String) := #[]
  /-- 排除的片語（`wordUnits`）；在第二輪讀內文時檢查。 -/
  excludedPhrases : Array (Array String) := #[]
  titleTerms : Array (Array String) := #[]
  tagTerms : Array (Array String) := #[]
  metas : Array MetaCond := #[]
  sites : Array String := #[]
  /-- 摘要標示用的文字。 -/
  highlight : String := ""
  deriving Inhabited, Repr

/-- 切出查詢的各項：空白分隔，雙引號內的空白不算。 -/
def lexQuery (s : String) : Array String := Id.run do
  let mut out := #[]
  let mut cur := ""
  let mut inQuote := false
  for c in s.toList do
    if c == '"' then
      inQuote := !inQuote
      cur := cur.push c
    else if (c.isWhitespace || c == '\u3000') && !inQuote then
      if !cur.isEmpty then out := out.push cur
      cur := ""
    else cur := cur.push c
  if !cur.isEmpty then out := out.push cur
  return out

private def unquote (s : String) : Option String :=
  if s.length ≥ 2 && s.startsWith "\"" && s.endsWith "\"" then
    some ((s.drop 1).dropEnd 1).toString
  else if s.startsWith "\"" then some (s.drop 1).toString   -- 沒有關上的引號
  else none

private def isKey (k : String) : Bool :=
  !k.isEmpty && k.all fun c => c.isAlpha || c == '_'

def parseCond (key v : String) : MetaCond :=
  let pick (p : String) (op : CmpOp) : Option MetaCond :=
    if v.startsWith p then some { key, op, value := (v.drop p.length).toString } else none
  (pick ">=" .ge <|> pick "<=" .le <|> pick ">" .gt <|> pick "<" .lt <|> pick "=" .eq).getD
    { key, op := .eq, value := v }

def parseQuery (s : String) : Query := Id.run do
  let mut q : Query := {}
  let mut hl : Array String := #[]
  let mut orNext := false
  for item in lexQuery s do
    if item == "OR" || item == "|" then
      orNext := !q.clauses.isEmpty
      continue
    if item == "AND" then continue
    let (sign, body) :=
      if item.length > 1 && item.startsWith "-" then ('-', (item.drop 1).toString)
      else if item.length > 1 && item.startsWith "+" then ('+', (item.drop 1).toString)
      else (' ', item)
    -- 片語
    if let some ph := unquote body then
      let toks := uniqueTokens ph
      if toks.isEmpty then continue
      match sign with
      | '-' =>
        if toks.size == 1 then q := { q with excluded := q.excluded.push toks }
        else q := { q with excludedPhrases := q.excludedPhrases.push (wordUnits ph) }
      | _ =>
        q := { q with phrases := q.phrases.push (wordUnits ph), phraseTokens := q.phraseTokens.push toks }
        hl := hl.push ph
      orNext := false
      continue
    -- 欄位:值
    match body.splitOn ":" with
    | key :: rest@(_ :: _) =>
      let v := ":".intercalate rest
      let k := key.toLower
      if isKey key && !v.isEmpty && k != "http" && k != "https" && sign != '-' then
        let v' := (unquote v).getD v
        if k == "title" || k == "intitle" then
          let toks := uniqueTokens v'
          unless toks.isEmpty do
            q := { q with titleTerms := q.titleTerms.push toks }
            hl := hl.push v'
        else if k == "tag" || k == "tags" then
          let toks := uniqueTokens v'
          unless toks.isEmpty do q := { q with tagTerms := q.tagTerms.push toks }
        else if k == "site" then
          q := { q with sites := q.sites.push v'.toLower }
        else
          q := { q with metas := q.metas.push (parseCond key v') }
        orNext := false
        continue
    | _ => pure ()
    -- 一般詞
    let toks := uniqueTokens body
    if toks.isEmpty then continue
    match sign with
    | '-' => q := { q with excluded := q.excluded.push toks }
    | '+' =>
      q := { q with required := q.required.push toks }
      hl := hl.push body
    | _ =>
      if orNext then
        q := { q with clauses := q.clauses.modify (q.clauses.size - 1) (·.push toks) }
      else
        q := { q with clauses := q.clauses.push #[toks] }
      hl := hl.push body
    orNext := false
  return { q with highlight := " ".intercalate hl.toList }

/-- 算分用的 token（不含排除的）。 -/
def Query.scoringTokens (q : Query) : Array String := Id.run do
  let mut seen : Std.HashSet String := {}
  let mut out := #[]
  let groups := q.clauses.foldl (· ++ ·) #[] ++ q.required ++ q.phraseTokens ++ q.titleTerms ++ q.tagTerms
  for g in groups do
    for t in g do
      unless seen.contains t do
        seen := seen.insert t
        out := out.push t
  return out

def Query.isEmpty (q : Query) : Bool :=
  q.scoringTokens.isEmpty && q.metas.isEmpty && q.sites.isEmpty

/-! ## meta 條件 -/

private def jsonText (j : Json) : Option String :=
  match j with
  | .str s => some s
  | .num n => some n.toString
  | .bool b => some (toString b)
  | _ => none

private def jsonNum (j : Json) : Option Float :=
  match j with
  | .num n => some n.toFloat
  | .str s => (s.toNat?).map (·.toFloat)
  | _ => none

private def parseFloat? (s : String) : Option Float :=
  match s.splitOn "." with
  | [a] => a.toNat?.map (·.toFloat)
  | [a, b] => do
    let ia ← (if a.isEmpty then some 0 else a.toNat?)
    let ib ← b.toNat?
    return ia.toFloat + ib.toFloat / (10 : Float) ^ b.length.toFloat
  | _ => none

def metaValue? (d : Doc) (key : String) : Option Json :=
  match d.extra.getObjVal? key with
  | .ok Json.null => none
  | .ok v => some v
  | .error _ => none

/-- 條件的值先解析好（數字、轉小寫），逐份文件檢查時不必重來。 -/
structure MetaCheck where
  key : String
  op : CmpOp
  num : Option Float
  pat : String

def MetaCond.prepare (c : MetaCond) : MetaCheck :=
  { key := c.key, op := c.op, num := parseFloat? c.value, pat := c.value.toLower }

def MetaCheck.run (c : MetaCheck) (v : Option Json) : Bool :=
  match v with
  | none => false
  | some v =>
    match c.op, jsonNum v, c.num with
    | .eq, some x, some y => x == y
    | .lt, some x, some y => x < y
    | .le, some x, some y => x ≤ y
    | .gt, some x, some y => x > y
    | .ge, some x, some y => x ≥ y
    | .eq, _, _ => match jsonText v with
      | some s => globMatch c.pat s.toLower
      | none => match v with
        | .arr xs => xs.any fun x => (jsonText x).any fun s => globMatch c.pat s.toLower
        | _ => false
    | _, _, _ => false

/-- 用 meta 鍵的值（沒有這個鍵時是 `none`）判斷條件。 -/
def MetaCond.checkVal (c : MetaCond) (v : Option Json) : Bool := c.prepare.run v

def MetaCond.check (c : MetaCond) (d : Doc) : Bool :=
  c.checkVal (metaValue? d c.key)

def siteMatches (site url : String) : Bool :=
  match Url.parse? url with
  | none => false
  | some u => u.host == site || u.host.endsWith ("." ++ site)

/-- 有內文就從內文取摘要；沒有內文（--body none）就用 meta 裡的 description。 -/
def docSnippet (d : Doc) (query : String) (width : Nat := 160) : String :=
  if d.body.isEmpty then
    match d.extra.getObjValAs? String "description" with
    | .ok s => snippet s query width
    | .error _ => ""
  else snippet d.body query width

/-! ## 片語與詞距 -/

/-- `needle` 是否連續出現在 `hay` 裡。 -/
def containsSeq (hay needle : Array String) : Bool := Id.run do
  if needle.isEmpty then return true
  if needle.size > hay.size then return false
  for i in [0:hay.size - needle.size + 1] do
    let mut ok := true
    for j in [0:needle.size] do
      if hay[i + j]! != needle[j]! then
        ok := false
        break
    if ok then return true
  return false

/-- `ids` 是否從某個位置起連續出現。`at` 是位置到字編號的表（`UnitTable.scan` 的結果）。 -/
def hasSeqAt (hits : Array (Nat × Nat)) (at_ : Std.HashMap Nat Nat) (ids : Array Nat) : Bool :=
  match ids[0]? with
  | none => true
  | some first => hits.any fun (p, j) =>
      j == first && (List.range ids.size).all fun t => at_[p + t]? == some ids[t]!

/-- 包含每一組至少一個字的最短區間長度（字數）。`hits` 是依位置排列的 (位置, 組)。 -/
def minSpanHits (k : Nat) (hits : Array (Nat × Nat)) : Option Nat := Id.run do
  if k == 0 then return none
  let mut count : Array Nat := Array.replicate k 0
  let mut covered := 0
  let mut best : Option Nat := none
  let mut lo := 0
  for hi in [0:hits.size] do
    let (_, g) := hits[hi]!
    if count[g]! == 0 then covered := covered + 1
    count := count.modify g (· + 1)
    while covered == k && lo ≤ hi do
      let (p0, g0) := hits[lo]!
      let span := hits[hi]!.1 - p0 + 1
      if best.all (span < ·) then best := some span
      count := count.modify g0 (· - 1)
      if count[g0]! == 0 then covered := covered - 1
      lo := lo + 1
  return best

/-- 包含每一組至少一個字的最短區間長度（字數）。找不到時回傳 none。 -/
def minSpan (units : Array String) (groups : Array (Std.HashSet String)) : Option Nat := Id.run do
  let k := groups.size
  if k == 0 then return none
  let mut groupOf : Std.HashMap String (Array Nat) := {}
  for g in groups, gi in [0:k] do
    for u in g do groupOf := groupOf.alter u fun old => some ((old.getD #[]).push gi)
  let mut hits := #[]
  for u in units, i in [0:units.size] do
    if let some gs := groupOf[u]? then
      for gi in gs do hits := hits.push (i, gi)
  return minSpanHits k hits

/-! ## 搜尋 -/

/-- 搜尋需要的資料來源；記憶體內的索引和磁碟上的分段索引都能提供。 -/
structure Searcher where
  stats : CorpusStats
  docLen : Nat → FieldCounts
  postingsFor : Array String → IO (Array (Array Posting))
  /-- 讀文件；第二個參數 false 時可以不讀內文（只有內文分開存的索引會省下來）。 -/
  getDocs : Array Nat → Bool → IO (Array Doc)
  /-- 所有有效文件（只有條件、沒有詞的查詢用）。 -/
  allDocs : IO (Array Nat)
  /-- meta 鍵（`none` 是 url）的欄位；沒有欄位檔時是 `none`，照舊讀文件。 -/
  column : Option String → IO (Option (Nat → MetaCell)) := fun _ => pure none

def Searcher.ofIndex (ix : Index) : Searcher where
  stats := ix.stats
  docLen := fun i => ix.docLen[i]!
  postingsFor := fun ts => return ts.map fun t => ix.postings.getD t #[]
  getDocs := fun ids _ => return ids.map fun i => ix.docs[i]!
  allDocs := return Array.range ix.numDocs

def MultiIndex.searcher (mi : MultiIndex) : Searcher where
  stats := mi.stats
  docLen := fun i => mi.docLen[i]!
  postingsFor := mi.postingsFor
  getDocs := fun ids body => mi.getDocs ids body
  allDocs := return mi.segs.foldl (fun acc s =>
    acc ++ ((Array.range s.disk.numDocs).filter s.isLive).map (· + s.base)) #[]
  column := mi.column

inductive MatchMode where
  /-- 每個子句都要符合。 -/
  | all
  /-- 符合任一個子句就好。 -/
  | any
  /-- 先試 `all`，一份都沒有時改用 `any`。 -/
  | auto
  deriving Inhabited, BEq, Repr

structure SearchOptions where
  limit : Nat := 10
  mode : MatchMode := .auto
  weights : Weights := {}
  bm25 : Bm25 := {}
  /-- 依 `meta` 數值加權：分數 × (1 + 權重 × log10(1 + 值))。 -/
  boosts : Array (String × Float) := #[]
  /-- 第二輪排名看前幾名。 -/
  window : Nat := 100
  /-- 詞距加分上限（查詢詞緊鄰時）。 -/
  proximity : Float := 0.3
  /-- 片語整段出現的加分。 -/
  phraseBonus : Float := 0.3
  /-- 片語和詞距只看標題和內文的前幾個字。 -/
  maxUnits : Nat := 5000
  deriving Inhabited, Repr

structure Result where
  doc : Nat
  score : Float
  data : Doc
  deriving Inhabited

structure SearchResult where
  hits : Array Result
  /-- 符合詞的條件的文件數（meta、site、片語條件在第二輪才檢查，不算在內）。 -/
  matched : Nat
  /-- 有沒有從「全部都要」放寬成「有一個就好」。 -/
  relaxed : Bool := false
  deriving Inhabited

private def bm25Term (stats : CorpusStats) (avg : Float) (df : Nat) (c len : FieldCounts)
    (w : Weights) (p : Bm25) : Float :=
  let tf := c.weighted w
  let l := len.weighted w
  idf stats.numDocs df * (tf * (p.k1 + 1) / (tf + p.k1 * (1 - p.b + p.b * l / avg)))

/-- postings 依文件編號排好；回傳陣列的第 `d` 格是文件 `d` 在 postings 的位置 + 1，沒有就是 0。 -/
def postingSlots (ps : Array Posting) : Array Nat := Id.run do
  let some last := ps.back? | return #[]
  let mut slot := Array.replicate (last.doc + 1) 0
  for p in ps, j in [0:ps.size] do
    slot := slot.set! p.doc (j + 1)
  return slot

/-- 把 `a[lo, hi)` 依 `p` 分成三段（大於、等於、小於），回傳等於那段的起訖。 -/
private def partition3 (a : FloatArray) (lo hi : Nat) (p : Float) : FloatArray × Nat × Nat := Id.run do
  let mut a := a
  let mut lt := lo
  let mut i := lo
  let mut gt := hi
  while i < gt do
    let x := a.get! i
    if x > p then
      let y := a.get! lt
      a := (a.set! lt x).set! i y
      lt := lt + 1
      i := i + 1
    else if x < p then
      gt := gt - 1
      let y := a.get! gt
      a := (a.set! gt x).set! i y
    else i := i + 1
  return (a, lt, gt)

/-- 第 `k` 大的值（從 0 算）；`k` 要小於 `a.size`。 -/
def kthLargest (a : FloatArray) (k : Nat) : Float := Id.run do
  let mut a := a
  let mut lo := 0
  let mut hi := a.size
  for _ in [0:a.size + 1] do
    if hi ≤ lo + 1 then break
    let p := a.get! ((lo + hi) / 2)
    let (a', eqLo, eqHi) := partition3 a lo hi p
    a := a'
    if k < eqLo then hi := eqLo
    else if k < eqHi then return p
    else lo := eqHi
  return a.get! lo

/-- 依分數由高到低、同分依文件編號，取前 `k` 名；和整個排序後取前 `k` 名相同。 -/
def topScored (xs : Array (Nat × Float)) (k : Nat) : Array (Nat × Float) :=
  let cmp := fun (a b : Nat × Float) => a.2 > b.2 || (a.2 == b.2 && a.1 < b.1)
  if k == 0 then #[]
  else if xs.size ≤ k then xs.qsort cmp
  else
    let v := kthLargest ⟨xs.map (·.2)⟩ (k - 1)
    ((xs.filter (·.2 ≥ v)).qsort cmp).extract 0 k

def search (s : Searcher) (q : Query) (o : SearchOptions := {}) : IO SearchResult := do
  let toks := q.scoringTokens
  let exToks := (q.excluded.foldl (· ++ ·) #[]).filter (!toks.contains ·)
  let allToks := toks ++ exToks
  let tps ← s.postingsFor allToks
  -- postings 依文件編號排好，查某份文件的次數用二分搜尋，不另建雜湊表
  -- 每個詞另建「文件編號 → postings 位置 + 1」的陣列，查某份文件的次數不必搜尋
  let mut tp : Std.HashMap String (Array Posting × Array Nat) := {}
  let mut df : Std.HashMap String Nat := {}
  for t in allToks, ps in tps do
    df := df.insert t ps.size
    tp := tp.insert t (ps, postingSlots ps)
  let counts (t : String) (d : Nat) : Option FieldCounts :=
    match tp[t]? with
    | some (ps, slot) => match slot[d]? with
      | some (j + 1) => ps[j]?.map (·.counts)
      | _ => none
    | none => none
  let has (d : Nat) (g : Array String) : Bool := g.all fun t => (counts t d).isSome
  let inTitle (d : Nat) (g : Array String) : Bool := g.all fun t => (counts t d).any (·.title > 0)
  let inTags (d : Nat) (g : Array String) : Bool := g.all fun t => (counts t d).any (·.tags > 0)
  -- 候選文件
  let cands ← if toks.isEmpty then s.allDocs else do
    if h : toks.size = 1 then pure (((tp[toks[0]]?).map (·.1)).getD #[] |>.map (·.doc))
    else
      let mut set : Std.HashSet Nat := {}
      for t in toks do
        for p in ((tp[t]?).map (·.1)).getD #[] do set := set.insert p.doc
      pure set.toArray
  let base (d : Nat) : Bool :=
    q.required.all (has d) && !(q.excluded.any (has d)) && q.phraseTokens.all (has d) &&
    q.titleTerms.all (inTitle d) && q.tagTerms.all (inTags d)
  let clauseOk (d : Nat) (c : Array (Array String)) : Bool := c.any (has d)
  let matchAll := cands.filter fun d => base d && q.clauses.all (clauseOk d)
  let (matched, relaxed) :=
    if !matchAll.isEmpty || o.mode == .all || q.clauses.size ≤ 1 then (matchAll, false)
    else if o.mode == .any || o.mode == .auto then
      (cands.filter fun d => base d && (q.clauses.isEmpty || q.clauses.any (clauseOk d)), true)
    else (matchAll, false)
  let matched := if o.mode == .any then
      cands.filter fun d => base d && (q.clauses.isEmpty || q.clauses.any (clauseOk d))
    else matched
  -- 第一輪：BM25F
  let avg := s.stats.avgLen o.weights
  let scored := matched.map fun d => Id.run do
    let len := s.docLen d
    let mut sc := 0.0
    for t in toks do
      if let some c := counts t d then sc := sc + bm25Term s.stats avg (df.getD t 0) c len o.weights o.bm25
    return (d, sc)
  -- 只有條件時分數都是 0、候選已依編號排好；有詞時先只排前面幾名，第二輪不夠用再全部排
  let byScore := fun (a b : Nat × Float) => a.2 > b.2 || (a.2 == b.2 && a.1 < b.1)
  let mut sorted := if toks.isEmpty then scored else topScored scored (4 * max o.window o.limit + 64)
  let mut unsorted : Bool := sorted.size < scored.size
  -- 第二輪：讀文件，檢查 meta / site / 片語，加上片語、詞距、meta 加權
  -- 只有條件沒有詞時，排序全靠第二輪，所以每份候選都要看
  let window := if toks.isEmpty then sorted.size else max o.window o.limit
  let groups : Array (Std.HashSet String) :=
    (q.clauses.map fun c => Std.HashSet.ofArray (c.filterMap fun g => (wordUnits (" ".intercalate g.toList))[0]?)) ++
    (q.required.map fun g => Std.HashSet.ofArray ((wordUnits (" ".intercalate g.toList)).extract 0 1))
  let groups := groups.filter (!·.isEmpty)
  let needUnits := !q.phrases.isEmpty || !q.excludedPhrases.isEmpty || groups.size ≥ 2
  -- 第二輪只找查詢用到的字的位置，不把整段內文切成字串
  let (targetIdx, targets) := Id.run do
    let mut idx : Std.HashMap String Nat := {}
    let mut arr : Array String := #[]
    for u in q.phrases.flatten ++ q.excludedPhrases.flatten ++ groups.flatMap (·.toArray) do
      unless idx.contains u do
        idx := idx.insert u arr.size
        arr := arr.push u
    return (idx, arr)
  let table := UnitTable.ofArray targets
  let toIds (ph : Array String) : Array Nat := ph.map fun u => targetIdx.getD u 0
  let phraseIds := q.phrases.map toIds
  let exclIds := q.excludedPhrases.map toIds
  -- 每個字屬於哪些詞組（詞距用）
  let groupsOf : Array (Array Nat) := Id.run do
    let mut g : Array (Array Nat) := Array.replicate targets.size #[]
    for grp in groups, gi in [0:groups.size] do
      for u in grp do
        if let some j := targetIdx[u]? then g := g.modify j (·.push gi)
    return g
  -- meta 欄位檔：有 meta、site 條件或只有條件時，先用欄位判斷，存不下的值才讀文件
  let useCols := toks.isEmpty || !q.metas.isEmpty || !q.sites.isEmpty
  let colKeys : Array String := (q.metas.map (·.key) ++ o.boosts.map (·.1)).foldl
    (fun a k => if a.contains k then a else a.push k) #[]
  let cols? : Option (Array (Nat → MetaCell) × Option (Nat → MetaCell)) ← if useCols then do
      let mut cs := #[]
      let mut ok := true
      for k in colKeys do
        match ← s.column (some k) with
        | some c => cs := cs.push c
        | none => ok := false; break
      if !ok then pure none
      else if q.sites.isEmpty then pure (some (cs, none))
      else match ← s.column none with
        | some u => pure (some (cs, some u))
        | none => pure none
    else pure none
  let keyIdx : Std.HashMap String Nat := Std.HashMap.ofList (colKeys.toList.zip (List.range colKeys.size))
  -- 欄位判斷不了（沒有欄位檔，或值沒存）時要讀文件
  let needDoc (d : Nat) : Bool := match cols? with
    | none => true
    | some (cs, u) => cs.any (fun c => c d matches .unknown) || u.any (fun f => f d matches .unknown)
  -- 讀了文件就看文件，沒讀就看欄位
  let metaOf (d : Nat) (doc : Option Doc) (k : String) : Option Json :=
    match doc, cols? with
    | some x, _ => metaValue? x k
    | none, some (cs, _) => match (keyIdx[k]?.bind (cs[·]?)) with
      | some c => match c d with
        | .val j => some j
        | _ => none
      | none => none
    | none, none => none
  let urlOf (d : Nat) (doc : Option Doc) : String :=
    match doc, cols? with
    | some x, _ => x.url
    | none, some (_, some u) => match u d with
      | .val (.str s) => s
      | _ => ""
    | _, _ => ""
  let metaChecks := q.metas.map (·.prepare)
  let mut out : Array Result := #[]
  let mut i := 0
  while (i < sorted.size || unsorted) && out.size < window do
    if i ≥ sorted.size then
      sorted := scored.qsort byScore
      unsorted := false
      continue
    let batch := sorted.extract i (i + max 16 (min 256 (window - out.size)))
    -- 先用欄位或不含內文的文件做 meta / site 過濾，需要片語或詞距時才讀通過者的內文
    let toRead := (batch.map (·.1)).filter needDoc
    let light : Std.HashMap Nat Doc :=
      Std.HashMap.ofList (toRead.toList.zip (← s.getDocs toRead false).toList)
    let pass := batch.filterMap fun (d, sc) =>
      let doc := light[d]?
      if metaChecks.all (fun c => c.run (metaOf d doc c.key)) &&
          (q.sites.isEmpty || q.sites.any (siteMatches · (urlOf d doc))) then some (d, sc, doc)
      else none
    let docs ← if needUnits && !pass.isEmpty then (·.map some) <$> s.getDocs (pass.map (·.1)) true
      else pure (pass.map (·.2.2))
    for (d, sc, _) in pass, doc? in docs do
      if out.size ≥ window then break
      let doc := doc?.getD default
      let desc := ((metaValue? doc "description").bind jsonText).getD ""
      let text := doc.title ++ " \u0000 " ++ (if doc.body.isEmpty then desc else doc.body)
      let (hits, seen) := if needUnits then table.scan text o.maxUnits else (#[], 0)
      let at_ : Std.HashMap Nat Nat :=
        if phraseIds.isEmpty && exclIds.isEmpty then {} else Std.HashMap.ofList hits.toList
      let mut mult := 1.0
      if exclIds.any (hasSeqAt hits at_) then continue
      if !phraseIds.isEmpty then
        let found := phraseIds.all (hasSeqAt hits at_)
        -- 沒有內文時（--body none）或內文太長只看了前面時，無法確認片語：不排除，也不加分
        if !found && !doc.body.isEmpty && seen < o.maxUnits then continue
        if found then mult := mult * (1 + o.phraseBonus)
      if groups.size ≥ 2 then
        let ghits := hits.flatMap fun (p, j) => groupsOf[j]!.map (p, ·)
        if let some span := minSpanHits groups.size ghits then
          let k := groups.size.toFloat
          mult := mult * (1 + o.proximity * (k - 1) / (max (span.toFloat - 1) (k - 1)))
      let mut boost := 0.0
      for (key, w) in o.boosts do
        if let some v := (metaOf d doc? key).bind jsonNum then
          if v > 0 then boost := boost + w * Float.log10 (1 + v)
      let final := if toks.isEmpty then boost else sc * mult * (1 + boost)
      out := out.push { doc := d, score := final, data := doc }
    i := i + batch.size
  let ranked := out.qsort fun a b => a.score > b.score || (a.score == b.score && a.doc < b.doc)
  -- 最後幾筆讀完整文件（含內文），摘要要用
  let top := ranked.extract 0 o.limit
  let full ← s.getDocs (top.map (·.doc)) true
  let hits := (top.zip full).map fun (r, doc) => { r with data := doc }
  return { hits, matched := matched.size, relaxed }

end LeanSearch
