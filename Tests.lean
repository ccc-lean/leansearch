import LeanSearch

open LeanSearch

/-! 簡單的測試框架：每個檢查失敗就印出訊息，最後回傳失敗數。 -/

structure TestState where
  passed : Nat := 0
  failed : Nat := 0

abbrev TestM := StateT TestState IO

def check (name : String) (cond : Bool) (detail : String := "") : TestM Unit := do
  if cond then
    modify fun s => { s with passed := s.passed + 1 }
  else
    modify fun s => { s with failed := s.failed + 1 }
    IO.eprintln s!"FAIL {name} {detail}"

def checkEq [BEq α] [ToString α] (name : String) (got want : α) : TestM Unit :=
  check name (got == want) s!"got {got} want {want}"

def testTokenize : TestM Unit := do
  checkEq "ascii lower" (tokenize "Hello, World!") #["hello", "world"]
  checkEq "lean ident" (tokenize "Nat.add_comm") #["nat", "add", "comm"]
  checkEq "cjk bigram" (tokenize "搜尋引擎") #["搜", "尋", "引", "擎", "搜尋", "尋引", "引擎"]
  checkEq "mixed" (tokenize "Lean定理") #["lean", "定", "理", "定理"]
  checkEq "fullwidth" (tokenize "ＡＢＣ１２３") #["abc123"]
  checkEq "unicode letters" (tokenize "α β ℕ") #["α", "β", "ℕ"]
  checkEq "cjk punct splits" (tokenize "爬蟲，索引") #["爬", "蟲", "爬蟲", "索", "引", "索引"]
  checkEq "empty" (tokenize "  ,,  ") #[]
  checkEq "too long dropped" (tokenize (String.ofList (List.replicate 100 'a'))) #[]
  checkEq "unique" (uniqueTokens "a b a c b") #["a", "b", "c"]

def testDoc : TestM Unit := do
  let (docs, errs) := parseJsonl "# comment\n{\"id\":\"1\",\"title\":\"T\",\"tags\":[\"x\"],\"meta\":{\"stars\":3}}\n\n{\"url\":\"http://u\"}\nnot json\n{\"title\":\"no id\"}\n"
  checkEq "jsonl docs" docs.size 2
  checkEq "jsonl errs" errs.size 2
  checkEq "id from url" docs[1]!.id "http://u"
  checkEq "tags" docs[0]!.tags #["x"]
  checkEq "meta" (docs[0]!.extra.getObjValAs? Nat "stars" |>.toOption) (some 3)

def sampleDocs : Array Doc := #[
  { id := "a", title := "Lean theorem prover", body := "Lean is a functional programming language and theorem prover." },
  { id := "b", title := "Cooking", body := "Tomato and egg. Eggs are tasty." },
  { id := "c", title := "Search engines", body := "A crawler downloads pages; an index makes search fast. Lean can be used to write a search engine." },
  { id := "d", title := "搜尋引擎", body := "爬蟲下載網頁，索引器建立倒排索引。" },
  { id := "e", title := "Notes", body := "lean lean lean lean lean lean lean lean lean lean lean lean lean lean lean lean lean lean lean lean" , tags := #["misc"] }
]

def testIndex : TestM Unit := do
  let ix := Index.build sampleDocs
  checkEq "numDocs" ix.numDocs 5
  checkEq "df lean" (ix.docFreq "lean") 3
  checkEq "df missing" (ix.docFreq "python") 0
  let ids (q : String) (n := 10) := (ix.search q n).map fun h => ix.docs[h.doc]!.id
  checkEq "no match" (ids "python") #[]
  checkEq "single" (ids "tomato") #["b"]
  -- 標題命中加權：a 的標題有 theorem
  checkEq "title boost" ((ids "theorem prover")[0]?) (some "a")
  -- 兩個詞都命中的排前面
  checkEq "both terms first" ((ids "search crawler")[0]?) (some "c")
  checkEq "limit" (ids "lean" 2).size 2
  checkEq "cjk" (ids "倒排索引") #["d"]
  checkEq "cjk partial" (ids "引擎") #["d"]
  -- 詞頻飽和：一直重複 lean 的文件不會無限加分
  let hs := ix.search "lean theorem"
  checkEq "saturation" ((hs[0]?).map fun h => ix.docs[h.doc]!.id) (some "a")
  -- 分數遞減
  check "sorted" ((List.range (hs.size - 1)).all fun i => hs[i]!.score ≥ hs[i+1]!.score)
  -- idf：少見的詞分數高
  check "idf" (ix.idf 1 > ix.idf 3)

def testSnippet : TestM Unit := do
  checkEq "snippet mark" (snippet "Lean is great" "lean") "【Lean】 is great"
  checkEq "snippet word boundary" (snippet "clean lean" "lean") "clean 【lean】"
  checkEq "snippet cjk" (snippet "爬蟲下載網頁" "下載") "爬蟲【下載】網頁"
  let long := String.join (List.replicate 50 "filler ") ++ "target word " ++ String.join (List.replicate 50 "filler ")
  let sn := snippet long "target" 60
  check "snippet window" (sn.startsWith "…" && sn.endsWith "…" && (sn.splitOn "【target】").length == 2) sn
  checkEq "snippet empty" (snippet "" "x") ""

def testFmt : TestM Unit := do
  checkEq "fmt" (fmtScore 1.23456) "1.235"
  checkEq "fmt pad" (fmtScore 2.05) "2.050"
  checkEq "fmt zero" (fmtScore 0) "0.000"

def main : IO UInt32 := do
  let ((), s) ← (do testTokenize; testDoc; testIndex; testSnippet; testFmt).run {}
  IO.println s!"passed {s.passed}, failed {s.failed}"
  return if s.failed == 0 then 0 else 1
