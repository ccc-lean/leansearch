import LeanSearch

open LeanSearch Lean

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

def checkEq [BEq α] [Repr α] (name : String) (got want : α) : TestM Unit :=
  check name (got == want) s!"got {reprStr got} want {reprStr want}"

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
  -- v1.1 掃描器的邊界
  checkEq "fullwidth mixed" (tokenize "Ｘｙｚ：ok ＡＢ測試") #["xyz", "ok", "ab", "測", "試", "測試"]
  checkEq "non-ascii word" (tokenize "Café naïve") #["café", "naïve"]
  checkEq "emoji splits" (tokenize "🎉ok🎉") #["🎉ok🎉"]
  checkEq "nul splits" (tokenize "a\u0000b") #["a", "b"]
  checkEq "cjk runs" (tokenize "中文 English 混合") #["中", "文", "中文", "english", "混", "合", "混合"]
  checkEq "kana hangul" (tokenize "テスト 한국") #["テ", "ス", "ト", "テス", "スト", "한", "국", "한국"]
  checkEq "word 64 kept" (tokenize (String.ofList (List.replicate 64 'b'))).size 1
  checkEq "word 65 dropped" (tokenize (String.ofList (List.replicate 65 'b'))).size 0
  checkEq "units" (wordUnits "Lean 4 定理 Nat.add") #["lean", "4", "定", "理", "nat", "add"]
  checkEq "units limit" (wordUnits "a b c d" 2) #["a", "b"]
  -- scanUnits 的位置和 wordUnits 一致
  for text in ["Lean 4 定理 proof LEAN lean", "ＬＥＡＮ lean Ｌｅａｎ", "x 定 y 定理"] do
    let units := wordUnits text
    let targets := #["lean", "定", "proof"]
    let want := (units.zipIdx.filterMap fun (u, i) => targets.idxOf? u |>.map (i, ·))
    let (hits, seen) := scanUnits text targets
    checkEq s!"scan hits {text}" hits want
    checkEq s!"scan seen {text}" seen units.size
  checkEq "scan limit" (scanUnits "lean a lean b lean" #["lean"] 3) (#[(0, 0), (2, 0)], 3)

def testDoc : TestM Unit := do
  let (docs, errs) := parseJsonl "# comment\n{\"id\":\"1\",\"title\":\"T\",\"tags\":[\"x\"],\"meta\":{\"stars\":3}}\n\n{\"url\":\"http://u\"}\nnot json\n{\"title\":\"no id\"}\n"
  checkEq "jsonl docs" docs.size 2
  checkEq "jsonl errs" errs.size 2
  checkEq "id from url" docs[1]!.id "http://u"
  checkEq "tags" docs[0]!.tags #["x"]
  checkEq "meta" (docs[0]!.extra.getObjValAs? Nat "stars" |>.toOption) (some 3)

/-- 快速 JSON 解析器：結果（或失敗）要和 `Json.parse` 一樣。 -/
def testFastJson : TestM Unit := do
  let cases := [
    "{\"id\":\"a\",\"meta\":{\"x\":1.50,\"y\":-0,\"z\":1e3,\"w\":[true,false,null],\"v\":-12.034}}",
    "{\"t\":\"\\u4e2d\\u6587 \\ud83d\\ude00 \\ud800 x \\udc00\",\"b\":\"tab\\tnl\\nq\\\"bs\\\\sl\\/ \\b\\f\\r\"}",
    "{\"a\":1,\"a\":2}", "{\"id\":\"d\"} trailing", "{\"n\":01}", "{\"n\":1.}", "{\"n\":-}", "{\"n\":1.5e-2}",
    "{\"g\":\"ctrl\traw\"}", " { \"id\" : \"h\" , \"tags\" : [ \"x\" , \"y\" ] } \n",
    "{\"deep\":[[[[[[{\"a\":[]}]]]]]],\"e\":{}}", "{\"big\":123456789012345678901234567890,\"neg\":-0.000}",
    "{\"t\":\"\\u0000\\u001f\\u007f\\u00e9\"}", "[1,2]", "\"str\"", "{\"x\":\"\\uZZZZ\"}", "{\"x\":\"bad \\q\"}",
    "{\"t\":tru}", "{\"t\":true", "{", "", "  ", "nul", "{\"a\":[1,]}", "{\"a\":{,}}", "[1 2]", "{\"x\":\"\\u12\"}"]
  for c in cases do
    let want := (Json.parse c).map (·.compress) |>.toOption
    let got := (FastJson.parse c).map (·.compress) |>.toOption
    checkEq s!"fastjson {c.take 40}" got want
    checkEq s!"fastjson err {c.take 40}" (FastJson.parse c).toOption.isNone (Json.parse c).toOption.isNone
  -- 很深的巢狀交給慢速解析器
  let deep := String.join (List.replicate 600 "[") ++ String.join (List.replicate 600 "]")
  checkEq "fastjson deep" ((FastJson.parse deep).map (·.compress) |>.toOption) ((Json.parse deep).map (·.compress) |>.toOption)
  -- 輸出和 compress 一樣
  let ttl := "標題\n\r\t\x01"
  let bdy := "b\\ody é"
  let d : Doc := { id := "i\"d", url := "u", title := ttl, body := bdy, tags := #["a", "\"b\""], extra := Json.mkObj [("k", (1 : Nat)), ("s", "v")] }
  checkEq "toLine" d.toLine d.toJson.compress
  checkEq "toLine empty" ({ id := "x" } : Doc).toLine ({ id := "x" } : Doc).toJson.compress
  checkEq "pushStr" (String.fromUTF8! (FastJson.pushStr .empty "a\"b\\c\x00")) ((Json.str "a\"b\\c\x00").compress)
  checkEq "parseStr" (FastJson.parseStrBytes "  \"a\\nb\" ".toUTF8 0 9 |>.toOption) (some "a\nb")
  checkEq "parseStr bad" (FastJson.parseStrBytes "\"a".toUTF8 0 2 |>.toOption) none
  -- 壞掉的 UTF-8 只影響那一行
  let bad := ("{\"id\":\"ok\"}\n".toUTF8.push 0x7b |>.push 0xff |>.push 0x7d) ++ "\n{\"id\":\"ok2\"}\n".toUTF8
  let (ds, es) := parseJsonlBytes bad
  checkEq "bad utf8 docs" (ds.map (·.id)) #["ok", "ok2"]
  checkEq "bad utf8 errs" es.size 1
  check "bad utf8 lineno" (es[0]!.startsWith "第 2 行")
  -- 行尾 \r\n、前後空白
  let (ds, _) := parseJsonl "{\"id\":\"a\"}\r\n  {\"id\":\"b\"}  \n#x\n"
  checkEq "crlf" (ds.map (·.id)) #["a", "b"]
  checkEq "ids roundtrip" (parseIds (idsText #["a", "b\nc", "中"]) |>.toOption) (some #["a", "b\nc", "中"])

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
  check "idf" (idf 5 1 > idf 5 3)

def testSnippet : TestM Unit := do
  checkEq "snippet mark" (snippet "Lean is great" "lean") "【Lean】 is great"
  checkEq "snippet word boundary" (snippet "clean lean" "lean") "clean 【lean】"
  checkEq "snippet cjk" (snippet "爬蟲下載網頁" "下載") "爬蟲【下載】網頁"
  let long := String.join (List.replicate 50 "filler ") ++ "target word " ++ String.join (List.replicate 50 "filler ")
  let sn := snippet long "target" 60
  check "snippet window" (sn.startsWith "…" && sn.endsWith "…" && (sn.splitOn "【target】").length == 2) sn
  checkEq "snippet empty" (snippet "" "x") ""

def testPar : TestM Unit := do
  checkEq "par ranges" (Par.ranges 10 3) #[(0, 3), (3, 6), (6, 10)]
  checkEq "par ranges small" (Par.ranges 2 8) #[(0, 1), (1, 2)]
  checkEq "par ranges empty" (Par.ranges 0 4) #[(0, 0)]
  let xs := Array.range 1001
  checkEq "par map" (Par.map 4 xs (· * 3)) (xs.map (· * 3))
  checkEq "par map one" (Par.map 1 xs (· + 1)) (xs.map (· + 1))
  checkEq "par mapChunks" ((Par.mapChunks 4 1001 fun lo hi => hi - lo).foldl (· + ·) 0) 1001
  -- 平行解析 JSONL：結果、錯誤和行號都和依序解析一樣
  let mut lines : Array String := #[]
  for i in [0:3000] do
    if i % 997 == 5 then lines := lines.push "{broken"
    else if i % 501 == 7 then lines := lines.push "  "
    else if i % 777 == 9 then lines := lines.push "# comment"
    else lines := lines.push s!"\{\"id\":\"d{i}\",\"title\":\"文件 {i}\",\"body\":\"{"".pushn 'x' (i % 50)} 內文 {i}\"}"
  let content := ("\n".intercalate lines.toList ++ "\n{tail").toUTF8
  check "par jsonl big enough" (content.size ≥ 1 <<< 16)
  let (d1, e1) := parseJsonlBytes content 1
  let (d4, e4) := parseJsonlBytes content 4
  let (d7, e7) := parseJsonlBytes content 7
  checkEq "par jsonl docs" (d4.map (·.id)) (d1.map (·.id))
  checkEq "par jsonl docs 7" (d7.map (·.id)) (d1.map (·.id))
  checkEq "par jsonl errs" e4 e1
  checkEq "par jsonl errs 7" e7 e1
  checkEq "par jsonl err count" e1.size 5
  check "par jsonl last line no" (e1.back?.any (·.startsWith "第 3001 行"))
  checkEq "par jsonl empty" (parseJsonlBytes ByteArray.empty 4).1.size 0
  -- 平行建索引：postings 和依序建的一樣
  let ix1 := Index.build d1 1
  let ix4 := Index.build d1 4
  let sorted (ix : Index) := (ix.postings.toArray.qsort (fun a b => a.1 < b.1))
  checkEq "par build terms" ix4.postings.size ix1.postings.size
  check "par build postings" (sorted ix4 == sorted ix1)
  checkEq "par build docLen" ix4.docLen ix1.docLen
  check "par build stats" (ix4.stats.numDocs == ix1.stats.numDocs && ix4.stats.totalLen == ix1.stats.totalLen)
  let seq := d1.foldl Index.add {}
  check "par build = add" (sorted seq == sorted ix4 && seq.docLen == ix4.docLen)
  -- 摘要模式只走前面的字
  let long := String.ofList (List.replicate 299 '字') ++ "ab"
  checkEq "summary cut" (BodyMode.summary.apply { id := "x", body := long }).body
    (String.ofList ((long.toList).take summaryChars) ++ "…")
  let exact := String.ofList (List.replicate summaryChars 'é')
  checkEq "summary exact" (BodyMode.summary.apply { id := "x", body := exact }).body exact
  checkEq "summary empty" (BodyMode.summary.apply { id := "x", body := "" }).body ""

/-- 兩個目錄裡的檔案（含子目錄）逐位元組相同。 -/
partial def sameTree (a b : System.FilePath) : IO Bool := do
  let names (d : System.FilePath) := do
    return ((← d.readDir).map (·.fileName)).qsort (· < ·)
  let na ← names a
  if na != (← names b) then return false
  for n in na do
    if ← (a / n).isDir then
      unless ← sameTree (a / n) (b / n) do return false
    else if (← IO.FS.readBinFile (a / n)) != (← IO.FS.readBinFile (b / n)) then
      return false
  return true

def testStream : TestM Unit := do
  -- 編好的 postings 一筆一筆接、或兩段接起來，都和一次編碼一樣
  let ps : Array Posting := #[⟨3, 0, 0, 2⟩, ⟨7, 1, 0, 0⟩, ⟨8, 0, 2, 5⟩, ⟨200, 0, 0, 1⟩, ⟨100000, 3, 1, 4⟩]
  let push (b : TermBuf) (p : Posting) := b.push p.doc p.counts
  let whole := ps.foldl push {}
  checkEq "termbuf push" whole.bytes.toList (encodePostings ps).toList
  checkEq "termbuf df" whole.df ps.size
  for k in [0:ps.size + 1] do
    let a := (ps.extract 0 k).foldl push {}
    let b := (ps.extract k ps.size).foldl push {}
    checkEq s!"termbuf append {k}" (a.append b).bytes.toList whole.bytes.toList
  -- 小塊讀檔：文件、錯誤行號和一次讀完一樣
  let base ← IO.FS.createTempDir
  let mut lines : Array String := #[]
  for i in [0:600] do
    if i % 97 == 5 then lines := lines.push "{broken"
    else if i % 51 == 7 then lines := lines.push ""
    else
      -- 有重複的 id（後面的為準）
      let id := if i % 10 == 3 then s!"d{i - 1}" else s!"d{i}"
      let tags := if i % 3 == 0 then "\"tags\":[\"lean\"]," else ""
      lines := lines.push s!"\{\"id\":\"{id}\",{tags}\"title\":\"文件 {i} 標題\",\"body\":\"{"".pushn 'x' (i % 40)} 內文 證明 定理 {i % 17}\"}"
  let content := "\n".intercalate lines.toList ++ "\n{tail"
  let f1 := base / "a.jsonl"
  IO.FS.writeFile f1 content
  let f2 := base / "b.jsonl"
  IO.FS.writeFile f2 "{\"id\":\"d1\",\"title\":\"換掉 d1\"}\n{\"id\":\"z\",\"title\":\"最後\"}"
  let (want, wantErrs) := parseJsonlBytes content.toUTF8
  for bs in [1, 7, 100, 4096, 1 <<< 20] do
    let (docs, errs, _) ← foldJsonlBlocks f1 (#[], #[], 0) (blockSize := bs)
      fun (ds, es, n) b hi => do
        let (d, e, k) := parseJsonlBlock b hi 3
        return (ds ++ d, es ++ e.map (fun (l, m) => s!"第 {n + l} 行：{m}"), n + k)
    checkEq s!"blocks docs {bs}" (docs.map (·.id)) (want.map (·.id))
    checkEq s!"blocks errs {bs}" errs wantErrs
  -- 串流建索引和先載入再建的索引逐位元組相同（去重、過濾、內文模式、多核心）
  let all := (← readJsonl f1).1 ++ (← readJsonl f2).1
  let accept (d : Doc) := d.tags.contains "lean" || d.id == "z"
  for (body, jobs, bs, flt) in [(BodyMode.full, 1, 1 <<< 20, false), (.summary, 4, 300, false),
      (.none, 3, 1000, true), (.full, 2, 64, true)] do
    let scan ← scanJsonl #[f1.toString, f2.toString] (if flt then accept else fun _ => true) jobs bs
    let docs := (dedupById all).filter fun d => !flt || accept d
    checkEq s!"scan kept {flt}" scan.kept docs.size
    checkEq s!"scan unique" scan.unique (dedupById all).size
    let a := base / s!"mem-{jobs}"
    let b := base / s!"stream-{jobs}"
    let _ ← createIndex (Index.build docs) a (some 3) (some 50) body
    let _ ← createIndexWith b (writeSegmentStream #[f1.toString, f2.toString] scan.keep · (some 3) (some 50)
      body jobs bs)
    check s!"stream = mem {jobs} {bs}" (← sameTree a b)
  IO.FS.removeDirAll base

def testRankHelpers : TestM Unit := do
  let ps : Array Posting := #[⟨2, 0, 0, 1⟩, ⟨5, 1, 0, 2⟩, ⟨9, 0, 0, 3⟩]
  checkEq "slots" (postingSlots ps) #[0, 0, 1, 0, 0, 2, 0, 0, 0, 3]
  checkEq "slots empty" (postingSlots #[]) #[]
  checkEq "kth" (kthLargest ⟨#[3.0, 1.0, 4.0, 1.0, 5.0, 9.0, 2.0, 6.0]⟩ 2) 5.0
  checkEq "kth ties" (kthLargest ⟨#[1.0, 1.0, 1.0, 1.0]⟩ 3) 1.0
  let cmp := fun (a b : Nat × Float) => a.2 > b.2 || (a.2 == b.2 && a.1 < b.1)
  let mut seed := 7
  let mut ok := true
  for n in [0, 1, 5, 40, 300] do
    let mut xs : Array (Nat × Float) := #[]
    for i in [0:n] do
      seed := (seed * 1103515245 + 12345) % 2147483648
      xs := xs.push (i, ((seed / 65536) % 9).toFloat)
    let ys := xs.reverse
    for k in [0, 1, 3, 10, 64, 500] do
      if topScored ys k != (ys.qsort cmp).extract 0 k then ok := false
  check "topScored = sort prefix" ok

def testColumns : TestM Unit := do
  let rt (j : Json) : Option Json :=
    match decodeCell { data := encodeCell j } with
    | some (.val v, r) => if r.atEnd then some v else none
    | _ => none
  for j in [Json.str "MIT", Json.str "", Json.num ⟨-123, 2⟩, Json.num ⟨7, 0⟩, Json.num ⟨0, 0⟩,
      Json.bool true, Json.bool false, Json.arr #[Json.str "a", Json.num ⟨5, 0⟩, Json.bool true], Json.arr #[],
      Json.str "定理證明"] do
    checkEq s!"cell roundtrip {j.compress}" ((rt j).map (·.compress)) (some j.compress)
  let isUnknown (j : Json) := match decodeCell { data := encodeCell j } with
    | some (.unknown, _) => true
    | _ => false
  check "cell long str" (isUnknown (Json.str ("".pushn 'x' 65)))
  check "cell 64 str" !(isUnknown (Json.str ("".pushn 'x' 64)))
  check "cell obj" (isUnknown (Json.mkObj [("a", (1 : Nat))]))
  check "cell nested arr" (isUnknown (Json.arr #[Json.arr #[]]))
  check "cell big arr" (isUnknown (Json.arr ((Array.range 33).map fun i => Json.num ⟨Int.ofNat i, 0⟩)))
  check "cell null in arr" (isUnknown (Json.arr #[Json.null]))
  -- 欄位寫出再讀回
  let base ← IO.FS.createTempDir
  let docs : Array Doc := #[
    { id := "a", url := "https://a.org", extra := Json.mkObj [("stars", (5 : Nat)), ("k", "x")] },
    { id := "b", extra := Json.mkObj [("stars", Json.null)] },
    { id := "c", url := "https://c.org", extra := Json.mkObj [("k", Json.mkObj [])] }]
  let w := docs.foldl (fun w d => w.add (docCells d)) ({} : ColWriter)
  w.finish base
  let showCol (c : Option (Array MetaCell)) : Option (List String) := c.map fun a => a.toList.map fun
    | .missing => "-"
    | .unknown => "?"
    | .val j => j.compress
  checkEq "col stars" (showCol (← readColumn base 3 (some "stars"))) (some ["5", "-", "-"])
  checkEq "col k" (showCol (← readColumn base 3 (some "k"))) (some ["\"x\"", "-", "?"])
  checkEq "col url" (showCol (← readColumn base 3 none)) (some ["\"https://a.org\"", "-", "\"https://c.org\""])
  checkEq "col absent key" (showCol (← readColumn base 3 (some "nope"))) (some ["-", "-", "-"])
  checkEq "col no dir" (showCol (← readColumn (base / "x") 3 (some "k"))) none
  let r ← (readColumn base 4 (some "stars")).toBaseIO
  check "col count mismatch" (match r with | .error _ => true | .ok _ => false)
  IO.FS.removeDirAll base

def testFmt : TestM Unit := do
  checkEq "fmt" (fmtScore 1.23456) "1.235"
  checkEq "fmt pad" (fmtScore 2.05) "2.050"
  checkEq "fmt zero" (fmtScore 0) "0.000"

def testBinary : TestM Unit := do
  let nums := #[0, 1, 127, 128, 300, 16383, 16384, 2^32, 2^60]
  let b := nums.foldl (·.pushVarint ·) ByteArray.empty
  let mut r : Reader := { data := b }
  let mut got := #[]
  for _ in nums do
    match r.varint with
    | some (n, r') => got := got.push n; r := r'
    | none => pure ()
  checkEq "varint roundtrip" got nums
  check "varint end" r.atEnd
  check "varint truncated" ((Reader.varint { data := ByteArray.mk #[0x80] }).isNone)
  let sb := (ByteArray.empty.pushStr "搜尋 lean").pushStr ""
  let rs : Reader := { data := sb }
  checkEq "str" ((rs.str).map (·.1)) (some "搜尋 lean")
  checkEq "str empty" ((rs.str >>= fun (_, r2) => r2.str).map (·.1)) (some "")
  checkEq "fnv1a" (fnv1a "a") 0xe40c292c
  let ps : Array Posting := #[⟨0, 0, 0, 1⟩, ⟨5, 2, 0, 3⟩, ⟨6, 0, 1, 0⟩, ⟨1000, 0, 0, 7⟩]
  checkEq "postings roundtrip" (decodePostings (encodePostings ps) ps.size) (some ps)
  let big : Array Posting := (Array.range 300).map fun i => ⟨i * 997, i % 3, i % 2, i * 1000⟩
  checkEq "postings roundtrip big" (decodePostings (encodePostings big) big.size) (some big)
  checkEq "postings wrong df" (decodePostings (encodePostings ps) 3) none
  checkEq "postings truncated" (decodePostings ((encodePostings ps).extract 0 5) ps.size) none
  checkEq "postings empty" (decodePostings .empty 0) (some #[])
  check "varint inline long" ((Reader.varint { data := ByteArray.empty.pushVarint 300000 }).map (·.1) == some 300000)
  let sk := (ByteArray.empty.pushStr "b").pushStr "搜"
  checkEq "cmpStr" ((Reader.cmpStr { data := sk } "a".toUTF8).map (·.1)) (some .gt)
  checkEq "cmpStr eq" ((Reader.cmpStr { data := sk } "b".toUTF8).map (·.1)) (some .eq)
  checkEq "cmpStr prefix" ((Reader.cmpStr { data := sk } "bb".toUTF8).map (·.1)) (some .lt)
  checkEq "cmpStr utf8" (((Reader.cmpStr { data := sk } "b".toUTF8).bind fun (_, r) => r.cmpStr "z".toUTF8).map (·.1)) (some .gt)
  let shard := encodeShard #[("alpha", #[ps[0]!]), ("beta", ps), ("gamma", #[ps[3]!])]
  checkEq "shard hit" (lookupShard shard "beta" |>.toOption) (some ps)
  checkEq "shard miss middle" (lookupShard shard "bb" |>.toOption) (some #[])
  checkEq "shard miss end" (lookupShard shard "zzz" |>.toOption) (some #[])
  checkEq "shard list" ((listShard shard).toOption.map (·.map (·.1))) (some #["alpha", "beta", "gamma"])
  check "shard bad" (lookupShard (ByteArray.mk #[1, 2, 3]) "x" |>.toBool |> not)

def testReadAt : TestM Unit := do
  unless ReadAt.supported do return
  let base ← IO.FS.createTempDir
  let f := base / "a.bin"
  IO.FS.writeFile f "hello\nworld\n"
  checkEq "readAt middle" (String.fromUTF8! (← ReadAt.read f 6 (some 5))) "world"
  checkEq "readAt to end" (String.fromUTF8! (← ReadAt.read f 6 none)) "world\n"
  checkEq "readAt short" (String.fromUTF8! (← ReadAt.read f 10 (some 100))) "d\n"
  checkEq "readAt past end" (← ReadAt.read f 100 none).size 0
  checkEq "readAt empty" (← ReadAt.read f 0 (some 0)).size 0
  let missing ← (ReadAt.read (base / "nope") 0 none *> pure false).catchExceptions fun _ => pure true
  check "readAt missing file throws" missing
  IO.FS.removeDirAll base

def testStore : TestM Unit := do
  let base ← IO.FS.createTempDir
  let dir := base / "ix"
  let ix := Index.build sampleDocs
  let info ← writeIndex ix dir (some 3) (some 2)
  checkEq "store numDocs" info.numDocs 5
  let dix ← DiskIndex.openDir dir
  checkEq "store docLen" dix.docLen ix.docLen
  for q in ["lean", "theorem prover", "搜尋", "倒排索引", "search crawler lean", "python", "tomato egg"] do
    let a := (ix.search q).map fun h => (h.doc, fmtScore h.score)
    let b := (← dix.search q).map fun h => (h.doc, fmtScore h.score)
    checkEq s!"store same results {q}" b a
  for t in ["lean", "搜尋", "nope"] do
    checkEq s!"store postings {t}" (← dix.postings t) (ix.postings.getD t #[])
  let docs ← dix.getDocs #[4, 0, 3]
  checkEq "store getDocs" (docs.map (·.id)) #["e", "a", "d"]
  checkEq "store doc body" docs[2]!.body sampleDocs[3]!.body
  checkEq "store doc tags" docs[0]!.tags #["misc"]
  -- v1.0：內文分開存
  check "store body.off" (← (dir / "body.off").pathExists)
  let light ← dix.getDocs #[4, 0, 3] false
  checkEq "store light ids" (light.map (·.id)) #["e", "a", "d"]
  check "store light no body" (light.all (·.body.isEmpty))
  checkEq "store light title" light[2]!.title sampleDocs[3]!.title
  -- 舊格式（內文在文件塊裡、沒有位置檔）照樣能讀
  let all ← dix.getDocs (Array.range 5)
  IO.FS.removeDirAll (dir / "body")
  for f in ["body.off", "docs.off"] do IO.FS.removeFile (dir / f)
  for c in [0:3] do
    let part := all.extract (c * 2) (c * 2 + 2)
    unless part.isEmpty do
      IO.FS.writeFile (chunkPath dir c) ("\n".intercalate (part.map (·.toJson.compress)).toList ++ "\n")
  let old ← DiskIndex.openDir dir
  let od ← old.getDocs #[4, 0, 3] false
  checkEq "store old format body" od[2]!.body sampleDocs[3]!.body
  checkEq "store old format ids" (od.map (·.id)) #["e", "a", "d"]
  checkEq "store countPostings" (← dix.countPostings) (ix.postings.fold (fun acc _ ps => acc + ps.size) 0)
  -- 重寫成較少分片，舊檔要清掉
  let _ ← writeIndex (Index.build (sampleDocs.extract 0 2)) dir (some 1) (some 256)
  let dix ← DiskIndex.openDir dir
  checkEq "store rewrite" dix.numDocs 2
  checkEq "store rewrite shards" (← (dir / "terms").readDir).size 1
  -- 非索引的非空目錄不寫
  let other := base / "other"
  IO.FS.createDirAll other
  IO.FS.writeFile (other / "keep.txt") "x"
  let r ← (writeIndex ix other).toBaseIO
  check "store refuse" (match r with | .error _ => true | .ok _ => false)
  check "store kept" (← (other / "keep.txt").pathExists)
  -- 內文存放模式：搜尋結果相同，只有存下來的內文不同
  let longDocs := sampleDocs.push { id := "long", title := "Long", body := String.join (List.replicate 100 "lean words ") }
  let lix := Index.build longDocs
  for m in [BodyMode.full, .summary, .none] do
    let d := base / s!"body-{m.toString}"
    let _ ← writeIndex lix d none (some 256) m
    let dix ← DiskIndex.openDir d
    checkEq s!"body mode saved {m.toString}" dix.info.body m
    let a := (lix.search "lean").map (·.doc)
    let b := (← dix.search "lean").map (·.doc)
    checkEq s!"body mode same results {m.toString}" b a
    let doc ← dix.getDoc 5
    checkEq s!"body mode title {m.toString}" doc.title "Long"
    let want := match m with
      | .full => 1100 | .summary => summaryChars + 1 | .none => 0
    checkEq s!"body mode length {m.toString}" doc.body.length want
  IO.FS.removeDirAll base

def testDedup : TestM Unit := do
  let ds : Array Doc := #[{ id := "a", title := "1" }, { id := "b" }, { id := "a", title := "2" }]
  checkEq "dedup" ((dedupById ds).map (·.title)) #["", "2"]

def testUrl : TestM Unit := do
  let n (s : String) := Url.normalize? s
  checkEq "url basic" (n "HTTP://Example.COM") (some "http://example.com/")
  checkEq "url default port" (n "https://a.org:443/x") (some "https://a.org/x")
  checkEq "url keep port" (n "http://a.org:8080/x?y=1#z") (some "http://a.org:8080/x?y=1")
  checkEq "url dots" (n "http://a.org/a/b/../c/./d") (some "http://a.org/a/c/d")
  checkEq "url dots dir" (n "http://a.org/a/b/..") (some "http://a.org/a/")
  checkEq "url userinfo" (n "http://u:p@a.org/") (some "http://a.org/")
  checkEq "url mailto" (n "mailto:a@b.c") none
  checkEq "url js" (n "javascript:void(0)") none
  checkEq "url relative not absolute" (n "/x") none
  checkEq "url bad port" (n "http://a.org:xx/") none
  checkEq "url file" (n "file:///tmp/a.html") (some "file:///tmp/a.html")
  let some base := Url.parse? "https://a.org/docs/guide/intro.html?x=1" | check "url base" false
  let r (s : String) := (base.resolve s).map Url.toString
  checkEq "resolve abs" (r "http://b.org/z") (some "http://b.org/z")
  checkEq "resolve proto-rel" (r "//c.org/q") (some "https://c.org/q")
  checkEq "resolve root" (r "/top") (some "https://a.org/top")
  checkEq "resolve sibling" (r "next.html") (some "https://a.org/docs/guide/next.html")
  checkEq "resolve parent" (r "../api/x.html#sec") (some "https://a.org/docs/api/x.html")
  checkEq "resolve query" (r "?page=2") (some "https://a.org/docs/guide/intro.html?page=2")
  checkEq "resolve frag" (r "#top") (some "https://a.org/docs/guide/intro.html?x=1")
  checkEq "resolve mailto" (r "mailto:x@y.z") none

def sampleHtml : String := "<!DOCTYPE html>
<html lang=\"zh-Hant\"><head>
<meta charset=utf-8>
<title>Lean &amp; 搜尋</title>
<meta name=\"description\" content=\"A &quot;test&quot; page\">
<link rel=canonical href=\"/canon\">
<style>body { color: red }</style>
<script>var x = '<a href=\"/nope\">no</a>';</script>
</head>
<body>
<!-- a comment <a href=\"/hidden\">x</a> -->
<h1>Hello&nbsp;World</h1>
<p>First   paragraph with <a href=\"page2.html\">a link</a>.</p>
<p>Second &#20013;&#x6587; para <A HREF='/abs' rel=\"nofollow\">Abs</A> 3 &lt; 4</p>
<ul><li>one</li><li>two</li></ul>
<a href=\"mailto:x@y.z\">mail</a>
<noscript><p>enable js</p></noscript>
</body></html>"

def testHtml : TestM Unit := do
  checkEq "entities" (decodeEntities "a &amp; b &lt;c&gt; &#65;&#x42; &unknown; & x") "a & b <c> AB &unknown; & x"
  let p := parseHtml sampleHtml (Url.parse? "https://site.org/dir/index.html")
  checkEq "html title" p.title "Lean & 搜尋"
  checkEq "html desc" p.description "A \"test\" page"
  checkEq "html lang" p.lang "zh-Hant"
  checkEq "html canonical" p.canonical (some "https://site.org/canon")
  checkEq "html links" (p.links.map (·.url)) #["https://site.org/dir/page2.html", "https://site.org/abs"]
  checkEq "html link text" (p.links.map (·.text)) #["a link", "Abs"]
  checkEq "html nofollow" (p.links.map (·.nofollow)) #[false, true]
  checkEq "html text" p.text "Hello World\n\nFirst paragraph with a link.\n\nSecond 中文 para Abs 3 < 4\n\none\n\ntwo\n\nmail"
  check "html no script" ((p.text.splitOn "var x").length == 1)
  check "html no style" ((p.text.splitOn "color").length == 1)
  let robots := parseHtml "<meta name=robots content=\"NOINDEX, follow\"><p>x"
  check "robots noindex" (robots.noindex && !robots.nofollow)
  let none_ := parseHtml "<meta name=\"robots\" content=\"none\">"
  check "robots none" (none_.noindex && none_.nofollow)
  -- 壞掉的 HTML 不會出錯
  let bad := parseHtml "<p>unclosed <a href=x>link <b>bold <i>x < y and <3"
  check "html bad" (bad.text.length > 0)
  checkEq "html bad link" (bad.links.size) 0  -- 沒有 base，相對網址不收

def testFetch : TestM Unit := do
  checkEq "utf8 ok" (decodeUtf8Lossy "中文".toUTF8) "中文"
  checkEq "utf8 lossy" (decodeUtf8Lossy (ByteArray.mk #[0x61, 0xFF, 0xE4, 0xB8, 0xAD, 0x62])) "a\uFFFD中b"
  let hs := parseHeaders "HTTP/1.1 301 Moved\r\nLocation: /x\r\n\r\nHTTP/2 200\r\nContent-Type: text/html\r\nETag: \"abc\"\r\nX-A: b:c\r\n"
  checkEq "headers last block" hs #[("content-type", "text/html"), ("etag", "\"abc\""), ("x-a", "b:c")]
  let f := mapFetcher [("https://s.org/", "text/html", sampleHtml), ("https://s.org/r.md", "text/markdown", "# Title here\nbody")]
  let r ← f "https://s.org/" #[]
  check "map fetch ok" r.ok
  let some page := responseToPage r | check "page" false
  checkEq "page title" page.doc.title "Lean & 搜尋"
  checkEq "page id" page.doc.id "https://s.org/"
  check "page body has desc" (page.doc.body.startsWith "A \"test\" page")
  checkEq "page links" page.links.size 2
  let some md := responseToPage (← f "https://s.org/r.md" #[]) | check "md" false
  checkEq "md title" md.doc.title "Title here"
  let r404 ← f "https://s.org/missing" #[]
  checkEq "map 404" r404.status 404
  check "binary skipped" (responseToPage { url := "x", status := 200, contentType := "image/png" }).isNone

def testGlob : TestM Unit := do
  check "glob exact" (globMatch "abc" "abc")
  check "glob star" (globMatch "https://github.com/*" "https://github.com/a/b")
  check "glob star empty" (globMatch "a*b" "ab")
  check "glob q" (globMatch "a?c" "abc" && !globMatch "a?c" "ac")
  check "glob suffix" (globMatch "*.pdf" "http://x/y.pdf" && !globMatch "*.pdf" "http://x/y.pdf?z")
  check "glob no" (!globMatch "abc" "abcd" && !globMatch "*/private/*" "http://x/public/y")
  check "glob multi" (globMatch "*a*b*c*" "xxaxxbxxcxx" && !globMatch "*a*b*c*" "xxcxxbxxa")
  check "glob any" (globAny #["x", "*.org"] "a.org" && !globAny #[] "a")

def robotsTxt : String := "# comment
User-agent: *
Disallow: /private/
Disallow: /tmp
Allow: /private/public-ok
Crawl-delay: 2

User-agent: LeanSearch
User-agent: other
Disallow: /only-for-us
Disallow: /*.json$
Allow: /

User-agent: badbot
Disallow: /
"

def testRobots : TestM Unit := do
  let star := Robots.parse robotsTxt "somebot"
  check "robots star disallow" (!star.allowed "/private/x")
  check "robots star allow longer" (star.allowed "/private/public-ok/y")
  check "robots star prefix" (!star.allowed "/tmpfile")
  check "robots star other" (star.allowed "/docs")
  checkEq "robots delay" star.crawlDelaySec (some 2)
  let us := Robots.parse robotsTxt "leansearch/0.4"
  check "robots specific group" (us.allowed "/private/x" && !us.allowed "/only-for-us/1")
  check "robots dollar" (!us.allowed "/a/b.json" && us.allowed "/a/b.json?x=1")
  checkEq "robots specific no delay" us.crawlDelaySec none
  let bad := Robots.parse robotsTxt "badbot"
  check "robots all" (!bad.allowed "/" && !bad.allowed "/x")
  check "robots empty" ((Robots.parse "" "x").allowed "/anything")
  check "robots empty disallow" ((Robots.parse "User-agent: *\nDisallow:\n" "x").allowed "/a")
  check "robots denyAll" (!Robots.denyAll.allowed "/")
  check "robots wildcard mid" (!(Robots.parse "User-agent: *\nDisallow: /*/edit\n" "x").allowed "/page/edit")

def page (title : String) (links : List String) (extra : String := "") : String :=
  "<html><head><title>" ++ title ++ "</title>" ++ extra ++ "</head><body><p>" ++ title ++ " body</p>" ++
  String.join (links.map fun l => "<a href=\"" ++ l ++ "\">x</a> ") ++ "</body></html>"

def fakeSite : List (String × String × String) := [
  ("https://s.org/robots.txt", "text/plain", "User-agent: *\nDisallow: /blocked\n"),
  ("https://s.org/", "text/html", page "Home" ["/a", "/b", "/blocked/x", "https://other.org/", "/a#frag", "mailto:x@y.z", "/skip.pdf"]),
  ("https://s.org/a", "text/html", page "A" ["/c", "/"]),
  ("https://s.org/b", "text/html", page "B" ["/hidden"] "<meta name=robots content=nofollow>"),
  ("https://s.org/c", "text/html", page "C" ["/d"]),
  ("https://s.org/d", "text/html", page "D" []),
  ("https://s.org/hidden", "text/html", page "Hidden" []),
  ("https://s.org/blocked/x", "text/html", page "Blocked" []),
  ("https://other.org/", "text/html", page "Other" [])]

/-- 用假網站和假時鐘跑爬蟲，回傳收錄的文件標題、抓過的網址、總共等待的毫秒數、最後狀態。 -/
def runFakeCrawl (cfg : CrawlConfig) (st : Option CrawlState := none) :
    IO (Array String × Array String × Nat × CrawlState) := do
  let docs ← IO.mkRef (#[] : Array String)
  let fetched ← IO.mkRef (#[] : Array String)
  let clock ← IO.mkRef 0
  let slept ← IO.mkRef 0
  let base := mapFetcher fakeSite
  let env : CrawlEnv := {
    fetch := fun u hs => do fetched.modify (·.push u); clock.modify (· + 10); base u hs
    emit := fun d => docs.modify (·.push d.title)
    sleepMs := fun ms => do slept.modify (· + ms); clock.modify (· + ms)
    nowMs := clock.get }
  let fin ← crawl cfg env (st.getD (CrawlState.init cfg))
  return (← docs.get, ← fetched.get, ← slept.get, fin)

def testCrawler : TestM Unit := do
  let cfg : CrawlConfig := { seeds := #["https://s.org/"], excludeUrls := #["*.pdf"], delayMs := 0, maxDepth := 5 }
  let (docs, fetched, _, st) ← runFakeCrawl cfg
  checkEq "crawl docs" docs #["Home", "A", "B", "C", "D"]
  check "crawl robots fetched once" ((fetched.filter (·.endsWith "robots.txt")).size == 1)
  check "crawl robots respected" (!fetched.contains "https://s.org/blocked/x")
  check "crawl host limited" (!fetched.contains "https://other.org/")
  check "crawl exclude" (!fetched.any (·.endsWith ".pdf"))
  check "crawl nofollow" (!fetched.contains "https://s.org/hidden")
  checkEq "crawl fetched count" st.fetched 5
  checkEq "crawl emitted" st.emitted 5
  -- 深度上限
  let (docs, _, _, _) ← runFakeCrawl { cfg with maxDepth := 1 }
  checkEq "crawl depth" docs #["Home", "A", "B"]
  -- 頁數上限
  let (docs, _, _, st2) ← runFakeCrawl { cfg with maxPages := 2 }
  checkEq "crawl maxPages" docs #["Home", "A"]
  -- 接續：從存檔狀態繼續，不重抓
  let saved ← IO.ofExcept (CrawlState.fromJson? st2.toJson)
  let (docs, fetched, _, _) ← runFakeCrawl cfg (some saved)
  checkEq "crawl resume docs" docs #["B", "C", "D"]
  check "crawl resume no refetch" (!fetched.contains "https://s.org/")
  -- 允許其他主機
  let (docs, _, _, _) ← runFakeCrawl { cfg with allowHosts := #["*.org", "s.org"], maxDepth := 1 }
  check "crawl allowHosts" (docs.contains "Other")
  -- 不遵守 robots.txt 時會抓被擋的頁面
  let (docs, _, _, _) ← runFakeCrawl { cfg with respectRobots := false }
  check "crawl ignore robots" (docs.contains "Blocked")
  -- 禮貌延遲：同主機 robots + 5 頁 = 6 次請求，從上一個請求結束起算要隔 100ms，共等 5 次
  let (_, _, slept, _) ← runFakeCrawl { cfg with delayMs := 100 }
  checkEq "crawl politeness" slept (5 * 100)
  -- include
  let (docs, _, _, _) ← runFakeCrawl { cfg with includeUrls := #["https://s.org/", "https://s.org/a"] }
  checkEq "crawl include" docs #["Home", "A"]

def testCrawlConfig : TestM Unit := do
  let j := Json.parse "{\"seeds\":[\"https://x.org/\"],\"include\":[\"https://x.org/*\"],\"maxPages\":7}" |>.toOption.get!
  match CrawlConfig.fromJson? j with
  | .ok c =>
    checkEq "config seeds" c.seeds #["https://x.org/"]
    checkEq "config include" c.includeUrls #["https://x.org/*"]
    checkEq "config maxPages" c.maxPages 7
    checkEq "config default delay" c.delayMs 1000
    checkEq "config hosts" c.hostPatterns #["x.org"]
  | .error e => check "config parse" false e
  let bad (s : String) := (Json.parse s >>= CrawlConfig.fromJson?).toBool == false
  check "config no seeds" (bad "{}")
  check "config bad seed" (bad "{\"seeds\":[\"notaurl\"]}")
  check "config bad type" (bad "{\"seeds\":[\"https://x.org/\"],\"maxPages\":\"many\"}")

/-- 用 curl 爬本機的假網站（file://），確認整條路徑可以跑。 -/
def testFixtureCrawl : TestM Unit := do
  let cwd ← IO.currentDir
  let seed := s!"file://{cwd}/tests/fixtures/site/index.html"
  let cfg : CrawlConfig := { seeds := #[seed], excludeUrls := #["*/private/*"], maxDepth := 2, delayMs := 0 }
  let docs ← IO.mkRef (#[] : Array Doc)
  let st ← crawl cfg { fetch := curlFetcher, emit := fun d => docs.modify (·.push d) } (CrawlState.init cfg)
  let titles := (← docs.get).map (·.title)
  checkEq "fixture titles" titles #["Fixture home", "Page A: Lean tactics", "Page B: 搜尋引擎", "Plain text notes", "Page C: depth two"]
  checkEq "fixture fetched" st.fetched 6
  let ix := Index.build (← docs.get)
  checkEq "fixture search" ((ix.search "tactics").map fun h => ix.docs[h.doc]!.title) #["Page A: Lean tactics"]

def testFilter : TestM Unit := do
  let parse (s : String) : DocFilter := (Json.parse s >>= DocFilter.fromConfigJson?).toOption.getD {}
  let d1 : Doc := {
    id := "1"
    url := "https://github.com/a/lean-x"
    title := "lean-x"
    body := "A Lean 4 library with a lakefile."
    tags := #["lean4"]
    extra := Json.mkObj [("stars", (12 : Nat)), ("language", "Lean"), ("lang", "en-US")] }
  let d2 : Doc := {
    id := "2"
    url := "https://github.com/b/coq-y"
    title := "coq-y"
    body := "A Coq library."
    extra := Json.mkObj [("stars", (3 : Nat)), ("language", "Coq")] }
  let d3 : Doc := {
    id := "3"
    url := "https://github.com/c/old/issues/1"
    title := "old"
    body := "Lean 3 project with leanpkg.toml"
    extra := Json.mkObj [("lang", "zh-TW")] }
  check "filter empty" ({} : DocFilter).isEmpty
  check "filter empty accepts" (({} : DocFilter).accepts d2)
  let f := parse "{\"mustContainAny\":[\"lean\",\"lake\"]}"
  check "filter any" (f.accepts d1 && !f.accepts d2 && f.accepts d3)
  let f := parse "{\"mustContainAll\":[\"lean\",\"library\"]}"
  check "filter all" (f.accepts d1 && !f.accepts d2 && !f.accepts d3)
  let f := parse "{\"mustNotContain\":[\"leanpkg.toml\"]}"
  check "filter not" (f.accepts d1 && !f.accepts d3)
  let f := parse "{\"minChars\":30}"
  check "filter min" (f.accepts d1 && !f.accepts d2)
  let f := parse "{\"maxChars\":30}"
  check "filter max" (!f.accepts d1 && f.accepts d2)
  let f := parse "{\"exclude\":[\"*/issues/*\"]}"
  check "filter url exclude" (f.accepts d1 && !f.accepts d3)
  let f := parse "{\"include\":[\"https://github.com/a/*\"]}"
  check "filter url include" (f.accepts d1 && !f.accepts d2)
  let f := parse "{\"languages\":[\"en\"]}"
  check "filter lang" (f.accepts d1 && f.accepts d2 && !f.accepts d3)
  let f := parse "{\"tagsAny\":[\"LEAN4\"]}"
  check "filter tags" (f.accepts d1 && !f.accepts d2)
  let f := parse "{\"meta\":{\"language\":\"Lean*\"}}"
  check "filter meta" (f.accepts d1 && !f.accepts d2 && !f.accepts d3)
  let f := parse "{\"metaMin\":{\"stars\":10}}"
  check "filter metaMin" (f.accepts d1 && !f.accepts d2 && !f.accepts d3)
  -- 包在爬蟲設定檔裡
  let f := parse "{\"seeds\":[\"https://x.org/\"],\"filter\":{\"metaMin\":{\"stars\":10}}}"
  check "filter from crawl config" (f.accepts d1 && !f.accepts d2)
  checkEq "filter reason" ((parse "{\"metaMin\":{\"stars\":10}}").check d2) (some "meta.stars = 3 小於 10")
  check "filter bad" ((Json.parse "{\"metaMin\":{\"stars\":\"x\"}}" >>= DocFilter.fromJson?).toBool == false)
  -- 中文詞
  let f := parse "{\"mustContainAny\":[\"搜尋引擎\"]}"
  check "filter cjk" (f.accepts { id := "z", body := "這是搜尋引擎的介紹" } && !f.accepts { id := "y", body := "搜尋與引用" })
  -- 爬蟲套用過濾條件：不收但連結照跟
  let cfg : CrawlConfig := {
    seeds := #["https://s.org/"]
    excludeUrls := #["*.pdf"]
    delayMs := 0
    filter := { mustContainAny := #["c", "d"] } }
  let (docs, fetched, _, _) ← runFakeCrawl cfg
  checkEq "crawl filter docs" docs #["C", "D"]
  check "crawl filter follows links" (fetched.contains "https://s.org/d")

def testTextLinks : TestM Unit := do
  let md := "See [docs](https://a.org/docs), <https://b.org/x>, and https://c.org/y. Also [rel](sub/page.md) and [same](https://a.org/docs)."
  let ls := (textLinks md (Url.parse? "https://raw.example/u/r/README.md")).map (·.url)
  checkEq "text links" ls #["https://a.org/docs", "https://b.org/x", "https://c.org/y", "https://raw.example/u/r/sub/page.md"]
  checkEq "text links none" (textLinks "no links here" none).size 0

/-! ## GitHub 轉接器（假的 API，不連網） -/

structure FakeRepo where
  full : String
  created : String
  stars : Nat
  fork : Bool := false
  archived : Bool := false

def fakeRepos : Array FakeRepo := #[
  { full := "a/one", created := "2020-01-01", stars := 50 },
  { full := "a/two", created := "2020-01-02", stars := 40 },
  { full := "b/three", created := "2020-01-03", stars := 30, fork := true },
  { full := "b/four", created := "2020-01-04", stars := 20 },
  { full := "c/five", created := "2020-01-05", stars := 10, archived := true },
  { full := "c/six", created := "2020-01-06", stars := 9 },
  { full := "d/seven", created := "2020-01-07", stars := 8 },
  { full := "d/eight", created := "2020-01-08", stars := 7 },
  { full := "e/nine", created := "2020-01-09", stars := 6 },
  { full := "e/ten", created := "2020-01-10", stars := 5 },
  { full := "f/eleven", created := "2020-01-11", stars := 4 },
  { full := "f/twelve", created := "2020-01-12", stars := 3 }]

def fakeRepoJson (r : FakeRepo) : Json :=
  Json.mkObj [("full_name", r.full), ("html_url", s!"https://github.com/{r.full}"),
    ("description", s!"desc of {r.full}"), ("topics", Json.arr #["lean4"]),
    ("stargazers_count", r.stars), ("forks_count", 1), ("language", "Lean"),
    ("default_branch", "main"), ("created_at", r.created ++ "T00:00:00Z"),
    ("pushed_at", "2024-01-01T00:00:00Z"), ("license", Json.mkObj [("spdx_id", "MIT")]),
    ("archived", r.archived), ("fork", r.fork)]

/-- 假的 GitHub：搜尋 API 依 `created:` 範圍過濾、每個查詢最多回 `cap` 筆；
第一次搜尋回 403（限速）。 -/
def fakeGitHub (cap : Nat) (calls : IO.Ref (Array String)) : IO Fetcher := do
  let first ← IO.mkRef true
  return fun url hs => do
    calls.modify (·.push url)
    if url.startsWith "https://api.test/search/repositories" then
      if ← first.get then
        first.set false
        return { url, status := 403, headers := #[("retry-after", "1")], body := "rate limit" }
      unless hs.contains "Authorization: Bearer T" do
        return { url, status := 401, body := "no token" }
      let q := (queryParam? url "q").getD ""
      let page := ((queryParam? url "page").bind String.toNat?).getD 1
      let per := ((queryParam? url "per_page").bind String.toNat?).getD 30
      let range := ((q.splitOn "created:")[1]?).getD ""
      let (lo, hi) := match range.splitOn ".." with
        | [a, b] => (a, b)
        | _ => ("0000", "9999")
      let hits := fakeRepos.filter fun r => lo ≤ r.created && r.created ≤ hi
      let shown := hits.extract 0 cap
      let items := shown.extract ((page - 1) * per) (page * per)
      let body := Json.mkObj [("total_count", hits.size), ("incomplete_results", false),
        ("items", Json.arr (items.map fakeRepoJson))]
      return { url, status := 200, contentType := "application/json", body := body.compress }
    if hs.any (·.startsWith "Authorization") then
      return { url, status := 500, body := "token sent to raw" }
    let files : List (String × String) := [
      ("a/one/main/README.md", "# One\nA Lean 4 library for groups."),
      ("a/one/main/lean-toolchain", "leanprover/lean4:v4.9.0\n"),
      ("a/two/main/readme.md", "two readme lowercase"),
      ("a/two/main/leanpkg.toml", "[package]\nname = \"two\"\nlean_version = \"3.4.2\"\n"),
      ("b/four/main/README.md", "four")]
    match files.find? (fun (p, _) => url == s!"https://raw.test/{p}") with
    | some (_, b) => return { url, status := 200, contentType := "text/plain", body := b }
    | none => return { url, status := 404, body := "404" }

def ghTestCfg : GhConfig := {
  query := "language:Lean"
  createdFrom := "2020-01-01"
  createdTo := "2020-01-31"
  perPage := 2
  maxPerQuery := 5
  detectLean := true
  searchDelayMs := 0
  rawDelayMs := 0
  apiBase := "https://api.test"
  rawBase := "https://raw.test" }

def runFakeGitHub (cfg : GhConfig) (st? : Option GhState := none) :
    IO (Array Doc × GhState × Array String × Array Nat × Array String) := do
  let calls ← IO.mkRef #[]
  let docs ← IO.mkRef #[]
  let logs ← IO.mkRef #[]
  let sleeps ← IO.mkRef #[]
  let clock ← IO.mkRef 0
  let env : GhEnv := {
    fetch := ← fakeGitHub cfg.maxPerQuery calls
    emit := fun d => docs.modify (·.push d)
    log := fun m => logs.modify (·.push m)
    apiHeaders := #["Authorization: Bearer T"]
    sleepMs := fun ms => do sleeps.modify (·.push ms); clock.modify (· + ms)
    nowMs := clock.get }
  let lo := (parseDay? cfg.createdFrom).get!
  let hi := (parseDay? cfg.createdTo).get!
  let st ← runGitHub cfg env (st?.getD (GhState.init lo hi))
  return (← docs.get, st, ← logs.get, ← sleeps.get, ← calls.get)

def testGitHub : TestM Unit := do
  -- 日期
  checkEq "epoch" (daysFromCivil 1970 1 1) 0
  checkEq "day roundtrip" (formatDay (daysFromCivil 2024 2 29)) "2024-02-29"
  checkEq "day parse" ((parseDay? "2000-03-01").map formatDay) (some "2000-03-01")
  checkEq "day next" (formatDay ((parseDay? "2023-12-31").get! + 1)) "2024-01-01"
  checkEq "day bad" (parseDay? "2024-13-01") none
  checkEq "day before epoch" (formatDay (daysFromCivil 1969 12 31)) "1969-12-31"
  -- 網址編碼
  checkEq "pct encode" (percentEncode "language:Lean stars:>=10") "language%3ALean%20stars%3A%3E%3D10"
  checkEq "pct roundtrip" (percentDecode (percentEncode "主題 topic:lean4")) "主題 topic:lean4"
  checkEq "pct plus" (percentDecode "a+b%2Bc") "a b+c"
  checkEq "query param" (queryParam? "https://x/s?q=a%20b&page=3" "page") (some "3")
  checkEq "leanpkg version" (leanpkgVersion "[package]\nlean_version = \"leanprover-community/lean:3.51.1\"") "leanprover-community/lean:3.51.1"
  -- 重試
  checkEq "retry after" (retryDelay { url := "", status := 403, headers := #[("retry-after", "7")] } 0) (some 7500)
  checkEq "retry remaining 0" (retryDelay { url := "", status := 403, headers := #[("x-ratelimit-remaining", "0")] } 0) (some 60000)
  checkEq "no retry 404" (retryDelay { url := "", status := 404 } 0) none
  checkEq "no retry plain 403" (retryDelay { url := "", status := 403, body := "forbidden" } 0) none
  checkEq "retry 502" (retryDelay { url := "", status := 502 } 2) (some 4000)
  -- 設定檔
  let parse (s : String) := Json.parse s >>= GhConfig.fromJson?
  check "gh cfg ok" (match parse "{\"query\":\"language:Lean\",\"detectLean\":true}" with
    | .ok c => c.detectLean && c.perPage == 100 && c.maxPerQuery == 1000 | _ => false)
  check "gh cfg no query" (parse "{}").toBool.not
  check "gh cfg bad date" (parse "{\"query\":\"x\",\"createdFrom\":\"2020-1\"}").toBool.not
  check "gh cfg bad perPage" (parse "{\"query\":\"x\",\"perPage\":500}").toBool.not
  -- 整個流程：超過上限就切日期範圍，fork 略過，限速會等
  let (docs, st, logs, sleeps, calls) ← runFakeGitHub ghTestCfg
  let ids := docs.map (·.id)
  checkEq "gh count" docs.size 11
  checkEq "gh unique" (Std.HashSet.ofArray ids).size 11
  check "gh fork skipped" (!ids.contains "github:b/three")
  check "gh archived kept" (ids.contains "github:c/five")
  checkEq "gh skipped" st.skipped 1
  check "gh done" st.done
  check "gh split" (logs.any (·.contains "切成兩段"))
  check "gh waited for rate limit" (sleeps.contains 1500)
  let one := docs.find? (·.id == "github:a/one")
  check "gh one" (one.isSome)
  if let some d := one then
    checkEq "gh title" d.title "a/one"
    checkEq "gh url" d.url "https://github.com/a/one"
    check "gh body" (d.body.startsWith "desc of a/one\n\n# One")
    checkEq "gh tags" d.tags #["lean4", "lean"]
    checkEq "gh lean4" (d.extra.getObjValAs? String "lean" |>.toOption) (some "4")
    checkEq "gh toolchain" (d.extra.getObjValAs? String "toolchain" |>.toOption) (some "leanprover/lean4:v4.9.0")
    checkEq "gh stars" (d.extra.getObjValAs? Nat "stars" |>.toOption) (some 50)
    checkEq "gh license" (d.extra.getObjValAs? String "license" |>.toOption) (some "MIT")
  if let some d := docs.find? (·.id == "github:a/two") then
    checkEq "gh lean3" (d.extra.getObjValAs? String "lean" |>.toOption) (some "3")
    checkEq "gh lean3 version" (d.extra.getObjValAs? String "toolchain" |>.toOption) (some "3.4.2")
    checkEq "gh readme name" (d.extra.getObjValAs? String "readme" |>.toOption) (some "readme.md")
  else check "gh two" false
  if let some d := docs.find? (·.id == "github:f/twelve") then
    checkEq "gh no readme" d.body "desc of f/twelve"
    checkEq "gh lean unknown" (d.extra.getObjValAs? String "lean" |>.toOption) (some "")
  else check "gh twelve" false
  let (dc1, _, _, _, _) ← runFakeGitHub { ghTestCfg with concurrency := 1 }
  checkEq "gh concurrency 1 same" (dc1.map (·.id)) ids
  -- 收滿就停，存狀態後接著跑，結果一樣
  let (d1, s1, _, _, _) ← runFakeGitHub { ghTestCfg with maxRepos := 3 }
  checkEq "gh partial" d1.size 3
  check "gh partial not done" (!s1.done)
  let s1' := (GhState.fromJson? s1.toJson).toOption.get!
  checkEq "gh state roundtrip" s1'.toJson.compress s1.toJson.compress
  let (d2, s2, _, _, _) ← runFakeGitHub ghTestCfg (some s1')
  let all := (d1 ++ d2).map (·.id)
  checkEq "gh resume total" all.size 11
  checkEq "gh resume unique" (Std.HashSet.ofArray all).size 11
  check "gh resume done" s2.done
  -- 過濾條件
  let (d3, s3, _, _, _) ← runFakeGitHub { ghTestCfg with filter := { metaMin := #[("stars", 20)] } }
  checkEq "gh filter" (d3.map (·.id)) #["github:a/one", "github:a/two", "github:b/four"]
  checkEq "gh filter skipped" s3.skipped 9

/-! ## 分段索引 -/

def segVocab : Array String := #["lean", "proof", "tactic", "group", "ring", "field", "search", "index",
  "crawler", "theorem", "mathlib", "lake", "parser", "monad", "category", "topology"]

def synthDoc (i : Nat) (salt : Nat := 0) : Doc := Id.run do
  let mut words := #[]
  for k in [0:8 + i % 5] do
    words := words.push segVocab[(i * 7 + k * 3 + salt) % segVocab.size]!
  return { id := s!"d{i}", url := s!"https://x.org/{i}", title := segVocab[(i + salt) % segVocab.size]!,
           body := " ".intercalate words.toList, tags := #[segVocab[(i * 5) % segVocab.size]!] }

def segQueries : List String := ["lean", "proof tactic", "group ring field", "search index crawler",
  "mathlib lake", "monad category topology", "theorem"]

/-- 搜尋結果轉成 (id, 分數) 並排序，方便比較不同索引。 -/
def multiResults (mi : MultiIndex) (q : String) : IO (Array (String × String)) := do
  let hits ← mi.search q 100
  let docs ← mi.getDocs (hits.map (·.doc))
  return ((docs.zip hits).map fun (d, h) => (d.id, fmtScore h.score 6)).qsort (fun a b => a.1 < b.1)

def memResults (ix : Index) (q : String) : Array (String × String) :=
  ((ix.search q 100).map fun h => (ix.docs[h.doc]!.id, fmtScore h.score 6)).qsort (fun a b => a.1 < b.1)

def testSegments : TestM Unit := do
  let base ← IO.FS.createTempDir
  let dir := base / "ix"
  let docsA := (Array.range 25).map (synthDoc ·)
  let docsB := (Array.range 25).map (fun i => i + 15) |>.map fun i => if i < 20 then synthDoc i 1 else synthDoc i
  let _ ← createIndex (Index.build docsA) dir
  let _ ← addSegment (Index.build docsB) dir #["d0", "d1", "d2"]
  let mi ← MultiIndex.openDir dir
  let final := (docsA.extract 3 15) ++ docsB
  let fresh := Index.build final
  checkEq "seg numDocs" mi.numDocs final.size
  checkEq "seg numDead" mi.numDead 13
  checkEq "seg count" mi.segs.size 2
  checkEq "seg totalLen" mi.stats.totalLen fresh.stats.totalLen
  for q in segQueries do
    checkEq s!"seg same as rebuild {q}" (← multiResults mi q) (memResults fresh q)
  checkEq "seg liveIds" ((← mi.liveIds).qsort (· < ·)) ((final.map (·.id)).qsort (· < ·))
  let upd := (← mi.getDocs ((← mi.search "d15" 100).map (·.doc)))
  check "seg search by missing" upd.isEmpty
  -- 被蓋掉的文件拿到的是新版
  let hits ← mi.search (synthDoc 15 1).title 100
  let docs ← mi.getDocs (hits.map (·.doc))
  check "seg updated version" (docs.any fun d => d.id == "d15" && d.title == (synthDoc 15 1).title)
  check "seg no old version" (!docs.any fun d => d.id == "d15" && d.title == (synthDoc 15).title && (synthDoc 15).title != (synthDoc 15 1).title)
  -- 只刪不加
  let r ← addSegment {} dir #["d30"]
  check "seg delete only" r.isNone
  let mi ← MultiIndex.openDir dir
  let final2 := final.filter (·.id != "d30")
  checkEq "seg delete count" mi.numDocs final2.size
  checkEq "seg delete keeps segs" mi.segs.size 2
  checkEq "seg manifest entries" mi.manifest.segments.size 3
  for q in segQueries do
    checkEq s!"seg after delete {q}" (← multiResults mi q) (memResults (Index.build final2) q)
  -- 合併
  let before ← dirSize dir
  let info ← compactIndex dir
  let mi ← MultiIndex.openDir dir
  checkEq "compact docs" info.numDocs final2.size
  checkEq "compact one seg" mi.segs.size 1
  checkEq "compact no dead" mi.numDead 0
  check "compact smaller" ((← dirSize dir) < before)
  let names := ((← dir.readDir).map (·.fileName)).qsort (· < ·)
  checkEq "compact files" names #["index.json", "seg-000004"]
  for q in segQueries do
    checkEq s!"compact same {q}" (← multiResults mi q) (memResults (Index.build final2) q)
  -- 合併後跟直接重建的索引一樣大
  let dir2 := base / "fresh"
  let _ ← createIndex (Index.build final2) dir2
  checkEq "compact size = rebuild" (← dirSize dir) (← dirSize dir2)
  -- 舊版（只有 meta.json）的索引也能開、能加、能合併
  let old := base / "old"
  let _ ← writeIndex (Index.build docsA) old
  IO.FS.removeFile (old / "ids.txt")
  let mi ← MultiIndex.openDir old
  checkEq "v1 open" mi.numDocs 25
  checkEq "v1 readIds" (← match mi.segs[0]? with | some s => s.disk.readIds | none => pure #[]) (docsA.map (·.id))
  let _ ← addSegment (Index.build docsB) old
  let mi ← MultiIndex.openDir old
  checkEq "v1 add" mi.numDocs 40
  checkEq "v1 segs" (mi.segs.map (·.name)) #[".", "seg-000001"]
  let _ ← compactIndex old
  let names := ((← old.readDir).map (·.fileName)).qsort (· < ·)
  checkEq "v1 compact files" names #["index.json", "seg-000002"]
  let mi ← MultiIndex.openDir old
  for q in segQueries do
    checkEq s!"v1 compact {q}" (← multiResults mi q) (memResults (Index.build ((docsA.extract 0 15) ++ docsB)) q)
  -- 內文存法不同時，合併用留得最少的
  let mixed := base / "mixed"
  let _ ← createIndex (Index.build docsA) mixed none (some 256) .full
  let _ ← addSegment (Index.build docsB) mixed #[] none (some 256) .none
  let mi ← MultiIndex.openDir mixed
  checkEq "mixed body" mi.body.toString "none"
  let _ ← compactIndex mixed
  let mi ← MultiIndex.openDir mixed
  let ds ← mi.getDocs #[0, 1]
  check "mixed compact body empty" (ds.all (·.body.isEmpty))
  checkEq "mixed compact title" ds[0]!.title (synthDoc 0).title
  -- 重新建立會清掉分段；非索引目錄不寫
  let _ ← createIndex (Index.build (docsA.extract 0 3)) dir
  let mi ← MultiIndex.openDir dir
  checkEq "recreate" (mi.numDocs, mi.segs.size) (3, 1)
  let other := base / "other"
  IO.FS.createDirAll other
  IO.FS.writeFile (other / "keep.txt") "x"
  check "seg refuse" ((← (createIndex (Index.build docsA) other).toBaseIO) matches .error _)
  check "seg delete needs index" ((← (addSegment {} (base / "none") #["x"]).toBaseIO) matches .error _)
  -- index.json
  let m : Manifest := { segments := #[{ name := "seg-000001" }, { name := "", deletes := #["a\nb"] }], next := 3 }
  checkEq "manifest roundtrip" ((Manifest.fromJson? m.toJson).toOption.map (·.toJson.compress)) (some m.toJson.compress)
  checkEq "ids roundtrip" (parseIds (idsText #["a", "b\nc", "中文"]) |>.toOption) (some #["a", "b\nc", "中文"])
  IO.FS.removeDirAll base

/-! ## 重新檢查 -/

def testRefresh : TestM Unit := do
  let html (t b : String) := s!"<html><head><title>{t}</title></head><body><p>{b}</p></body></html>"
  let fetch : Fetcher := fun url hs => do
    match url with
    | "https://s.org/1" =>
      if hs.contains "If-None-Match: \"v1\"" then return { url, status := 304 }
      return { url, status := 200, contentType := "text/html", body := html "One" "x" }
    | "https://s.org/2" =>
      let hs : Array (String × String) := #[("etag", "\"v2b\""), ("last-modified", "Wed, 01 Jan 2025 00:00:00 GMT")]
      return { url, status := 200, contentType := "text/html", body := html "Two" "new text", headers := hs }
    | "https://s.org/3" => return { url, status := 200, contentType := "text/html", body := html "Three" "same" }
    | "https://s.org/4" => return { url, status := 404 }
    | "https://s.org/5" => return { url, error := some "timeout" }
    | "https://s.org/6" =>
      return { url, status := 200, contentType := "text/html", body := html "Six" "same", headers := #[("etag", "\"v6b\"")] }
    | "https://s.org/7" => return { url, status := 410 }
    | _ => return { url, status := 500 }
  let page (i : Nat) (t b : String) (extra : Json := Json.null) : Doc :=
    { id := s!"https://s.org/{i}", url := s!"https://s.org/{i}", title := t, body := b, extra }
  let docs := #[
    page 1 "One" "x" (Json.mkObj [("etag", "\"v1\"")]),
    page 2 "Two" "old text" (Json.mkObj [("etag", "\"v2\"")]),
    page 3 "Three" "same",
    page 4 "Four" "gone",
    page 5 "Five" "err",
    page 6 "Six" "same" (Json.mkObj [("etag", "\"v6\"")]),
    page 7 "Seven" "gone too"]
  checkEq "cond headers" (conditionalHeaders docs[0]!) #["If-None-Match: \"v1\""]
  checkEq "cond headers both" (conditionalHeaders (page 9 "" "" (Json.mkObj [("etag", "e"), ("lastModified", "L")])))
    #["If-None-Match: e", "If-Modified-Since: L"]
  checkEq "cond headers none" (conditionalHeaders docs[2]!).size 0
  let emitted ← IO.mkRef (#[] : Array Doc)
  let gone ← IO.mkRef (#[] : Array String)
  let sleeps ← IO.mkRef (#[] : Array Nat)
  let env : RefreshEnv := {
    fetch := fetch
    emit := fun d => emitted.modify (·.push d)
    gone := fun i => gone.modify (·.push i)
    sleepMs := fun ms => sleeps.modify (·.push ms)
    nowMs := pure 0 }
  let st ← refreshDocs env docs 100
  checkEq "refresh stats" st { checked := 7, unchanged := 2, changed := 1, touched := 1, gone := 2, failed := 1 }
  let em ← emitted.get
  checkEq "refresh emitted" (em.map (·.id)) #["https://s.org/2", "https://s.org/6"]
  checkEq "refresh new body" em[0]!.body "new text"
  checkEq "refresh new etag" (em[0]!.extra.getObjValAs? String "etag" |>.toOption) (some "\"v2b\"")
  checkEq "refresh last-modified" (em[0]!.extra.getObjValAs? String "lastModified" |>.toOption) (some "Wed, 01 Jan 2025 00:00:00 GMT")
  checkEq "refresh gone" (← gone.get) #["https://s.org/4", "https://s.org/7"]
  checkEq "refresh polite" (← sleeps.get).size 6
  let st ← refreshDocs env docs 100 2
  checkEq "refresh max" st.checked 2
  checkEq "since query" (sinceQuery "language:Lean" "2026-12-01") "language:Lean pushed:>=2026-12-01"

def qDocs : Array Doc := #[
  { id := "a", url := "https://github.com/x/a", title := "Lean proof assistant", body := "A tiny proof assistant written in Lean 4.", tags := #["lean", "logic"],
    extra := Json.mkObj [("stars", (500 : Nat)), ("lean", "4"), ("license", "MIT")] },
  { id := "b", url := "https://github.com/x/b", title := "Assistant for proofs", body := "The proof checker is an assistant tool. Many words in between proof and assistant here.",
    extra := Json.mkObj [("stars", (20 : Nat)), ("lean", "3"), ("license", "Apache-2.0")] },
  { id := "c", url := "https://docs.example.org/c", title := "Tactic guide", body := "How to write a tactic in Lean. tactic tactic.", tags := #["tactic"],
    extra := Json.mkObj [("stars", (3 : Nat)), ("lean", "4")] },
  { id := "d", url := "https://example.org/d", title := "定理證明器", body := "用 Lean 寫的定理證明工具", extra := Json.mkObj [("stars", (1000 : Nat))] },
  { id := "e", url := "https://sub.docs.example.org/e", title := "Ring theory", body := "rings and fields in mathlib",
    extra := Json.mkObj [("stars", (50 : Nat)), ("lean", "4")] }
]

def qIds (s : Searcher) (query : String) (o : SearchOptions := {}) : IO (Array String) := do
  let r ← search s (parseQuery query) o
  return r.hits.map (·.data.id)

def sortIds (xs : Array String) : Array String := xs.qsort (· < ·)

def testQuery : TestM Unit := do
  -- 語法
  checkEq "lex quotes" (lexQuery "a \"b c\" -d") #["a", "\"b c\"", "-d"]
  let q := parseQuery "lean OR coq +proof -tactic \"proof assistant\" title:guide tag:logic stars:>=10 license:mit site:github.com"
  checkEq "q clauses" q.clauses #[#[#["lean"], #["coq"]]]
  checkEq "q required" q.required #[#["proof"]]
  checkEq "q excluded" q.excluded #[#["tactic"]]
  checkEq "q excluded phrase" (parseQuery "a -\"b c\"").excludedPhrases #[#["b", "c"]]
  checkEq "q phrase" q.phrases #[#["proof", "assistant"]]
  checkEq "q title" q.titleTerms #[#["guide"]]
  checkEq "q tag" q.tagTerms #[#["logic"]]
  checkEq "q metas" q.metas #[{ key := "stars", op := .ge, value := "10" }, { key := "license", op := .eq, value := "mit" }]
  checkEq "q sites" q.sites #["github.com"]
  checkEq "q url is word" (parseQuery "https://x.org").clauses.size 1
  checkEq "q AND ignored" (parseQuery "a AND b").clauses #[#[#["a"]], #[#["b"]]]
  checkEq "q leading OR" (parseQuery "OR a").clauses #[#[#["a"]]]
  check "q empty" (parseQuery "  , ").isEmpty
  check "q filter only not empty" !(parseQuery "stars:>5").isEmpty
  checkEq "cond lt" (parseCond "x" "<3") { key := "x", op := .lt, value := "3" }
  -- 工具
  check "seq yes" (containsSeq #["a", "b", "c"] #["b", "c"])
  check "seq no" !(containsSeq #["a", "b", "c"] #["c", "b"])
  checkEq "span" (minSpan #["x", "a", "y", "y", "b", "a", "b"] #[Std.HashSet.ofList ["a"], Std.HashSet.ofList ["b"]]) (some 2)
  checkEq "span none" (minSpan #["a"] #[Std.HashSet.ofList ["a"], Std.HashSet.ofList ["b"]]) none
  let hs := #[(1, 0), (2, 1), (5, 0), (7, 1), (8, 2)]
  let at_ := Std.HashMap.ofList hs.toList
  check "seqAt yes" (hasSeqAt hs at_ #[1, 2])
  check "seqAt pair" (hasSeqAt hs at_ #[0, 1])
  check "seqAt no" !(hasSeqAt hs at_ #[1, 0])
  check "seqAt empty" (hasSeqAt hs at_ #[])
  checkEq "spanHits" (minSpanHits 2 #[(0, 0), (3, 1), (4, 0)]) (some 2)
  check "site exact" (siteMatches "example.org" "https://example.org/d")
  check "site sub" (siteMatches "example.org" "https://sub.docs.example.org/e")
  check "site no" !(siteMatches "ample.org" "https://example.org/d")
  -- 搜尋
  let mem := Searcher.ofIndex (Index.build qDocs)
  checkEq "and" (sortIds (← qIds mem "proof assistant")) #["a", "b"]
  checkEq "and order proximity" ((← qIds mem "proof assistant")[0]?) (some "a")
  let r ← search mem (parseQuery "tactic coq")
  check "auto relaxed" r.relaxed
  checkEq "auto relaxed ids" (r.hits.map (·.data.id)) #["c"]
  checkEq "and strict" (← qIds mem "tactic coq" { mode := .all }) #[]
  checkEq "or" (sortIds (← qIds mem "ring OR tactic")) #["c", "e"]
  checkEq "or mode" (sortIds (← qIds mem "ring tactic" { mode := .any })) #["c", "e"]
  checkEq "exclude" (← qIds mem "lean -tactic -定理") #["a"]
  checkEq "exclude phrase" (sortIds (← qIds mem "proof -\"proof assistant\"")) #["b"]
  checkEq "phrase" (← qIds mem "\"proof assistant\"") #["a"]
  checkEq "phrase cjk" (← qIds mem "\"定理證明\"") #["d"]
  checkEq "required" (← qIds mem "+tactic lean") #["c"]
  checkEq "title field" (← qIds mem "title:proofs") #["b"]
  checkEq "tag field" (← qIds mem "lean tag:logic") #["a"]
  checkEq "meta num" (sortIds (← qIds mem "lean stars:>=10")) #["a", "d"]
  checkEq "meta lt" (← qIds mem "lean stars:<10") #["c"]
  checkEq "meta str" (sortIds (← qIds mem "lean:4 stars:>0")) #["a", "c", "e"]
  checkEq "meta glob" (← qIds mem "license:apache*") #["b"]
  checkEq "meta missing" (← qIds mem "proof license:mit") #["a"]
  checkEq "site filter" (sortIds (← qIds mem "site:example.org")) #["c", "d", "e"]
  checkEq "filter only by boost" (← qIds mem "lean:4" { boosts := #[("stars", 1.0)] }) #["a", "e", "c"]
  let plain ← qIds mem "lean"
  let boosted ← qIds mem "lean" { boosts := #[("stars", 2.0)] }
  check "boost changes order" (plain != boosted) s!"{plain} {boosted}"
  check "boost moves d up" ((boosted.findIdx? (· == "d")).getD 9 < (plain.findIdx? (· == "d")).getD 9) s!"{plain} {boosted}"
  checkEq "limit" (← qIds mem "lean" { limit := 2 }).size 2
  -- 磁碟上的分段索引結果一樣
  let base ← IO.FS.createTempDir
  let dir := base / "ix"
  let _ ← createIndex (Index.build (qDocs.extract 0 3)) dir
  let _ ← addSegment (Index.build (qDocs.extract 3 5)) dir
  let mi := (← MultiIndex.openDir dir).searcher
  for qs in ["proof assistant", "\"proof assistant\"", "lean -tactic", "lean stars:>=10", "site:example.org", "ring OR tactic", "定理"] do
    let a ← search mem (parseQuery qs)
    let b ← search mi (parseQuery qs)
    checkEq s!"multi same {qs}" (b.hits.map (·.data.id)) (a.hits.map (·.data.id))
    check s!"multi score {qs}" ((a.hits.zip b.hits).all fun (x, y) => (x.score - y.score).abs < 1e-9)
  -- meta 欄位檔：結果和讀文件判斷的完全一樣，包含存不下的值（長字串、物件、大陣列）
  let longStr := String.join (List.replicate 20 "long text ")
  let colDocs := qDocs ++ #[
    { id := "f", url := "https://f.example.org/f", title := "Odd meta", body := "lean odd",
      extra := Json.mkObj [("stars", Json.num ⟨-15, 1⟩), ("lean", Json.arr #["4", "3"]),
        ("license", longStr), ("nested", Json.mkObj [("x", (1 : Nat))]), ("flag", true)] },
    { id := "g", title := "Null meta", body := "lean null",
      extra := Json.mkObj [("stars", Json.null), ("lean", Json.arr ((Array.range 40).map fun i => Json.str s!"{i}")),
        ("license", "MIT"), ("flag", false), ("ratio", Json.num ⟨25, 1⟩)] },
    { id := "h", url := "https://github.com/x/h", title := "No meta", body := "lean plain" }]
  let memC := Searcher.ofIndex (Index.build colDocs)
  let dirC := base / "cols"
  let _ ← createIndex (Index.build (colDocs.extract 0 4)) dirC
  let _ ← addSegment (Index.build (colDocs.extract 4 colDocs.size)) dirC
  let colQueries := ["stars:>=10", "stars:<0", "stars:>-2", "lean:4", "lean:3*", "lean:39", "license:mit",
    "license:long*", "flag:true", "flag:false", "nested:*", "ratio:2.5", "site:example.org",
    "site:github.com stars:>=10", "lean stars:>=10", "lean license:*", "nosuch:1", "lean:4 site:example.org"]
  let segDirs := (← dirC.readDir).filter (·.fileName.startsWith "seg-")
  check "cols written" (← segDirs.allM fun e => (e.path / "cols" / "keys.txt").pathExists)
  for (label, prep) in [("cols", pure ()), ("old seg", do
      -- 其中一個分段沒有欄位檔（舊版索引）：全部照舊讀文件
      if let some e := segDirs[0]? then IO.FS.removeDirAll (e.path / "cols"))] do
    prep
    let mc := (← MultiIndex.openDir dirC).searcher
    for qs in colQueries do
      for o in [({} : SearchOptions), { boosts := #[("stars", 1.0), ("ratio", 0.5)] }] do
        let a ← search memC (parseQuery qs) o
        let b ← search mc (parseQuery qs) o
        checkEq s!"{label} same {qs} {o.boosts.size}" (b.hits.map (·.data.id)) (a.hits.map (·.data.id))
        check s!"{label} score {qs}" ((a.hits.zip b.hits).all fun (x, y) => (x.score - y.score).abs < 1e-9)
  -- 合併後也有欄位檔
  let _ ← compactIndex dirC
  let segDirs := (← dirC.readDir).filter (·.fileName.startsWith "seg-")
  check "compact cols" (← segDirs.allM fun e => (e.path / "cols" / "keys.txt").pathExists)
  let mc := (← MultiIndex.openDir dirC).searcher
  for qs in colQueries do
    checkEq s!"compact cols same {qs}" (← qIds mc qs { limit := 20 }) (← qIds memC qs { limit := 20 })
  -- 片語在很後面（超過 maxUnits）時不排除
  let longDoc : Doc := { id := "long", title := "Long", body := String.join (List.replicate 50 "filler word ") ++ "proof assistant" }
  let lix := Searcher.ofIndex (Index.build #[longDoc])
  checkEq "phrase beyond limit kept" (← qIds lix "\"proof assistant\"" { maxUnits := 20 }) #["long"]
  checkEq "phrase within limit found" (← qIds lix "\"proof assistant\"" { maxUnits := 500 }) #["long"]
  checkEq "phrase absent dropped" (← qIds lix "\"assistant proof\"" { maxUnits := 500 }) #[]
  -- 沒有內文的索引：片語無法確認，但不排除
  let dir2 := base / "nobody"
  let _ ← writeIndex (Index.build qDocs) dir2 (body := .none)
  let nb := (← MultiIndex.openDir dir2).searcher
  checkEq "phrase no body" (sortIds (← qIds nb "\"proof assistant\"")) #["a", "b"]
  IO.FS.removeDirAll base

def getResp (e : Engine) (target : String) : IO HttpResponse := do
  match parseRequest s!"GET {target} HTTP/1.1\r\nHost: x" with
  | .ok r => handle e r
  | .error m => throw <| IO.userError m

def jsonOf (r : HttpResponse) : Json := (Json.parse r.body).toOption.getD Json.null

open Std.Internal.UV Std.Net in
/-- 連上去，分段送出 `parts`（每段之間等一下），讀到對方關閉為止。 -/
def rawHttpParts (port : Nat) (parts : List String) : IO String := do
  let c ← TCP.Socket.new
  let await {α} [Nonempty α] (p : IO.Promise (Except IO.Error α)) : IO α := do IO.ofExcept (← IO.wait p.result!)
  await (← c.connect (.v4 { addr := IPv4Addr.ofParts 127 0 0 1, port := port.toUInt16 }))
  for p in parts do
    await (← c.send #[p.toUTF8])
    IO.sleep 30
  let mut buf : ByteArray := .empty
  repeat
    match ← await (← c.recv? 65536) with
    | some b => buf := buf ++ b
    | none => break
  c.close
  return (String.fromUTF8? buf).getD ""

def rawHttp (port : Nat) (req : String) : IO String := rawHttpParts port [req]

def testServer : TestM Unit := do
  checkEq "form decode" (formDecode "a+b%20c%E6%90%9C") "a b c搜"
  checkEq "params" (parseParams "q=lean+4&n=3&x&q2=a%3Db") #[("q", "lean 4"), ("n", "3"), ("x", ""), ("q2", "a=b")]
  match parseRequest "GET /search?q=x HTTP/1.1\r\nHost: a\r\nUser-Agent: t:1" with
  | .ok r =>
    checkEq "req path" r.path "/search"
    checkEq "req param" (r.param? "q") (some "x")
    checkEq "req header" r.headers #[("host", "a"), ("user-agent", "t:1")]
  | .error m => check "req parse" false m
  check "req bad" (parseRequest "GARBAGE").toOption.isNone
  check "req bad version" (parseRequest "GET / FTP/1.0").toOption.isNone
  checkEq "html escape" (htmlEscape "<a href=\"x\">&'") "&lt;a href=&quot;x&quot;&gt;&amp;&#39;"
  checkEq "mark" (markSnippet "【a】<b>") "<mark>a</mark>&lt;b&gt;"
  checkEq "boost list" (parseBoostList "stars=0.5,forks").toOption (some #[("stars", 0.5), ("forks", 1.0)])
  check "boost bad" (parseBoostList "stars=x").toOption.isNone
  let rendered := String.fromUTF8! ((errorResponse 404 "no").render)
  check "render status" (rendered.startsWith "HTTP/1.1 404 Not Found\r\n")
  check "render length" ((rendered.splitOn "Content-Length: 15\r\n").length == 2) rendered
  check "render head" !((String.fromUTF8! ((errorResponse 404 "no").render true)).contains '{')
  let e := Engine.ofIndex (Index.build qDocs)
  let r ← getResp e "/health"
  checkEq "health" r.body "ok\n"
  let r ← getResp e "/search?q=proof+assistant&n=1"
  let j := jsonOf r
  checkEq "search status" r.status 200
  checkEq "search total" (j.getObjValAs? Nat "total").toOption (some 2)
  checkEq "search count" (j.getObjValAs? Nat "count").toOption (some 1)
  checkEq "search first" ((j.getObjValD "hits").getArrVal? 0 |>.toOption.bind (·.getObjValAs? String "id" |>.toOption)) (some "a")
  let r ← getResp e "/search?q=proof+assistant&n=1&offset=1"
  checkEq "search offset" (((jsonOf r).getObjValD "hits").getArrVal? 0 |>.toOption.bind (·.getObjValAs? String "id" |>.toOption)) (some "b")
  let r ← getResp e "/search?q=%22%E5%AE%9A%E7%90%86%E8%AD%89%E6%98%8E%22"
  checkEq "search cjk phrase" ((jsonOf r).getObjValAs? Nat "count").toOption (some 1)
  checkEq "search no q" (← getResp e "/search").status 400
  checkEq "search bad n" (← getResp e "/search?q=a&n=x").status 400
  checkEq "search bad mode" (← getResp e "/search?q=a&mode=xor").status 400
  let r ← getResp e "/search?q=tactic+coq&mode=and"
  checkEq "search mode and" ((jsonOf r).getObjValAs? Nat "count").toOption (some 0)
  let r ← getResp e "/doc?id=c"
  checkEq "doc" ((jsonOf r).getObjValAs? String "title").toOption (some "Tactic guide")
  checkEq "doc missing" (← getResp e "/doc?id=zz").status 404
  checkEq "doc no id" (← getResp e "/doc").status 400
  checkEq "stats" ((jsonOf (← getResp e "/stats")).getObjValAs? Nat "numDocs").toOption (some 5)
  checkEq "404" (← getResp e "/nope").status 404
  match parseRequest "POST /search HTTP/1.1" with
  | .ok req => checkEq "405" (← handle e req).status 405
  | .error _ => check "405 parse" false
  let r ← getResp e "/export?boost=stars&max=3"
  let lines := (r.body.splitOn "\n").filter (!·.isEmpty)
  checkEq "export count" lines.length 3
  checkEq "export order" (lines.map fun l => ((Json.parse l).toOption.bind (·.getObjValAs? String "id" |>.toOption)).getD "") ["d", "a", "e"]
  let r ← getResp e "/export?q=lean:4"
  let first := (Json.parse ((r.body.splitOn "\n").headD "")).toOption.getD Json.null
  checkEq "export fields" (first.getObjValAs? String "lean").toOption (some "4")
  check "export no body" (first.getObjVal? "body").toOption.isNone
  let r ← getResp e "/?q=%3Cscript%3E"
  check "html escaped" ((r.body.splitOn "<script>").length == 1) r.body
  let r ← getResp e "/?q=lean"
  check "html hits" ((r.body.splitOn "<li>").length > 1)
  checkEq "html home" (← getResp e "/").status 200
  -- 真的開一個埠：libuv 和 epoll 兩種都測
  for backend in [NetBackend.uv, NetBackend.epoll] do
    let tag := if backend == .uv then "uv" else "epoll"
    let port := 18000 + ((← IO.monoMsNow) % 1000) + (if backend == .uv then 0 else 1000)
    let ready ← IO.Promise.new
    let srv ← IO.asTask (serve (pure e) { port, log := false, maxConns := some 5 } backend 2 (ready.resolve ())) (prio := .dedicated)
    let _ ← IO.wait ready.result!
    let out ← rawHttp port "GET /search?q=tactic HTTP/1.1\r\nHost: x\r\n\r\n"
    check s!"socket status {tag}" (out.startsWith "HTTP/1.1 200 OK") out
    check s!"socket body {tag}" ((out.splitOn "\"id\":\"c\"").length == 2) out
    let out ← rawHttp port "HEAD /health HTTP/1.1\r\n\r\n"
    check s!"socket head {tag}" (out.startsWith "HTTP/1.1 200" && !out.endsWith "ok\n") out
    let out ← rawHttp port "nonsense\r\n\r\n"
    check s!"socket bad {tag}" (out.startsWith "HTTP/1.1 400 Bad Request\r\n") out
    -- 大的回應要分好幾次送（epoll 要等可寫事件）
    let out ← rawHttp port "GET /export?max=1000 HTTP/1.1\r\n\r\n"
    check s!"socket export {tag}" (out.startsWith "HTTP/1.1 200" && (out.splitOn "\n{").length ≥ 5) (out.take 200).toString
    -- 分兩段送的請求開頭
    let out ← rawHttpParts port ["GET /hea", "lth HTTP/1.1\r\n\r\n"]
    check s!"socket split {tag}" (out.startsWith "HTTP/1.1 200" && out.endsWith "ok\n") out
    match ← IO.wait srv with
    | .ok () => pure ()
    | .error err => check s!"server stopped {tag}" false (toString err)

/-- 等到 `cond` 成立，最多 `ms` 毫秒。 -/
def waitUntil (ms : Nat) (cond : IO Bool) : IO Bool := do
  let t0 ← IO.monoMsNow
  while (← IO.monoMsNow) - t0 < ms do
    if ← cond then return true
    IO.sleep 20
  cond

def testWatch : TestM Unit := do
  unless Watch.supported do return
  let base ← IO.FS.createTempDir
  let dir := base / "idx"
  IO.FS.createDirAll dir
  let count ← IO.mkRef 0
  let stop ← IO.mkRef false
  let t ← IO.asTask (Watch.watchDir dir (count.modify (· + 1)) stop (settleMs := 50)) (prio := .dedicated)
  IO.sleep 100
  checkEq "watch quiet" (← count.get) 0
  IO.FS.writeFile (dir / "a.tmp") "x"
  IO.FS.rename (dir / "a.tmp") (dir / "index.json")
  check "watch rename" (← waitUntil 3000 do return (← count.get) ≥ 1)
  -- 連續幾個變動只叫一次
  let n0 ← count.get
  for i in [0:5] do IO.FS.writeFile (dir / s!"f{i}") "y"
  IO.sleep 400
  checkEq "watch settle" ((← count.get) - n0) 1
  -- 目錄整個刪掉再建回來
  IO.FS.removeDirAll dir
  IO.sleep 300
  IO.FS.createDirAll dir
  let n1 ← count.get
  check "watch recreate" (← waitUntil 3000 do return (← count.get) > n1)
  let n2 ← count.get
  IO.FS.writeFile (dir / "g") "z"
  check "watch after recreate" (← waitUntil 3000 do return (← count.get) > n2)
  -- 目錄搬走、原路徑換成新目錄：要看新的
  IO.FS.rename dir (base / "old")
  IO.sleep 300
  IO.FS.createDirAll dir
  check "watch replaced" (← waitUntil 3000 do return (← count.get) > n2 + 1)
  IO.sleep 400
  let n3 ← count.get
  IO.FS.writeFile (base / "old" / "h") "z"
  IO.sleep 400
  checkEq "watch ignores old dir" (← count.get) n3
  IO.FS.writeFile (dir / "h") "z"
  check "watch new dir" (← waitUntil 3000 do return (← count.get) > n3)
  stop.set true
  match ← IO.wait t with
  | .ok () => check "watch stop" true
  | .error err => check "watch stop" false (toString err)
  IO.FS.removeDirAll base

def main : IO UInt32 := do
  let ((), s) ← (do testTokenize; testDoc; testFastJson; testPar; testStream; testRankHelpers; testColumns; testIndex; testSnippet; testFmt; testBinary; testReadAt; testStore; testDedup; testUrl; testHtml; testFetch; testGlob; testRobots; testCrawler; testCrawlConfig; testFixtureCrawl; testFilter; testTextLinks; testGitHub; testSegments; testRefresh; testQuery; testServer; testWatch).run {}
  IO.println s!"passed {s.passed}, failed {s.failed}"
  return if s.failed == 0 then 0 else 1
