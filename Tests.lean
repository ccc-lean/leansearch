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
  check "idf" (idf 5 1 > idf 5 3)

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
  let ps : Array Posting := #[⟨0, ⟨0, 0, 1⟩⟩, ⟨5, ⟨2, 0, 3⟩⟩, ⟨6, ⟨0, 1, 0⟩⟩, ⟨1000, ⟨0, 0, 7⟩⟩]
  checkEq "postings roundtrip" (decodePostings (encodePostings ps) ps.size) (some ps)
  let shard := encodeShard #[("alpha", #[ps[0]!]), ("beta", ps), ("gamma", #[ps[3]!])]
  checkEq "shard hit" (lookupShard shard "beta" |>.toOption) (some ps)
  checkEq "shard miss middle" (lookupShard shard "bb" |>.toOption) (some #[])
  checkEq "shard miss end" (lookupShard shard "zzz" |>.toOption) (some #[])
  checkEq "shard list" ((listShard shard).toOption.map (·.map (·.1))) (some #["alpha", "beta", "gamma"])
  check "shard bad" (lookupShard (ByteArray.mk #[1, 2, 3]) "x" |>.toBool |> not)

def testStore : TestM Unit := do
  let base ← IO.FS.createTempDir
  let dir := base / "ix"
  let ix := Index.build sampleDocs
  let info ← writeIndex ix dir (some 3) 2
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
  checkEq "store countPostings" (← dix.countPostings) (ix.postings.fold (fun acc _ ps => acc + ps.size) 0)
  -- 重寫成較少分片，舊檔要清掉
  let _ ← writeIndex (Index.build (sampleDocs.extract 0 2)) dir (some 1) 256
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
    let _ ← writeIndex lix d none 256 m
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

def main : IO UInt32 := do
  let ((), s) ← (do testTokenize; testDoc; testIndex; testSnippet; testFmt; testBinary; testStore; testDedup; testUrl; testHtml; testFetch).run {}
  IO.println s!"passed {s.passed}, failed {s.failed}"
  return if s.failed == 0 then 0 else 1
