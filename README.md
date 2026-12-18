# leansearch

用 Lean 4 寫的通用搜尋引擎，包含爬蟲、索引和搜尋。

引擎本身是通用的，可以收任何網站或文件；用爬蟲條件和過濾條件設定，就能只收例如 GitHub 上的 Lean 專案。
規劃見 [doc/roadmap.md](doc/roadmap.md)，各版變更見 [CHANGELOG.md](CHANGELOG.md)。

## 建置

需要 Lean 4（版本見 `lean-toolchain`）和系統的 C 編譯器（`cc`，編 `c/sys.c` 用）。

```sh
lake build            # 建出 .lake/build/bin/leansearch
lake build tests && .lake/build/bin/tests
```

## 使用

文件格式是 JSONL，一行一份文件：

```json
{"id": "github:leanprover/lean4", "url": "https://github.com/leanprover/lean4", "title": "lean4", "body": "…", "tags": ["lean4"], "meta": {"stars": 1}}
```

建索引再搜尋：

```sh
leansearch index data/sample.jsonl -o idx
leansearch search -i idx lean proof search
leansearch search -i idx -n 3 --json 搜尋引擎
leansearch stats -i idx
```

建索引時可以選內文存多少（搜尋結果都一樣，差別在摘要和空間）：

```sh
leansearch index docs.jsonl -o idx --body full      # 保留全文（預設），摘要會標出命中處
leansearch index docs.jsonl -o idx --body summary   # 只留內文開頭 300 字當摘要
leansearch index docs.jsonl -o idx --body none      # 不留內文，只有標題、網址、標籤、meta
```

建索引預設用全部 CPU 核心，`--jobs N` 可以限制執行緒數（`--jobs 1` 是依序做）；結果都一樣。

實測（2026-12-18 從 GitHub 抓的 1,260 個 Lean repo，至少 10 顆星，描述加 README 共 11.3 MB）：

| `--body` | 總大小 | 文件庫 | 索引 |
|---|---|---|---|
| `full` | 14.3 MB | 12.2 MB | 2.1 MB |
| `summary` | 3.2 MB | 1.0 MB | 2.1 MB |
| `none` | 2.8 MB | 0.7 MB | 2.1 MB |

抓網頁、解析 HTML：

```sh
leansearch fetch https://raw.githubusercontent.com/leanprover/lean4/master/README.md
leansearch fetch <網址> --links       # 列出頁面上的連結
leansearch extract page.html --base https://example.org/dir/page.html --json
```

爬網站，再把爬到的文件建索引：

```sh
leansearch crawl config/example-site.json -o pages.jsonl --state crawl-state.json
leansearch index pages.jsonl -o idx
```

爬蟲設定檔（JSON）：

| 欄位 | 意思 | 預設 |
|---|---|---|
| `seeds` | 起始網址 | 必填 |
| `allowHosts` | 允許的主機（可用 `*`），空的話只爬起始網址的主機 | `[]` |
| `include` | 網址要符合其中一個樣式（空的話不限） | `[]` |
| `exclude` | 符合就不收的網址樣式 | `[]` |
| `maxPages` / `maxDepth` | 最多抓幾頁、最多跟幾層連結 | 100 / 3 |
| `delayMs` | 同一主機兩次請求的間隔（robots.txt 的 Crawl-delay 較長時用它） | 1000 |
| `respectRobots` | 遵守 robots.txt | `true` |
| `followNofollow` | 跟 `rel=nofollow` 的連結 | `false` |
| `filter` | 內容過濾條件（見下面），不合的頁面不收，但連結照樣跟 | 無 |

有 `--state` 時，爬到一半中斷可以再跑同一個指令接著爬，輸出會附加到同一個檔案（建索引時同網址以後面的為準）。

### 過濾條件

爬的時候（設定檔的 `filter`）、事後（`filter` 指令）或建索引時（`index --filter`）都能用同一份條件過濾文件：

```sh
leansearch filter config/filter-lean.json pages.jsonl -o kept.jsonl --verbose
leansearch index pages.jsonl -o idx --filter config/filter-lean.json
```

| 欄位 | 意思 |
|---|---|
| `minChars` / `maxChars` | 標題 + 內文的字數下限 / 上限 |
| `mustContainAny` | 至少出現其中一個詞（比對斷詞後的結果，不分大小寫） |
| `mustContainAll` | 每個詞都要出現 |
| `mustNotContain` | 出現任何一個就不收 |
| `include` / `exclude` | 網址樣式 |
| `languages` | 頁面語言（`<html lang>`，`zh` 也接受 `zh-TW`） |
| `tagsAny` | 至少有其中一個標籤 |
| `meta` | `meta` 欄位要符合樣式，例如 `{"language": "Lean"}` |
| `metaMin` | `meta` 數值下限，例如 `{"stars": 10}` |

範例：`config/filter-lean.json`（只留跟 Lean 有關的頁面）、`config/github-lean-web.json`（從 GitHub topic 頁爬 Lean 專案的網頁，沒實際跑過；要收 GitHub 的 repo 建議用下面的 `github` 指令）。

### GitHub 轉接器

用 GitHub 搜尋 API 列出 repo，再從 raw.githubusercontent.com 抓 README 和 `lean-toolchain`：

```sh
export GITHUB_TOKEN=...          # 沒有也能跑，只是搜尋每分鐘只能 10 次
leansearch github config/github-lean.json -o repos.jsonl --state gh-state.json
leansearch index repos.jsonl -o idx --body summary
leansearch search -i idx lean4 tactic
```

每個 repo 一份文件：`id` 是 `github:owner/name`，標題是 `owner/name`，內文是描述加 README，
標籤是 topics 和語言，`meta` 有 `stars`、`forks`、`license`、`pushedAt`、`lean`（`"4"`、`"3"` 或空的）、`toolchain` 等。

| 欄位 | 意思 | 預設 |
|---|---|---|
| `query` | GitHub 搜尋語法，例如 `language:Lean`、`topic:lean4 stars:>=10` | 必填 |
| `createdFrom` / `createdTo` | 建立日期範圍（`createdTo` 空的話是今天） | 2008-01-01 / 今天 |
| `maxRepos` | 最多收幾個 | 不限 |
| `fetchReadme` / `readmeMaxChars` | 抓 README、最多留幾個字元 | `true` / 100000 |
| `detectLean` | 看 `lean-toolchain` / `leanpkg.toml` 判斷 Lean 4 或 3 | `false` |
| `skipForks` / `skipArchived` | 略過 fork / 封存的 repo | `true` / `false` |
| `concurrency` | 同時抓幾個 repo 的 README | 4 |
| `searchDelayMs` | 兩次搜尋的間隔 | 2100 |
| `filter` | 過濾條件，例如 `{"meta": {"lean": "4"}}` 只留 Lean 4 | 無 |

GitHub 一個查詢最多給 1000 筆，超過時程式會把建立日期的範圍對半切，直到每段不超過 1000 筆。
被限速時會等一會再試。`--state` 每處理完一頁存一次，中斷後再跑同一個指令就接著做
（中斷那一頁可能有幾筆重複寫進輸出檔，建索引時同 id 以後面的為準）。

範例：`config/github-lean.json`（所有主要語言是 Lean 的 repo）、`config/github-lean4.json`（至少一顆星的 Lean 4 專案）。

### 增量更新

索引由幾個分段組成。新抓到的文件加成一個新分段，同 id 的舊文件自動作廢；也可以刪文件。
搜尋時用全部有效文件的統計算分，結果跟整個重建一樣。分段多了再合併：

```sh
# GitHub：只收某天以後有 push 的 repo，加進索引
leansearch github config/github-lean.json -o new.jsonl --since 2026-12-18
leansearch index new.jsonl -o idx --add --body none

# 網頁：用 ETag / Last-Modified 重新檢查爬過的頁面，只輸出有變的，不見的列進刪除清單
leansearch refresh pages.jsonl -o changed.jsonl --deleted gone.txt
leansearch index changed.jsonl -o idx --add --delete-file gone.txt

leansearch delete -i idx https://example.org/old-page   # 直接刪
leansearch compact -i idx                               # 合併成一個分段
```

合併直接用 postings，不需要原始 JSONL，所以「不留內文」的索引也能一直增量更新。
分段的內文存法不同時，合併後用留得最少的那種。v0.6 以前建的索引也能直接 `--add`。

### 查詢語法

| 寫法 | 意思 |
|---|---|
| `lean tactic` | 每個詞都要有；一份都沒有時改成有任一個詞就算（`--and` 不放寬、`--or` 一律任一個） |
| `tactic OR proof` | 兩個詞有一個就好（`AND` 可寫可不寫） |
| `+word` / `-word` | 一定要有 / 有就不要 |
| `"proof assistant"`、`-"a b"` | 片語：要連在一起出現 / 有這個片語就不要 |
| `title:sat`、`tag:logic` | 詞要出現在標題 / 標籤 |
| `site:github.com` | 網址主機是它或它的子網域 |
| `stars:>=100`、`lean:4`、`license:apache*` | `meta` 欄位：數字可用 `> >= < <= =`，字串不分大小寫、可用 `*` |

```sh
leansearch search -i idx '"category theory"' lean:4
leansearch search -i idx tactic -mathlib4 'stars:>=200'
leansearch search -i idx --boost stars=0.3 theorem prover   # 星數多的往前
leansearch search -i idx 'lean:4' --boost stars             # 只有條件：依星數排
```

排名先算 BM25F（標題 3、標籤 2、內文 1），再對前 100 名讀出文件做第二輪：
片語整段出現 ×1.3、查詢詞在內文中靠得越近加分越多（最多 ×1.3）、
`--boost 欄位=權重` 再乘上 1 + 權重 × log10(1 + 值)。
片語和詞距要看內文（只看前 5000 個字，更後面才出現的片語不排除也不加分）；`--body none` 的索引只能看標題和 `meta.description`，片語找不到時不排除也不加分。
`>` `<` 在 shell 裡要加引號。

### HTTP 搜尋 API

```sh
leansearch serve -i idx --port 8080
curl 'http://127.0.0.1:8080/search?q=sat+solver&n=5&boost=stars=0.3'
curl 'http://127.0.0.1:8080/doc?id=github:leanprover/lean4'
curl 'http://127.0.0.1:8080/export?q=lean:4&max=100&boost=stars'   # 給 rupm 的 JSONL
leansearch export -i idx -o packages.jsonl --boost stars           # 同上，命令列版
```

瀏覽器打開 `http://127.0.0.1:8080/` 就是搜尋頁。索引用 `--add` 或 `compact` 更新後伺服器會自動換新：Linux 上用 inotify 在背景監看（約 0.2 秒後換新，`--no-watch` 關掉），其他平台在每個請求檢查索引檔的修改時間。

Linux 上伺服器用 epoll 和固定數量的工作執行緒（`--workers N`，預設是核心數）；`--net uv` 或其他平台用 Lean 內建的 libuv，
每個連線一個執行緒。4 核心、37,800 份文件時，epoll 版的 `/stats` 每秒約 65,000 次（libuv 約 4,100 次），
`/search?q=tactic` 約 620 次（libuv 約 390 次）。
路徑、參數和匯出格式見 [`doc/api.md`](doc/api.md)。

也可以不建索引，直接搜 JSONL（小資料用）：

```sh
leansearch search data/sample.jsonl lean proof search
leansearch search data/sample.jsonl -n 3 搜尋引擎
leansearch search data/sample.jsonl --json crawler robots
leansearch stats data/sample.jsonl
leansearch tokenize "Nat.add_comm 證明自然數"
```

### 效能

`bench -i 索引` 量開索引和一組查詢的時間與記憶體（`--queries 檔案` 換成自己的查詢，一行一個）：

```sh
leansearch bench -i idx -r 3
```

實測（2026-12-18，建索引是 v1.6、查詢是 v2.2，雲端 Linux 容器，4 核心；查詢是單執行緒）。真實資料是 1,260 個至少 10 顆星的 Lean repo，
大量資料是把它複製 30 份、改掉 id 的 37,800 份文件（約等於 GitHub 上所有主要語言是 Lean 的 repo 數）：

| 資料 | `--body` | 索引大小 | 建索引 | 建索引記憶體 | 查詢平均 | 中位數 | p95 |
|---|---|---|---|---|---|---|---|
| 1,260 repo | `full` | 15 MB | 0.64 秒 | 230 MB | 11 ms | 11 ms | 44 ms |
| 37,800 份 | `full` | 399 MB | 12.2 秒 | 460 MB | 11.5 ms | 12 ms | 21 ms |
| 37,800 份 | `summary` | 76 MB | 10.5 秒 | 420 MB | 7.2 ms | 6.7 ms | 15 ms |
| 37,800 份 | `none` | 65 MB | 10.7 秒 | 430 MB | 8.4 ms | 7.4 ms | 16 ms |

- 建索引預設用全部核心，`--jobs N` 可以指定執行緒數；`--jobs 1` 時 37,800 份 `summary` 約 25 秒、310 MB。
- 查詢時的記憶體約 80–120 MB，不隨資料量成比例增加（索引留在磁碟上，只讀用到的分片，文件只讀用到的那一行）。
- 只有條件沒有詞的查詢（例如 `lean:4 'stars:>=100'`）要看過每一份文件的 meta，
  v1.5 起改讀 `cols/` 欄位檔，37,800 份約 16 ms（以前要解析每份文件，約 0.25 秒）。
- 建索引時一塊一塊讀 JSONL，不把整批文件留在記憶體；postings 直接存成編碼好的位元組。
  也可以分批 `--add`（每批 9,450 份約 350 MB、4 秒），之後再 `compact`（37,800 份約 230 MB、4.4 秒）。

索引格式見 `doc/format.md`。

## 程式結構

| 檔案 | 內容 |
|---|---|
| `LeanSearch/Tokenize.lean` | 分詞：英數字轉小寫切詞，中日韓文字切單字加雙字 |
| `LeanSearch/Doc.lean` | 文件格式與 JSONL 讀取 |
| `LeanSearch/Index.lean` | 倒排索引、BM25（標題與標籤加權） |
| `LeanSearch/Snippet.lean` | 搜尋結果摘要與命中標示 |
| `LeanSearch/Binary.lean` | varint、字串編碼、FNV-1a 雜湊 |
| `LeanSearch/Store.lean` | 磁碟索引格式（分片詞典、文件塊與位置檔、內文另存、內文存放模式） |
| `LeanSearch/Url.lean` | URL 解析、正規化、相對網址 |
| `LeanSearch/Html.lean` | HTML 轉文字，抓標題、描述、連結、robots 標記 |
| `LeanSearch/Fetch.lean` | 用 curl 抓網頁，回應轉成文件 |
| `LeanSearch/Glob.lean` | 網址樣式的 `*`、`?` 比對 |
| `LeanSearch/Robots.lean` | robots.txt 解析與判斷 |
| `LeanSearch/Crawler.lean` | 爬蟲：佇列、條件、禮貌延遲、存檔續爬 |
| `LeanSearch/Filter.lean` | 內容過濾條件 |
| `LeanSearch/GitHub.lean` | GitHub 轉接器：搜尋 API、切日期範圍、README、Lean 版本 |
| `LeanSearch/Segments.lean` | 分段索引：新增分段、刪除、跨分段搜尋、合併 |
| `LeanSearch/Par.lean` | 平行處理：把工作切段分給多個核心（`Task`） |
| `LeanSearch/Build.lean` | 串流建索引：分塊讀 JSONL、背景合併 postings |
| `LeanSearch/Columns.lean` | meta 欄位檔：條件和加權用的欄位另存，不必解析文件 |
| `LeanSearch/Refresh.lean` | 用條件請求重新檢查爬過的頁面 |
| `LeanSearch/Query.lean` | 查詢語法、條件過濾、片語與詞距加分、meta 加權 |
| `LeanSearch/Server.lean` | HTTP 伺服器（Linux 用 epoll 工作執行緒，其他平台用 libuv）、`/search` `/doc` `/export` `/stats`、匯出格式 |
| `LeanSearch/Net.lean` | `c/sys.c` 的 Lean 介面：監聽、epoll、非阻塞讀寫、核心數 |
| `LeanSearch/Watch.lean` | 用 inotify 監看索引目錄，有變動就呼叫重新開索引 |
| `LeanSearch/ReadAt.lean` | 用 `pread` 只讀檔案的一段（取文件時只讀那一行） |
| `c/sys.c` | 系統呼叫：`pread`（所有 Unix）、epoll、accept4、recv、send、inotify（Linux）；其他平台只有空殼 |
| `tests/fixtures/site/` | 測試用的本機假網站 |
| `Main.lean` | 命令列工具 |
| `Tests.lean` | 測試 |
| `lakefile.lean` | 建置設定（含用系統 C 編譯器編 `c/sys.c`） |
