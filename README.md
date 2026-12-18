# leansearch

用 Lean 4 寫的通用搜尋引擎，包含爬蟲、索引和搜尋。

引擎本身是通用的，可以收任何網站或文件；用爬蟲條件和過濾條件設定，就能只收例如 GitHub 上的 Lean 專案。
規劃見 [doc/roadmap.md](doc/roadmap.md)，各版變更見 [CHANGELOG.md](CHANGELOG.md)。

## 建置

需要 Lean 4（版本見 `lean-toolchain`）。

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

範例：`config/filter-lean.json`（只留跟 Lean 有關的頁面）、`config/github-lean.json`（從 GitHub topic 頁爬 Lean 專案，只收 repo 首頁）。GitHub 的網頁爬法這裡還沒實際跑過；v0.6 會改用 GitHub API，比爬網頁可靠。

也可以不建索引，直接搜 JSONL（小資料用）：

```sh
leansearch search data/sample.jsonl lean proof search
leansearch search data/sample.jsonl -n 3 搜尋引擎
leansearch search data/sample.jsonl --json crawler robots
leansearch stats data/sample.jsonl
leansearch tokenize "Nat.add_comm 證明自然數"
```

## 程式結構

| 檔案 | 內容 |
|---|---|
| `LeanSearch/Tokenize.lean` | 分詞：英數字轉小寫切詞，中日韓文字切單字加雙字 |
| `LeanSearch/Doc.lean` | 文件格式與 JSONL 讀取 |
| `LeanSearch/Index.lean` | 倒排索引、BM25（標題與標籤加權） |
| `LeanSearch/Snippet.lean` | 搜尋結果摘要與命中標示 |
| `LeanSearch/Binary.lean` | varint、字串編碼、FNV-1a 雜湊 |
| `LeanSearch/Store.lean` | 磁碟索引格式（分片詞典、文件塊、內文存放模式） |
| `LeanSearch/Url.lean` | URL 解析、正規化、相對網址 |
| `LeanSearch/Html.lean` | HTML 轉文字，抓標題、描述、連結、robots 標記 |
| `LeanSearch/Fetch.lean` | 用 curl 抓網頁，回應轉成文件 |
| `LeanSearch/Glob.lean` | 網址樣式的 `*`、`?` 比對 |
| `LeanSearch/Robots.lean` | robots.txt 解析與判斷 |
| `LeanSearch/Crawler.lean` | 爬蟲：佇列、條件、禮貌延遲、存檔續爬 |
| `LeanSearch/Filter.lean` | 內容過濾條件 |
| `tests/fixtures/site/` | 測試用的本機假網站 |
| `Main.lean` | 命令列工具 |
| `Tests.lean` | 測試 |
