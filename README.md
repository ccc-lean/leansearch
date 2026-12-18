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

實測（2026-12-18，v1.1，雲端 Linux 容器，單執行緒）。真實資料是 1,260 個至少 10 顆星的 Lean repo，
大量資料是把它複製 30 份、改掉 id 的 37,800 份文件（約等於 GitHub 上所有主要語言是 Lean 的 repo 數）：

| 資料 | `--body` | 索引大小 | 建索引 | 建索引記憶體 | 查詢平均 | 中位數 | p95 |
|---|---|---|---|---|---|---|---|
| 1,260 repo | `full` | 15 MB | 1.2 秒 | 168 MB | 15 ms | 15 ms | 57 ms |
| 37,800 份 | `full` | 392 MB | 30 秒 | 1.5 GB | 40 ms | 26 ms | 274 ms |
| 37,800 份 | `summary` | 69 MB | 31 秒 | 1.5 GB | 29 ms | 15 ms | 243 ms |
| 37,800 份 | `none` | 57 MB | 27 秒 | 1.5 GB | 30 ms | 13 ms | 280 ms |

- 查詢時的記憶體約 80–120 MB，不隨資料量成比例增加（索引留在磁碟上，只讀用到的分片和文件塊）。
- 最慢的是只有條件沒有詞的查詢（例如 `lean:4 'stars:>=100'`），要看過每一份文件的 meta，37,800 份約 0.3 秒；
  內文另外存，所以這種查詢不會讀到內文。
- 建索引時整批文件都在記憶體裡。記憶體不夠時分批 `--add`（每批 9,450 份約 450 MB），
  需要時再 `compact`（37,800 份約 1.2 GB、5 秒）。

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
| `LeanSearch/Refresh.lean` | 用條件請求重新檢查爬過的頁面 |
| `LeanSearch/Query.lean` | 查詢語法、條件過濾、片語與詞距加分、meta 加權 |
| `LeanSearch/Server.lean` | HTTP 伺服器（libuv TCP）、`/search` `/doc` `/export` `/stats`、匯出格式 |
| `tests/fixtures/site/` | 測試用的本機假網站 |
| `Main.lean` | 命令列工具 |
| `Tests.lean` | 測試 |
