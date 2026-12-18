# 變更紀錄

## v1.4.0 (2026-12-18)

低記憶體建索引與合併（純 Lean，不靠作業系統功能）。

- `index` 改成串流：第一遍一塊一塊讀 JSONL（每塊約 32 MB），只記下每份文件的 id 和是否通過過濾；
  第二遍再讀一次，每塊分給多個核心分詞，文件直接寫進文件塊，不把整批文件留在記憶體。
- postings 不再一筆一個物件，建的時候就直接編碼成位元組接起來（每個詞一段），
  依詞的雜湊分成幾份，在背景執行緒依序合併，跟下一塊的分詞同時進行。
- `compact` 也改成逐分片合併編碼好的 postings，不必先把所有分段讀成 postings 物件。
- 索引和 v1.3 逐位元組相同（`full`、`summary`、`none`、`--jobs 1` 和 `--add` 加 `compact` 都比對過）。
- 37,800 份文件建索引（4 核心）：記憶體 1.6 GB → 450–470 MB，時間 10–10.6 秒 → 10.7–12.2 秒；
  `--jobs 1` 1.4 GB → 310 MB。`compact` 1.0 GB、5.5 秒 → 230 MB、4.4 秒；
  每批 9,450 份的 `--add` 580 MB → 320–370 MB。
- 搜尋、`stats`、`serve` 直接讀 JSONL（不經索引目錄）時仍會整批載入記憶體。

## v1.3.0 (2026-12-18)

平行建索引（純 Lean 的 `Task`，不靠作業系統功能）。

- 新選項 `--jobs N`（`index`、`compact`）：用幾個執行緒，預設用全部核心；`--jobs 1` 和以前一樣依序做。
- 平行做的部分：讀 JSONL（依行切段解析）、分詞和建 postings（每段各建一份，再依段的順序接起來）、
  文件塊轉成 JSON、分片排序和編碼。每個詞的 postings 仍依文件編號排好，
  所以索引和 v1.2 逐位元組相同（`full`、`summary`、`none` 和 `--add` 加 `compact` 都比對過）。
- posting 的欄位次數直接放在 posting 裡，每筆少配置一個物件。
- 建好的索引不在程式結束前逐筆釋放（上千萬筆要好幾秒），交給作業系統一次收回。
- 摘要模式只走內文的前 300 個字，不再把整篇內文轉成字元串列。
- 37,800 份文件建索引（4 核心）：`summary` 30 → 10 秒，`full` 28 → 10.6 秒，`none` 26 → 10.3 秒；
  1,260 個 repo 1.0 → 0.75 秒。代價是記憶體 1.4 → 1.6 GB（各段各有一份 postings），留給 v1.4 處理。

## v1.2.0 (2026-12-18)

快速 JSON 解析（純 Lean）。

- 新的 `FastJson`：直接掃位元組解析 JSON，用 `USize` 迴圈找字串結尾；
  遇到少見的寫法（指數、代理對、重複的鍵、很深的巢狀、任何錯誤）交回 `Lean.Json.parse`，
  所以接受的輸入和結果都和原本一樣。
- 讀 JSONL 不再先把整個檔案轉成字串再切行：37,800 份（371 MB）從 6.0 秒降到 2.1 秒；
  某一行不是合法的 UTF-8 時只有那一行出錯，不會整個檔案讀不進來。
- 寫文件塊直接寫位元組（`Doc.toLine`），輸出和以前逐位元組相同，索引格式不變。
- 建索引記憶體 1.53 → 1.37 GB；1,260 個 repo 的查詢平均 15.0 → 13.7 ms，p95 57 → 49 ms。
- 只有條件的查詢（37,800 份）約快 15%，仍約 0.25 秒，留給 v1.6 的 meta 欄位檔。

## v1.1.0 (2026-12-18)

分詞與片語比對加速（純 Lean，不靠作業系統功能）。

- 分詞直接掃 UTF-8 位元組，不再轉成字元串列；英數字只在需要時才產生字串，比對用 FNV 雜湊。
  分詞結果和 v1.0 完全一樣（2,652 段文字逐一比對）。
- 第二輪排名不再把內文切成字串陣列：一次掃過內文，只記下查詢用到的詞出現的位置，
  片語和詞距都用這些位置判斷。搜尋結果和 v1.0 完全一樣。
- 1,260 個 repo 的索引查詢平均 30.7 → 15.0 ms，p95 128 → 57 ms；
  37,800 份 summary 索引平均 41.9 → 29.2 ms，建索引 48 → 31 秒。

## v1.0.0 (2026-12-18)

穩定版：效能、記憶體量測與固定的索引格式。

- 索引格式 2（`doc/format.md`），之後的版本會繼續讀得懂；格式 1 的舊索引照樣能讀，`compact` 後轉成格式 2。
  - `docs.off`：每份文件在文件塊裡的位置，讀一份文件只解析那一行。
  - 內文另存 `body/`（`body.off`），條件過濾和排名第二輪只在需要片語或詞距時才讀內文。
  - 文件塊變小（full 32、summary 128、none 256 份），詞典分片數依詞數決定（每 2,000 詞一片）。
- 第二輪排名看前 100 名（原本 200），片語和詞距只看前 5,000 個字；片語在更後面時不排除也不加分。
- `bench -i 索引 [-r 次數] [--queries 檔]`：量開索引、查詢延遲（平均、中位數、p95）和記憶體。
- 1,260 個 repo 的索引查詢平均從 282 ms 降到 29 ms；37,800 份全文索引的條件查詢從 2.5 秒降到 0.3 秒。
- README 加上效能表。

## v0.9.0 (2026-12-18)

HTTP 搜尋 API。

- `serve -i 索引 [--port 8080] [--host 127.0.0.1]`：純 Lean 的 HTTP 伺服器（用 Lean 內建的 libuv TCP），每個連線一個執行緒。
- 路徑：`/search`（JSON，支援 `n`、`offset`、`mode`、`boost`）、`/doc?id=`、`/export`（JSONL）、`/stats`、`/health`，`/` 是不用 JavaScript 的搜尋頁。
- 索引目錄更新後自動重新開啟，不用重開伺服器。
- `export -i 索引 [-o 檔] [--max N] [--boost stars] [查詢]`：匯出 `leansearch-export/1` 格式的精簡 JSONL，給 rupm 之類的網站用。
- 只有條件沒有詞的查詢（例如 `lean:4 --boost stars`）會看過所有候選再排序。
- API 文件：`doc/api.md`。

## v0.8.0 (2026-12-18)

查詢語法與排名。

- 查詢語法：`OR`、`AND`、`+必要`、`-排除`、`"片語"`、`-"排除片語"`、`title:`、`tag:`、`site:`，以及 `meta` 欄位條件（`stars:>=100`、`lean:4`、`license:apache*`）。
- 預設每個詞都要有，一份都沒有時自動放寬成任一個詞（會標示出來）；`--and`、`--or` 可指定。
- 第二輪排名：片語整段出現加分、查詢詞靠得越近加分越多。
- `--boost stars=0.3`：依 `meta` 數值加權；只有條件沒有詞的查詢就依它排序。
- 記憶體索引和磁碟分段索引走同一套搜尋程式（`Searcher`），結果和分數相同。
- `--json` 的 `total` 改成符合詞條件的文件數，另加 `relaxed`。

## v0.7.0 (2026-12-18)

增量更新。

- 索引改成分段：目錄裡有 `index.json` 和 `seg-NNNNNN/`，每個分段是一個完整的小索引，另外多存 `ids.txt`。
- `index … --add [--delete-file 清單]`：加一個分段，同 id 的新文件蓋掉舊的，清單裡的 id 刪掉。
- `delete -i 索引 [id…] [--file 清單]`、`compact -i 索引`。
- 跨分段搜尋用全部有效文件的統計算 BM25，分數跟整個重建一樣；合併後的大小也跟重建一樣（1,255 個 repo 實測）。
- 合併直接重新編號 postings，不需要原始 JSONL；分段內文存法不同時用留得最少的。
- v0.6 以前的索引（只有 `meta.json`）可以直接開、`--add`、合併。
- 爬到的頁面在 `meta` 記下 `etag`、`lastModified`。
- `refresh <pages.jsonl> -o changed.jsonl --deleted gone.txt`：用條件請求重新檢查，304 或內容沒變就跳過，404/410/noindex 列進刪除清單。
- `github … --since 日期`：只收那天以後有 push 的 repo。
- 測試 317 個。

## v0.6.0 (2026-12-18)

GitHub 轉接器。

- `leansearch github <設定檔> -o <repos.jsonl> [--state <狀態檔>] [--max-repos N] [--query Q]`。
- 用 GitHub 搜尋 API 列 repo；一個查詢超過 1000 筆時把建立日期範圍對半切，直到每段不超過 1000 筆。
- 從 raw.githubusercontent.com 抓 README（試 `README.md`、`readme.md`、`README.org` 等）、`lean-toolchain`、`leanpkg.toml`，判斷 Lean 4 或 Lean 3。
- token 從環境變數讀（預設 `GITHUB_TOKEN`），只送給 API；被限速（403/429）或伺服器錯誤時等一會再試。
- 同時抓幾個 repo 的 README（`concurrency`，預設 4）。
- 狀態每頁存一次，可以接著跑；可套用過濾條件，例如只留 Lean 4。
- 設定檔範例：`config/github-lean.json`、`config/github-lean4.json`；v0.5 的網頁爬法範例改名為 `config/github-lean-web.json`。
- 實測 1,260 個至少 10 顆星的 Lean repo：同時抓 4 個時每秒約 2.4 個 repo；879 個 Lean 4、107 個 Lean 3、274 個根目錄沒有版本檔；索引全文 14.3 MB、只留摘要 3.2 MB、不留內文 2.8 MB。
- 測試 246 個（假的 GitHub API，不連網）。

## v0.5.0 (2026-12-18)

過濾條件與設定檔。

- `DocFilter`：字數上下限、必須出現的詞（任一 / 全部）、排除的詞、網址樣式、語言、標籤、`meta` 欄位樣式與數值下限；不收時回報原因。
- 爬蟲設定檔可加 `filter`：不合的頁面不收，但連結照樣跟。
- `leansearch filter <條件.json> <文件…> -o <輸出>`：事後過濾，印出收幾份、不收幾份與原因統計；`--verbose` 逐筆列出。
- `leansearch index … --filter <條件.json>`：建索引時順便過濾。
- 純文字 / Markdown 頁面也會抓連結（`[文字](網址)`、`<網址>`、裸網址）。
- 設定檔範例：`config/filter-lean.json`、`config/github-lean.json`（v0.6 改名為 `github-lean-web.json`）。
- 測試 195 個。

## v0.4.0 (2026-12-18)

爬蟲。

- `leansearch crawl <設定檔> -o <輸出.jsonl> [--state <狀態檔>] [--max-pages N]`。
- 廣度優先、看過的網址去重（網址先正規化）、深度與頁數上限、佇列上限。
- 爬蟲條件：允許的主機（樣式）、網址 include / exclude 樣式（`*`、`?`）。
- robots.txt：依 user-agent 選組、最長規則優先、`*` 與 `$`、Crawl-delay；robots.txt 4xx 視為全部允許，5xx 或連不上視為全部禁止。
- 禮貌延遲：同一主機兩次請求之間至少隔 `delayMs`（從上一個請求結束算起）。
- 頁面 meta robots：noindex 不收、nofollow 不跟連結；`rel=nofollow` 的連結預設不跟。
- 轉址後的網址也要符合條件，轉到看過的網址不重複收。
- 狀態存檔（每 20 頁和結束時），中斷後接著爬。
- `file://` 網址可以爬（測試用本機假網站）。
- 測試 174 個，爬蟲用假網站、假時鐘測，不連網；另有一個用 curl 爬本機假網站的測試。

## v0.3.0 (2026-12-18)

抓網頁與 HTML 解析，加上內文存放選項。

- `Url`：解析與正規化（小寫、去預設埠、去 `#`、處理 `.`/`..`）、相對網址解析；只收 http、https、file。
- `Html`：HTML 轉純文字（去掉 script、style、註解、noscript 等），抓 `<title>`、meta description、meta robots（noindex/nofollow）、canonical、`<base>`、連結（含 `rel=nofollow`），解開 HTML 實體。
- `Fetch`：用 `curl` 抓網頁（逾時、大小上限、轉址上限、User-Agent、額外標頭），回應轉成文件；不合法的 UTF-8 不會讓程式出錯。抓取函式可替換，測試用假的不連網。
- CLI：`fetch <網址> [--links] [--json]`、`extract <檔案.html> [--base 網址]`。
- `index --body full|summary|none`：內文存全文、只存開頭 300 字、或不存。倒排索引都用全文建，搜尋結果一樣。`--body none` 時摘要改用 meta 裡的 description。
- 測試 126 個。

量測（同一組 2 萬份合成文件，JSONL 28 MB）：

| `--body` | 文件庫 | 索引 | 合計 |
|---|---|---|---|
| full | 29.6 MB | 11.1 MB | 40.8 MB |
| summary | 7.8 MB | 11.1 MB | 18.9 MB |
| none | 1.7 MB | 11.1 MB | 12.8 MB |

## v0.2.0 (2026-12-18)

磁碟索引格式。

- `leansearch index <docs.jsonl…> -o <目錄>`：建索引存檔；多個 JSONL 檔同 id 時以後面的為準。
- `leansearch search -i <目錄>`、`leansearch stats -i <目錄>`。
- 格式（見 `LeanSearch/Store.lean` 開頭）：詞典依雜湊分片，postings 用 varint 和差值編碼，只出現在內文的 posting 通常只佔 2 個位元組；文件原文每 256 份一塊。
- 搜尋時只讀查詢詞所在的分片和結果所在的文件塊。
- postings 改存各欄位的次數，權重在搜尋時才套用，改權重不必重建索引。
- 測試增加到 69 個，包含磁碟索引和記憶體索引的結果必須一致。

量測（2 萬份合成文件，JSONL 共 29 MB）：建索引 4.2 秒；索引 41 MB，其中 postings 11 MB、文件原文 29 MB；一次搜尋 0.06 秒（v0.1 是 8 秒）。

## v0.1.0 (2026-12-18)

核心：分詞、倒排索引、BM25 搜尋。

- 分詞器：英數字轉小寫，`.`、`_` 與標點都切開；全形英數字轉半形；中日韓文字切單字加雙字；`ℕ`、`α` 這類符號保留成詞。
- 讀 JSONL 文件（`id`、`url`、`title`、`body`、`tags`、`meta`），壞掉的行會略過並回報行號。
- 記憶體內倒排索引，BM25 排名（k1=1.2、b=0.75），標題權重 3、標籤權重 2。
- 搜尋結果摘要，命中的詞用【】標出。
- CLI：`search`（可 `-n`、`--json`）、`stats`、`tokenize`、`version`。
- 36 個測試。

已知限制：每次搜尋都要重建索引。2 萬份、共 29 MB 的合成文件，一次搜尋約 8 秒，v0.2 改成存檔的索引後解決。
