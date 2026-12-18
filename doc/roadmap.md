# leansearch 規劃書

用 Lean 4 寫的通用搜尋引擎，包含自己的爬蟲、索引和搜尋。
引擎本身是通用的（任何網站、任何文件），用「爬蟲條件」和「過濾條件」設定檔，
就能把範圍限定成例如「只收 GitHub 上的 Lean 專案」。

這份規劃隨時可以改。每一版都是一個小版本號，做完就 commit、推上 main（目前不打 tag），附測試。

## 設計原則

- 全部用 Lean 4 寫，不依賴外部 Lean 套件（只用 Lean 核心與 Std）。
- 網路存取透過系統的 `curl` 子行程（Lean 核心沒有 HTTP client），之後若 Std 有穩定的 HTTP 再換。
- 空間預算：整個索引加文件庫要放得進約 1 GB。以 GitHub 上約 3.7 萬個 Lean repo 的 README 估算，原文約 200 MB，壓縮後的索引應在 300 MB 以內。
- 文件的通用格式是 JSONL（一行一份文件），爬蟲、GitHub 轉接器、匯入工具都輸出這個格式，索引器只吃這個格式。
- 測試不依賴網路：爬蟲用本機假網站（fixtures）測，連網只做煙霧測試。

## 架構

```
來源 ──> 文件 JSONL ──> 索引器 ──> 索引檔 ──> 搜尋（CLI / HTTP API）
 │
 ├─ 網頁爬蟲（frontier、robots.txt、禮貌延遲、爬蟲條件）
 ├─ GitHub 轉接器（repo 名稱、描述、topics、stars、README）
 └─ 本機檔案匯入
```

文件欄位：`id`、`url`、`title`、`body`，加上可選的 `tags`、`meta`（例如 stars、語言）。

## 版本

### v0.1 核心：分詞、倒排索引、BM25 搜尋 ✅
- 分詞器：英數字轉小寫切詞；中日韓文字切成單字加雙字（bigram）。
- 讀入文件 JSONL，建立記憶體內的倒排索引。
- BM25 排名，標題欄位加權。
- CLI：`leansearch search <docs.jsonl> <查詢>`，顯示前 N 筆結果和摘要。
- 單元測試（分詞、索引、排名）。

### v0.2 磁碟索引格式 ✅
- 二進位索引檔：詞典排序、postings 用 varint 加差值編碼。
- 文件庫（doc store）分開存，搜尋時只讀需要的文件。
- CLI：`leansearch index <docs.jsonl> -o <dir>`、`leansearch search -i <dir> <查詢>`。
- 量測索引大小與建索引速度。

### v0.3 抓取與 HTML 解析 ✅
- 用 `curl` 抓網頁（逾時、大小上限、User-Agent、回應碼、Content-Type）。
- HTML 轉純文字、抓 `<title>`、meta description、連結。
- URL 正規化（相對路徑、`#` 片段、大小寫、預設埠）。
- 建索引時可選內文存全文、只存摘要或不存（使用者要求，2026-12-18 加入）。

### v0.4 爬蟲 ✅
- frontier（廣度優先、深度上限、頁數上限）、已看過的 URL 去重。
- robots.txt 解析與遵守、每個主機的禮貌延遲。
- 爬蟲條件設定檔：起始網址、允許的主機、URL 包含／排除樣式（glob）。
- 爬到一半可中斷、可續爬（狀態存檔）。
- 用本機假網站測試。

### v0.5 過濾條件與設定檔 ✅
- 內容過濾：最短長度、必須包含的詞、排除的詞、語言、Content-Type。
- 設定檔範例：通用網站、單一網站、「只收 GitHub 上的 Lean 專案」。

### v0.6 GitHub 轉接器 ✅
- 透過 GitHub API 列出 repo（例如 `language:Lean`、topic `lean4`），抓名稱、描述、topics、stars、README。
- 支援 token（環境變數）、遵守 rate limit、可續抓。
- 用 `lakefile` / `lean-toolchain` 區分 Lean 4 與 Lean 3。
- 輸出標準文件 JSONL，交給索引器。
- 實測 1,260 個至少 10 顆星的 Lean repo：全文 14.3 MB、只留摘要 3.2 MB、不留內文 2.8 MB；照比例推估全部 3.7 萬個，全文不超過約 400 MB，不留內文約 80 MB 以內（星數少的 repo README 通常較短）。

### v0.7 增量更新 ✅
- 多個索引段（segments）與合併、刪除文件。
- 重爬時用 ETag / Last-Modified 跳過沒變的頁面。
- GitHub：`--since` 只收某天以後有 push 的 repo。

### v0.8 查詢語法與排名 ✅
- 查詢語法：`AND`、`OR`、`-排除`、`"片語"`、`欄位:詞`（如 `title:`、`tag:`）。
- 片語與詞距加分；GitHub stars 等先驗分數。

### v0.9 HTTP 搜尋 API ✅
- 小型 HTTP 伺服器，`/search?q=` 回傳 JSON。
- 匯出格式可餵給 rupm 網站。

### v1.0 穩定版 ✅
- 效能測試與記憶體量測、文件、格式穩定化。

## v1.x 跨平台效能（2026-12-18 規劃）

v1.0 用 callgrind 量過時間花在哪（1,260 repo 的索引，16 個查詢；建同一份索引）：

| 工作 | 熱點 | 占比 |
|---|---|---|
| 查詢 | 第二輪把內文切成字（`wordUnits`），找片語和詞距 | 59% |
| 查詢 | 讀文件時解析 JSON（`Json.parse`） | 29% |
| 查詢 | 讀分片、解 postings（含 varint） | 2% |
| 建索引 | 分詞（`tokenize`，其中 `String.toList` 就占 11%） | 54% |
| 建索引 | 讀 JSONL 解析 JSON | 20% |
| 建索引 | 寫索引檔 | 10% |

所以先做占比大的，不靠任何作業系統專屬功能：

### v1.1 分詞與片語比對加速 ✅
- 分詞和 `wordUnits` 改成直接掃 UTF-8，不轉成字元串列。
- 第二輪不再把整段內文切成字串陣列，只記下查詢詞出現的位置，用位置判斷片語和詞距。

### v1.2 快速 JSON 解析 ✅
- 自己寫文件 JSONL 的解析器（直接掃位元組），讀文件塊和建索引都用它；`meta` 仍然是任意 JSON。
- 結果：讀 JSONL 快 2.8 倍，建索引記憶體 1.5 → 1.4 GB。只有條件的查詢只快約 15%（37,800 份約 0.25 秒），
  時間現在花在替每份文件建 `meta` 物件，要靠下面的 v1.6 才能再降。

### v1.3 平行建索引
- 用 Lean 的 `Task` 把分詞分給多個核心，再合併 postings；`--jobs N` 指定執行緒數，預設用全部核心。

### v1.4 低記憶體建索引與合併
- 建索引時分批寫暫存分段，再逐分片合併，不必把整批 postings 留在記憶體；`compact` 也改成逐分片合併。
- 目標：3.7 萬份文件建索引的記憶體從 1.5 GB 降到 500 MB 以下。

### v1.5 mmap 索引
- 分片、文件塊、位置檔改用 mmap（POSIX `mmap`，Windows `MapViewOfFile`，其他平台照舊讀檔），用 Lean 隨附的 C 編譯器編一個小 C 檔，不加外部依賴。
- 量冷啟動、查詢延遲和多個 process 共用時的記憶體；沒有明顯好處就預設關掉，留選項。

### v1.6 meta 欄位檔
- 建索引時把常用來過濾和加權的 `meta` 欄位（數字、短字串）另存成一個小的二進位欄位檔，
  只有條件的查詢直接讀它，不必解析每份文件；沒有欄位檔的舊索引照舊讀文件。
- 目標：37,800 份的條件查詢從 0.25 秒降到 50 ms 以下。

### 不做的
- SIMD 解 varint：postings 解碼只占查詢時間 2%，做了也看不出差別。
- jemalloc：Lean 執行環境有自己的配置器（mimalloc）。

## v2.x Linux 專屬

只在 Linux 上編進去，其他平台走 v1.x 的做法。

### v2.0 epoll HTTP 伺服器
- Linux 上用 epoll 加固定數量的工作執行緒，取代 libuv 每連線一個執行緒；量高並發時的吞吐和尾延遲。

### v2.1 inotify 熱更新
- 用 inotify 監看索引目錄，有變才重新開索引，取代每個請求檢查檔案時間。

### v2.2 大頁與記憶體建議
- mmap 的索引加 `madvise`（`MADV_RANDOM`、`MADV_WILLNEED`、透明大頁），量大索引（405 MB 全文）的查詢延遲。
- NUMA 綁定：只有多 NUMA 節點的機器才有意義，測試機只有一個節點，先不做，留到有機器量測時。

### 不做的
- io_uring：查詢是隨機讀小塊，mmap 已經夠；爬蟲受網路限制。
- sendfile / splice：搜尋回應很小，用不到。

## 目前狀態

見 `CHANGELOG.md`。
