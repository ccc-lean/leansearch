# 變更紀錄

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
