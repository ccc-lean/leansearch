# HTTP 搜尋 API

```sh
leansearch serve -i idx                       # http://127.0.0.1:8080/
leansearch serve -i idx --host 0.0.0.0 --port 9000 --quiet
```

伺服器只收 `GET` 和 `HEAD`，每次回應後關閉連線，回應都帶 `Access-Control-Allow-Origin: *`，
所以網頁可以直接用 `fetch` 呼叫。索引目錄有變（`index --add`、`delete`、`compact`）時會自動重新開啟索引，
不用重開伺服器：Linux 上在背景監看（約 0.2 秒後換新），其他平台或 `--no-watch` 時在下一個請求檢查。
只支援 IPv4 位址。Linux 上用 epoll 和 `--workers N` 個工作執行緒（預設是核心數），`--net uv` 改用 libuv。

## `GET /search`

| 參數 | 說明 | 預設 |
|---|---|---|
| `q` | 查詢，語法見 README「查詢語法」 | 必填 |
| `n` | 回傳幾筆（最多 100） | 10 |
| `offset` | 從第幾筆開始（最多 1000） | 0 |
| `mode` | `auto`、`and`、`or` | `auto` |
| `boost` | `stars` 或 `stars=0.3,forks=0.1` | 無 |

```json
{"query":"sat solver","total":17,"relaxed":false,"offset":0,"count":10,"tookMs":12,
 "hits":[{"id":"github:leanprover/leansat","url":"https://github.com/leanprover/leansat",
          "title":"leanprover/leansat","score":11.2,"snippet":"…verified 【SAT】 【solver】…",
          "tags":["lean"],"meta":{"stars":120,"lean":"4"}}]}
```

- `total`：符合詞的條件的文件數（`meta`、`site:`、片語條件在排名的第二輪才檢查，不算在內）。
- `relaxed`：沒有文件包含全部的詞，改用「有任一個詞」。
- `snippet` 裡命中的詞用 `【】` 標出。

## `GET /doc?id=…`

回傳整份文件（`id`、`url`、`title`、`body`、`tags`、`meta`），找不到回 404。
`--body none` 建的索引沒有 `body`。

## `GET /export?q=…&max=1000&boost=stars`

一行一筆的 JSONL（`application/x-ndjson`），格式 `leansearch-export/1`，給 rupm 之類的網站用。
`q` 可以留空，匯出全部；`max` 最多 100000。命令列版本：

```sh
leansearch export -i idx -o packages.jsonl --boost stars          # 全部，依星數排
leansearch export -i idx --max 200 'lean:4' 'stars:>=10'           # 印到標準輸出
```

每一筆的欄位（沒有的值是 `null`）：

| 欄位 | 來源 |
|---|---|
| `id`、`url`、`title`、`tags` | 文件本身 |
| `description` | `meta.description`，沒有的話取內文前 300 字 |
| `stars`、`forks`、`lean`、`toolchain`、`license` | `meta` 同名欄位 |
| `updated` | `meta.pushedAt` |
| `score` | 這次匯出的排名分數 |

## `GET /stats`

```json
{"numDocs":1261,"segments":2,"deleted":0,"body":"full","numTerms":[84816,2]}
```

## `GET /health`

回傳純文字 `ok`。

## `GET /`

簡單的搜尋頁（HTML，不用 JavaScript），`/?q=…&offset=…` 直接顯示結果。

## 錯誤

錯誤回應是 `{"error":"說明"}`，狀態碼 400（參數不對）、404、405（不是 GET/HEAD）、413（請求開頭超過 16 KB）、500。
