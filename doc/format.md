# 索引格式（v1.0）

v1.0 起索引格式固定：之後的版本會繼續讀得懂這裡寫的格式，要改格式時會加版本號，並保留讀舊格式的程式。

## 目錄

```
idx/
  index.json            分段清單
  seg-000001/           一個分段（完整的小索引）
  seg-000002/
```

`index.json`（`format` 目前是 2）：

```json
{"format": 2, "next": 3,
 "segments": [{"name": "seg-000001", "deletes": []},
              {"name": "seg-000002", "deletes": ["github:a/b"]}]}
```

- 分段依序套用：後面分段裡的 id 蓋掉前面分段的同 id 文件，`deletes` 刪掉前面分段的這些 id。
- `name` 是空字串的分段只刪不加。
- v0.6 以前的目錄沒有 `index.json`，根目錄本身就是唯一的分段。

## 分段

```
meta.json            格式版本、文件數、詞數、分片數、每塊文件數、內文存法、欄位總長度
docs.bin             每份文件的欄位長度
ids.txt              每份文件的 id，一行一個 JSON 字串
terms/NNNN.bin       詞典與 postings，依詞的 FNV-1a 雜湊分片
docs/NNNNN.jsonl     文件（不含內文），一行一份
docs.off             每份文件在所屬文件塊裡的起始位元組
body/NNNNN.jsonl     內文，一行一個 JSON 字串（body 為 none 時沒有這個目錄）
body.off             每份內文在所屬內文塊裡的起始位元組
cols/keys.txt        有欄位檔的 meta 欄位名稱，一行一個 JSON 字串（v1.5 起）
cols/N.bin           每個 meta 欄位一個欄位檔，N 是在 keys.txt 的行號（從 0 起）
cols/url.bin         網址欄位檔
```

`meta.json` 最後寫，有它才算完整的分段。

```json
{"format": 2, "numDocs": 1260, "numTerms": 84816, "shards": 42, "chunk": 32,
 "body": "full", "totalLen": {"title": 3842, "tags": 3999, "body": 1765758}}
```

| 欄位 | 意思 |
|---|---|
| `format` | 1：v0.5–v0.9；2：v1.0 起 |
| `shards` | 詞典分片數，預設 `詞數 / 2000`（1 到 4096） |
| `chunk` | 每個文件塊幾份文件，預設 full 32、summary 128、none 256 |
| `body` | `full` 全文、`summary` 開頭 300 字、`none` 不留內文 |

不論 `body` 是哪一種，倒排索引都是用全文建的，所以搜尋結果一樣，差別只在摘要和片語判斷。

### 編碼

數字都是 varint（LEB128，每位元組 7 位，最高位表示還有下一個），字串是 varint 長度加 UTF-8 位元組。

- `docs.bin`：`"LSD1"`、文件數，接著每份文件的標題、標籤、內文詞數。
- `terms/NNNN.bin`：`"LST1"`、詞數，接著每個詞依字典順序：字串、df、postings 位元組數、postings。
  每筆 posting 是 `文件編號差值 × 2 + 旗標`、內文次數，旗標為 1 時再接標題次數、標籤次數。
  詞放在第 `FNV-1a(詞) mod shards` 個分片。
- `docs.off`、`body.off`：`"LSO1"`，接著每份文件一個 UInt32（little-endian），
  是這份文件那一行在第 `編號 / chunk` 個塊裡的起始位元組。
- `docs/NNNNN.jsonl`：文件 JSON（`id`、`url`、`title`、`body`、`tags`、`meta`），格式 2 的 `body` 是空字串。
- `body/NNNNN.jsonl`：和 `docs/` 同一個編號的塊、同一行，是那份文件的內文。

- `cols/*.bin`：`"COL1"`、文件數，接著只列有值的文件：文件編號差值、值。
  值的第一個位元組是種類：1 字串（最多 64 字，網址不限）、2 數字（zigzag 尾數加指數）、3 true、4 false、
  5 純量陣列（最多 32 個、512 位元組）、6 看文件（值太長或巢狀，查詢時改讀文件）。沒列到的文件就是沒有這個欄位。
  沒有 `cols/` 的分段查詢時照舊讀文件。

### 格式 1

v0.9 以前沒有 `docs.off`、`body.off` 和 `body/`，內文直接寫在文件塊的 `body` 裡。
v1.0 照樣讀得懂（逐行找位置），`compact` 後就會寫成格式 2。

## 文件 JSONL

輸入和 `docs/` 用同一種文件格式：

```json
{"id": "github:leanprover/lean4", "url": "https://github.com/leanprover/lean4",
 "title": "lean4", "body": "…", "tags": ["lean4"], "meta": {"stars": 1}}
```

## 匯出格式 `leansearch-export/1`

見 `doc/api.md`。
