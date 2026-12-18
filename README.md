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
| `Main.lean` | 命令列工具 |
| `Tests.lean` | 測試 |
