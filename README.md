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

## 使用（v0.1）

文件格式是 JSONL，一行一份文件：

```json
{"id": "github:leanprover/lean4", "url": "https://github.com/leanprover/lean4", "title": "lean4", "body": "…", "tags": ["lean4"], "meta": {"stars": 1}}
```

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
| `Main.lean` | 命令列工具 |
| `Tests.lean` | 測試 |
