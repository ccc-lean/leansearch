/-!
# 萬用字元比對

`*` 比對任意長度（含 0）的字元，`?` 比對一個字元，其他字元照字面比對。
用在爬蟲條件的 URL 樣式，例如 `https://github.com/*/*` 或 `*.pdf`。
-/

namespace LeanSearch

/-- 整個字串要符合樣式。用動態規劃，時間 O(|樣式| × |字串|)。 -/
def globMatch (pat s : String) : Bool := Id.run do
  let p := pat.toList.toArray
  let t := s.toList.toArray
  -- dp[j]：樣式前 i 個字元能否比對字串前 j 個字元
  let mut dp : Array Bool := Array.replicate (t.size + 1) false
  dp := dp.set! 0 true
  for i in [0:p.size] do
    let c := p[i]!
    let mut nd : Array Bool := Array.replicate (t.size + 1) false
    if c == '*' then
      -- * 可以吃掉 0 個或多個字元
      let mut any := false
      for j in [0:t.size + 1] do
        any := any || dp[j]!
        nd := nd.set! j any
    else
      for j in [1:t.size + 1] do
        if dp[j-1]! && (c == '?' || c == t[j-1]!) then nd := nd.set! j true
    dp := nd
  return dp[t.size]!

/-- 符合任一樣式。 -/
def globAny (pats : Array String) (s : String) : Bool := pats.any (globMatch · s)

end LeanSearch
