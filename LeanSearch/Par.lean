/-!
# 平行處理

用 Lean 的 `Task` 把工作切成幾段，分給多個核心做，再依原本的順序接起來。
結果和一段一段依序做完全一樣，只是比較快。
-/

namespace LeanSearch.Par

/-- 這台機器的硬體執行緒數；查不到時當成 1。 -/
def hardwareJobs : Nat :=
  let n := (System.Platform.Internal.getHardwareConcurrency ()).toNat
  if n == 0 then 1 else n

/-- `jobs` 是 0 時用全部核心。 -/
def resolve (jobs : Nat) : Nat :=
  if jobs == 0 then hardwareJobs else jobs

/-- 把 `[0, n)` 切成最多 `parts` 段，每段大小差不多。 -/
def ranges (n parts : Nat) : Array (Nat × Nat) := Id.run do
  let parts := (parts.max 1).min (n.max 1)
  let mut out := #[]
  for k in [0:parts] do
    let lo := n * k / parts
    let hi := n * (k + 1) / parts
    out := out.push (lo, hi)
  return out

/-- 對每一段 `(lo, hi)` 算 `f lo hi`，最多同時 `jobs` 段，結果依段的順序排好。
`jobs ≤ 1` 時直接依序算。 -/
def mapRanges {α : Type} (jobs : Nat) (rs : Array (Nat × Nat)) (f : Nat → Nat → α) : Array α :=
  if jobs ≤ 1 || rs.size ≤ 1 then rs.map fun (lo, hi) => f lo hi
  else
    let tasks := rs.map fun (lo, hi) => Task.spawn fun _ => f lo hi
    tasks.map Task.get

/-- 把 `[0, n)` 切成 `jobs` 段平行算 `f lo hi`。 -/
def mapChunks {α : Type} (jobs n : Nat) (f : Nat → Nat → α) : Array α :=
  let jobs := resolve jobs
  mapRanges jobs (ranges n jobs) f

/-- 平行的 `Array.map`：結果和 `xs.map f` 一樣。 -/
def map {α β : Type} (jobs : Nat) (xs : Array α) (f : α → β) : Array β :=
  let jobs := resolve jobs
  if jobs ≤ 1 || xs.size < 2 then xs.map f
  else
    let parts := mapRanges jobs (ranges xs.size jobs) fun lo hi =>
      (xs.extract lo hi).map f
    parts.foldl (· ++ ·) (Array.mkEmpty xs.size)

end LeanSearch.Par
