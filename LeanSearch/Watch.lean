/-!
# 監看索引目錄（inotify）

`c/sys.c` 裡的 inotify 函式。只有 Linux 上能用（`supported` 是 `true`）；
其他平台的伺服器照舊在每個請求檢查索引檔的修改時間。
-/

namespace LeanSearch.Watch

@[extern "ls_inotify_supported"] opaque supportedImpl : Unit → Bool

/-- 這個平台能不能用 inotify。 -/
def supported : Bool := supportedImpl ()

@[extern "ls_inotify_init"] opaque init : IO UInt32

/-- 監看一個目錄（不含子目錄）。 -/
@[extern "ls_inotify_add"] opaque addWatch (fd : UInt32) (dir : @& String) : IO Unit

/-- 等最多 `timeoutMs` 毫秒，回傳這段時間的事件 mask；逾時是空陣列。 -/
@[extern "ls_inotify_wait"] opaque wait (fd : UInt32) (timeoutMs : UInt32) : IO (Array UInt32)

@[extern "ls_close"] opaque closeFd (fd : UInt32) : IO Unit

/-- 目錄本身被刪掉或搬走（之後要重新監看同一個路徑）。 -/
def lostMask : UInt32 := 0x400 ||| 0x800 ||| 0x8000  -- IN_DELETE_SELF、IN_MOVE_SELF、IN_IGNORED

/-- 用一個 inotify 監看 `dir`，直到 `stop` 或目錄本身不見了（回傳 `true`）。 -/
private def watchOnce (fd : UInt32) (dir : System.FilePath) (onChange : IO Unit) (stop : IO.Ref Bool)
    (settleMs : Nat) (onError : String → IO Unit) (changedFirst : Bool) : IO Bool := do
  addWatch fd dir.toString
  -- 重新監看時，目錄可能已經換過了
  if changedFirst then
    try onChange catch err => onError (toString err)
  while !(← stop.get) do
    let evs ← wait fd 1000
    if evs.isEmpty then continue
    let mut lost := evs.any (· &&& lostMask != 0)
    repeat
      let more ← wait fd settleMs.toUInt32
      if more.isEmpty then break
      lost := lost || more.any (· &&& lostMask != 0)
    try onChange catch err => onError (toString err)
    if lost then return true
  return false

/-- 監看 `dir`：有變動、而且安靜 `settleMs` 毫秒之後呼叫 `onChange`（連續寫好幾個檔只叫一次）。
目錄被刪掉、搬走或整個換掉時，等這個路徑再出現就重新監看（並呼叫一次 `onChange`）。
`stop` 變成 `true` 後一秒內結束。一開始就監看不了（例如目錄不存在）會丟錯誤。 -/
def watchDir (dir : System.FilePath) (onChange : IO Unit) (stop : IO.Ref Bool)
    (settleMs : Nat := 200) (onError : String → IO Unit := fun _ => pure ()) : IO Unit := do
  let mut first := true
  while !(← stop.get) do
    let fd ← init
    let r ← try
        -- 重新監看前先等目錄再出現
        while !first && !(← stop.get) && !(← dir.isDir) do IO.sleep 300
        if ← stop.get then pure (Except.ok false)
        else Except.ok <$> watchOnce fd dir onChange stop settleMs onError (changedFirst := !first)
      catch err => pure (Except.error err)
    closeFd fd
    match r with
    | .error err => if first then throw err else IO.sleep 300
    | .ok false => break
    | .ok true => pure ()
    first := false

end LeanSearch.Watch
