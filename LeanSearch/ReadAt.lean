/-!
# 讀檔的一段

`c/sys.c` 的 `pread`：只讀需要的那幾行，不必把整個文件塊讀進來。
Linux 上同時告訴核心這是隨機讀（`POSIX_FADV_RANDOM`），快取裡沒有時不多讀。
不是 Unix 時 `supported` 是 `false`，呼叫的地方改成整個檔讀進來。
-/

namespace LeanSearch.ReadAt

@[extern "ls_pread_supported"] opaque supportedImpl : Unit → Bool

/-- 這個平台能不能只讀檔案的一段。 -/
def supported : Bool := supportedImpl ()

@[extern "ls_pread"] opaque preadImpl (path : @& String) (off : UInt64) (len : USize) (random : UInt8) : IO ByteArray

/-- 讀 `path` 從 `off` 開始的 `len` 個位元組；`len` 是 `none` 時讀到檔尾。檔案比較短時回傳的比較少。 -/
def read (path : System.FilePath) (off : Nat) (len : Option Nat) (random := true) : IO ByteArray :=
  match len with
  | some 0 => pure .empty
  | some n => preadImpl path.toString off.toUInt64 n.toUSize (if random then 1 else 0)
  | none => preadImpl path.toString off.toUInt64 0 (if random then 1 else 0)

end LeanSearch.ReadAt
