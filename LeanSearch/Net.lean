/-!
# Linux 網路（epoll）

`c/net.c` 裡的 C 函式：監聽、epoll（EPOLLEXCLUSIVE）、非阻塞的 accept / recv / send。
只有 Linux 上能用（`epollSupported` 是 `true`）；其他平台呼叫會丟錯誤，伺服器改走 libuv。
-/

namespace LeanSearch.Net

@[extern "ls_epoll_supported"] opaque epollSupportedImpl : Unit → Bool

/-- 這個平台能不能用 epoll。 -/
def epollSupported : Bool := epollSupportedImpl ()

@[extern "ls_ncpu"] opaque numCoresImpl : Unit → UInt32

/-- 線上的 CPU 核心數（不是 Unix 時是 1）。 -/
def numCores : Nat := (numCoresImpl ()).toNat

/-- 監聽 `host:port`（IPv4）；回傳非阻塞的 socket。 -/
@[extern "ls_listen"] opaque listen (host : @& String) (port : UInt16) (backlog : UInt32) : IO UInt32

@[extern "ls_epoll_create"] opaque epollCreate : IO UInt32

/-- `op`：0 加入、1 修改、2 移除。 -/
@[extern "ls_epoll_ctl"] opaque epollCtl (ep : UInt32) (op : UInt8) (fd : UInt32) (events : UInt32) : IO Unit

/-- 每個事件是 `(fd <<< 32) ||| events`。 -/
@[extern "ls_epoll_wait"] opaque epollWait (ep : UInt32) (max : UInt32) (timeoutMs : UInt32) : IO (Array UInt64)

/-- 沒有等待中的連線時是 `none`。 -/
@[extern "ls_accept"] opaque accept (lfd : UInt32) : IO (Option UInt32)

/-- `none`：暫時沒有資料；`some` 空陣列：對方關閉或出錯。 -/
@[extern "ls_recv"] opaque recv (fd : UInt32) (max : UInt32) : IO (Option ByteArray)

/-- 從 `off` 開始送，回傳送出的位元組數（暫時送不出去是 0）。 -/
@[extern "ls_send"] opaque send (fd : UInt32) (data : @& ByteArray) (off : USize) : IO USize

@[extern "ls_close"] opaque close (fd : UInt32) : IO Unit

def evIn : UInt32 := 0x001
def evOut : UInt32 := 0x004
def evErr : UInt32 := 0x008
def evHup : UInt32 := 0x010
def evRdHup : UInt32 := 0x2000
/-- EPOLLEXCLUSIVE：共用的監聽 socket 有新連線時只叫醒一個執行緒。 -/
def evExclusive : UInt32 := 0x10000000

end LeanSearch.Net
