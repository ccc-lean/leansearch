// leansearch 的系統呼叫：讀檔的一段（pread）、監聽、epoll（EPOLLEXCLUSIVE）、非阻塞 accept/recv/send，以及 inotify。
// 不是 Linux 時 ls_epoll_supported、ls_inotify_supported 回傳 false，其他函式丟錯誤，Lean 那邊改走 v1.x 的做法；
// pread 在所有 Unix 上都有，不是 Unix 時 ls_pread_supported 回傳 false，改成整個檔讀進來。
#define _GNU_SOURCE
#include <lean/lean.h>
#include <errno.h>
#include <string.h>

static lean_obj_res io_err(int e) {
  return lean_io_result_mk_error(lean_decode_io_error(e, NULL));
}

#if defined(__unix__) || defined(__APPLE__)
#include <unistd.h>
// 線上的 CPU 核心數（決定預設的工作執行緒數）。
LEAN_EXPORT uint32_t ls_ncpu(lean_obj_arg u) {
  (void)u;
  long n = sysconf(_SC_NPROCESSORS_ONLN);
  return n > 0 ? (uint32_t)n : 1;
}
#else
LEAN_EXPORT uint32_t ls_ncpu(lean_obj_arg u) { (void)u; return 1; }
#endif

// ---- 讀檔的一段（pread），Linux 上順便給讀檔建議 ----
#if defined(__unix__) || defined(__APPLE__)
#include <fcntl.h>
#include <sys/stat.h>

LEAN_EXPORT uint8_t ls_pread_supported(lean_obj_arg u) { (void)u; return 1; }

// 讀 path 從 off 開始的 len 個位元組（len = 0 是讀到檔尾）。random 時告訴核心這是隨機讀（不要預讀）。
LEAN_EXPORT lean_obj_res ls_pread(b_lean_obj_arg path, uint64_t off, size_t len, uint8_t random, lean_obj_arg w) {
  int fd = open(lean_string_cstr(path), O_RDONLY | O_CLOEXEC);
  if (fd < 0) return io_err(errno);
#ifdef __linux__
  if (random) posix_fadvise(fd, 0, 0, POSIX_FADV_RANDOM);
#else
  (void)random;
#endif
  if (len == 0) {
    struct stat st;
    if (fstat(fd, &st) < 0) { int e = errno; close(fd); return io_err(e); }
    len = (uint64_t)st.st_size > off ? (size_t)((uint64_t)st.st_size - off) : 0;
  }
  lean_object *buf = lean_alloc_sarray(1, 0, len);
  size_t got = 0;
  while (got < len) {
    ssize_t n = pread(fd, lean_sarray_cptr(buf) + got, len - got, (off_t)(off + got));
    if (n < 0) {
      if (errno == EINTR) continue;
      int e = errno; close(fd); lean_dec_ref(buf); return io_err(e);
    }
    if (n == 0) break;
    got += (size_t)n;
  }
  close(fd);
  lean_to_sarray(buf)->m_size = got;
  return lean_io_result_mk_ok(buf);
}
#else
LEAN_EXPORT uint8_t ls_pread_supported(lean_obj_arg u) { (void)u; return 0; }
LEAN_EXPORT lean_obj_res ls_pread(b_lean_obj_arg path, uint64_t off, size_t len, uint8_t random, lean_obj_arg w) {
  return io_err(ENOSYS);
}
#endif

#ifdef __linux__
#include <sys/types.h>
#include <sys/socket.h>
#include <sys/epoll.h>
#include <netinet/in.h>
#include <netinet/tcp.h>
#include <arpa/inet.h>
#include <unistd.h>
#include <fcntl.h>

LEAN_EXPORT uint8_t ls_epoll_supported(lean_obj_arg u) { (void)u; return 1; }

// 監聽 host:port（IPv4），非阻塞。
LEAN_EXPORT lean_obj_res ls_listen(b_lean_obj_arg host, uint16_t port, uint32_t backlog, lean_obj_arg w) {
  struct sockaddr_in sa;
  memset(&sa, 0, sizeof sa);
  sa.sin_family = AF_INET;
  sa.sin_port = htons(port);
  if (inet_pton(AF_INET, lean_string_cstr(host), &sa.sin_addr) != 1) return io_err(EINVAL);
  int fd = socket(AF_INET, SOCK_STREAM | SOCK_NONBLOCK | SOCK_CLOEXEC, 0);
  if (fd < 0) return io_err(errno);
  int one = 1;
  setsockopt(fd, SOL_SOCKET, SO_REUSEADDR, &one, sizeof one);
  if (bind(fd, (struct sockaddr *)&sa, sizeof sa) < 0 || listen(fd, (int)backlog) < 0) {
    int e = errno; close(fd); return io_err(e);
  }
  return lean_io_result_mk_ok(lean_box_uint32((uint32_t)fd));
}

LEAN_EXPORT lean_obj_res ls_epoll_create(lean_obj_arg w) {
  int ep = epoll_create1(EPOLL_CLOEXEC);
  if (ep < 0) return io_err(errno);
  return lean_io_result_mk_ok(lean_box_uint32((uint32_t)ep));
}

// op：0 加入、1 修改、2 移除。events：1 可讀、4 可寫（和 EPOLLIN、EPOLLOUT 相同）。
LEAN_EXPORT lean_obj_res ls_epoll_ctl(uint32_t ep, uint8_t op, uint32_t fd, uint32_t events, lean_obj_arg w) {
  struct epoll_event ev;
  memset(&ev, 0, sizeof ev);
  // EPOLLEXCLUSIVE 不能和 EPOLLRDHUP 一起用
  ev.events = (events & EPOLLEXCLUSIVE) ? events : (events | EPOLLRDHUP);
  ev.data.u32 = fd;
  int o = op == 0 ? EPOLL_CTL_ADD : op == 1 ? EPOLL_CTL_MOD : EPOLL_CTL_DEL;
  if (epoll_ctl((int)ep, o, (int)fd, &ev) < 0) return io_err(errno);
  return lean_io_result_mk_ok(lean_box(0));
}

// 等事件，最多 max 個、timeout 毫秒；每個事件是 (fd << 32) | events。
LEAN_EXPORT lean_obj_res ls_epoll_wait(uint32_t ep, uint32_t max, uint32_t timeout, lean_obj_arg w) {
  struct epoll_event evs[256];
  if (max > 256) max = 256;
  if (max == 0) max = 1;
  int n;
  do { n = epoll_wait((int)ep, evs, (int)max, (int)timeout); } while (n < 0 && errno == EINTR);
  if (n < 0) return io_err(errno);
  lean_object *arr = lean_alloc_array(n, n);
  for (int i = 0; i < n; i++) {
    uint64_t v = ((uint64_t)evs[i].data.u32 << 32) | (uint64_t)evs[i].events;
    lean_array_set_core(arr, i, lean_box_uint64(v));
  }
  return lean_io_result_mk_ok(arr);
}

// 接一個連線；沒有等待中的連線時回傳 none。新連線是非阻塞的。
LEAN_EXPORT lean_obj_res ls_accept(uint32_t lfd, lean_obj_arg w) {
  for (;;) {
    int fd = accept4((int)lfd, NULL, NULL, SOCK_NONBLOCK | SOCK_CLOEXEC);
    if (fd >= 0) {
      int one = 1;
      setsockopt(fd, IPPROTO_TCP, TCP_NODELAY, &one, sizeof one);
      lean_object *some = lean_alloc_ctor(1, 1, 0);
      lean_ctor_set(some, 0, lean_box_uint32((uint32_t)fd));
      return lean_io_result_mk_ok(some);
    }
    if (errno == EINTR || errno == ECONNABORTED) continue;
    if (errno == EAGAIN || errno == EWOULDBLOCK) return lean_io_result_mk_ok(lean_box(0));
    return io_err(errno);
  }
}

// 讀最多 max 位元組：none 是暫時沒有資料，some 空陣列是對方關閉或出錯。
LEAN_EXPORT lean_obj_res ls_recv(uint32_t fd, uint32_t max, lean_obj_arg w) {
  lean_object *buf = lean_alloc_sarray(1, 0, max);
  ssize_t n;
  do { n = recv((int)fd, lean_sarray_cptr(buf), max, 0); } while (n < 0 && errno == EINTR);
  if (n < 0 && (errno == EAGAIN || errno == EWOULDBLOCK)) {
    lean_dec_ref(buf);
    return lean_io_result_mk_ok(lean_box(0));
  }
  lean_to_sarray(buf)->m_size = n < 0 ? 0 : (size_t)n;
  lean_object *some = lean_alloc_ctor(1, 1, 0);
  lean_ctor_set(some, 0, buf);
  return lean_io_result_mk_ok(some);
}

// 從 off 開始送；回傳送出的位元組數（暫時送不出去是 0）。
LEAN_EXPORT lean_obj_res ls_send(uint32_t fd, b_lean_obj_arg data, size_t off, lean_obj_arg w) {
  size_t size = lean_sarray_size(data);
  if (off >= size) return lean_io_result_mk_ok(lean_box_usize(0));
  ssize_t n;
  do { n = send((int)fd, lean_sarray_cptr(data) + off, size - off, MSG_NOSIGNAL); } while (n < 0 && errno == EINTR);
  if (n < 0) {
    if (errno == EAGAIN || errno == EWOULDBLOCK) return lean_io_result_mk_ok(lean_box_usize(0));
    return io_err(errno);
  }
  return lean_io_result_mk_ok(lean_box_usize((size_t)n));
}

LEAN_EXPORT lean_obj_res ls_close(uint32_t fd, lean_obj_arg w) {
  close((int)fd);
  return lean_io_result_mk_ok(lean_box(0));
}

// ---- inotify：監看索引目錄 ----
#include <sys/inotify.h>
#include <poll.h>

LEAN_EXPORT uint8_t ls_inotify_supported(lean_obj_arg u) { (void)u; return 1; }

LEAN_EXPORT lean_obj_res ls_inotify_init(lean_obj_arg w) {
  int fd = inotify_init1(IN_CLOEXEC | IN_NONBLOCK);
  if (fd < 0) return io_err(errno);
  return lean_io_result_mk_ok(lean_box_uint32((uint32_t)fd));
}

// 監看目錄本身：檔案寫完、搬進搬出、建立、刪除，以及目錄被刪或搬走。
LEAN_EXPORT lean_obj_res ls_inotify_add(uint32_t fd, b_lean_obj_arg path, lean_obj_arg w) {
  uint32_t mask = IN_CLOSE_WRITE | IN_MOVED_TO | IN_MOVED_FROM | IN_CREATE | IN_DELETE |
                  IN_DELETE_SELF | IN_MOVE_SELF | IN_ONLYDIR;
  int wd = inotify_add_watch((int)fd, lean_string_cstr(path), mask);
  if (wd < 0) return io_err(errno);
  return lean_io_result_mk_ok(lean_box(0));
}

// 等最多 timeout 毫秒，回傳這段時間的事件（每個事件的 mask）；逾時是空陣列。
LEAN_EXPORT lean_obj_res ls_inotify_wait(uint32_t fd, uint32_t timeout, lean_obj_arg w) {
  struct pollfd p = { .fd = (int)fd, .events = POLLIN, .revents = 0 };
  int r;
  do { r = poll(&p, 1, (int)timeout); } while (r < 0 && errno == EINTR);
  if (r < 0) return io_err(errno);
  lean_object *arr = lean_alloc_array(0, 16);
  if (r == 0) return lean_io_result_mk_ok(arr);
  char buf[8192] __attribute__((aligned(__alignof__(struct inotify_event))));
  for (;;) {
    ssize_t n = read((int)fd, buf, sizeof buf);
    if (n < 0 && errno == EINTR) continue;
    if (n <= 0) break;
    for (char *q = buf; q < buf + n;) {
      struct inotify_event *e = (struct inotify_event *)q;
      arr = lean_array_push(arr, lean_box_uint32(e->mask));
      q += sizeof(struct inotify_event) + e->len;
    }
  }
  return lean_io_result_mk_ok(arr);
}

#else

LEAN_EXPORT uint8_t ls_inotify_supported(lean_obj_arg u) { (void)u; return 0; }
LEAN_EXPORT lean_obj_res ls_inotify_init(lean_obj_arg w) { return io_err(ENOSYS); }
LEAN_EXPORT lean_obj_res ls_inotify_add(uint32_t fd, b_lean_obj_arg p, lean_obj_arg w) { return io_err(ENOSYS); }
LEAN_EXPORT lean_obj_res ls_inotify_wait(uint32_t fd, uint32_t t, lean_obj_arg w) { return io_err(ENOSYS); }
LEAN_EXPORT uint8_t ls_epoll_supported(lean_obj_arg u) { (void)u; return 0; }
LEAN_EXPORT lean_obj_res ls_listen(b_lean_obj_arg h, uint16_t p, uint32_t b, lean_obj_arg w) { return io_err(ENOSYS); }
LEAN_EXPORT lean_obj_res ls_epoll_create(lean_obj_arg w) { return io_err(ENOSYS); }
LEAN_EXPORT lean_obj_res ls_epoll_ctl(uint32_t ep, uint8_t op, uint32_t fd, uint32_t ev, lean_obj_arg w) { return io_err(ENOSYS); }
LEAN_EXPORT lean_obj_res ls_epoll_wait(uint32_t ep, uint32_t m, uint32_t t, lean_obj_arg w) { return io_err(ENOSYS); }
LEAN_EXPORT lean_obj_res ls_accept(uint32_t l, lean_obj_arg w) { return io_err(ENOSYS); }
LEAN_EXPORT lean_obj_res ls_recv(uint32_t fd, uint32_t m, lean_obj_arg w) { return io_err(ENOSYS); }
LEAN_EXPORT lean_obj_res ls_send(uint32_t fd, b_lean_obj_arg d, size_t o, lean_obj_arg w) { return io_err(ENOSYS); }
LEAN_EXPORT lean_obj_res ls_close(uint32_t fd, lean_obj_arg w) { return io_err(ENOSYS); }

#endif
