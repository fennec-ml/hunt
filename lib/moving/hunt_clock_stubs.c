/* The time of day, moved: gettimeofday, clock_gettime and time tell it with an offset. Clocks that only measure (monotonic,
   CPU) are left alone, so waits and time limits are what they were.

   Linked into a test program, these definitions are the ones its code calls. Every program that has this library gets them, because
   a linker takes what defines a name that is asked for: so it is in hunt.clock and not in hunt.unit, which an app has in its release
   too, as soon as it lists hunt.ppx. A program that hunt starts gets them as a library
   loaded before its own ones (HUNT_PRELOADED), and reads the offset from the file named by HUNT_CLOCK, which the
   test may change at any moment. */
#define _GNU_SOURCE
#include <dlfcn.h>
#include <fcntl.h>
#include <stdint.h>
#include <stdlib.h>
#include <sys/mman.h>
#include <sys/time.h>
#include <time.h>
#include <unistd.h>
#if defined(__linux__)
#include <sys/syscall.h>
#endif

static volatile int64_t own = 0;
static volatile int64_t *offset = &own; /* nanoseconds */

#if defined(__linux__)
static int kernel(clockid_t id, struct timespec *t) {
#if defined(SYS_clock_gettime64) /* a 32-bit system: time_t may have 64 bits there, and this call always does */
  int64_t now[2] = {0};
  int r = syscall(SYS_clock_gettime64, id, now);
  t->tv_sec = now[0];
  t->tv_nsec = now[1];
  return r;
#else
  return syscall(SYS_clock_gettime, id, t);
#endif
}
#endif

static int real(clockid_t id, struct timespec *t) {
#if defined(__APPLE__) && defined(HUNT_PRELOADED)
  return clock_gettime(id, t);
#elif defined(SYS_clock_gettime64)
  return kernel(id, t);
#else
  static int (*f)(clockid_t, struct timespec *) = NULL;
  if (f == NULL) f = (int (*)(clockid_t, struct timespec *))dlsym(RTLD_NEXT, "clock_gettime");
#if defined(__linux__)
  if (f == NULL) return kernel(id, t);
#endif
  return f(id, t);
#endif
}

/* The library's functions are its own: a program that links hunt has some of the same name. */
#if defined(HUNT_PRELOADED)
#define OURS static
#else
#define OURS

void hunt_clock_move(int64_t ns) { *offset = ns; }
int64_t hunt_clock_moved(void) { return *offset; }

/* what no clock moves: nanoseconds since 1970 */
int64_t hunt_clock_real(void) {
#if defined(__APPLE__)
  return clock_gettime_nsec_np(CLOCK_REALTIME);
#else
  struct timespec t = {0};
#if defined(__linux__)
  kernel(CLOCK_REALTIME, &t);
#else
  real(CLOCK_REALTIME, &t);
#endif
  return (int64_t)t.tv_sec * 1000000000 + t.tv_nsec;
#endif
}
#endif

#if defined(HUNT_PRELOADED)
__attribute__((constructor)) static void hunt_clock_start(void) {
  const char *path = getenv("HUNT_CLOCK");
  if (path == NULL || *path == 0) return;
  int fd = open(path, O_RDWR | O_CLOEXEC);
  if (fd < 0) return;
  void *shared = mmap(NULL, 2 * sizeof(int64_t), PROT_READ | PROT_WRITE, MAP_SHARED, fd, 0);
  close(fd);
  if (shared == MAP_FAILED) return;
  offset = shared;
  offset[1] = 1; /* it arrived: a system may keep libraries from a program */
}
#endif

static int moves(clockid_t id) {
  if (id == CLOCK_REALTIME) return 1;
#if defined(CLOCK_REALTIME_COARSE)
  if (id == CLOCK_REALTIME_COARSE) return 1;
#endif
  return 0;
}

static void add(clockid_t id, struct timespec *t) {
  int64_t by = *offset;
  if (by == 0 || !moves(id)) return;
  int64_t ns = (int64_t)t->tv_sec * 1000000000 + t->tv_nsec + by;
  t->tv_sec = ns / 1000000000;
  t->tv_nsec = ns % 1000000000;
}

#if defined(__APPLE__)
/* dyld swaps the calls of all other images, and this one still gets the real function */
#define REPLACES(ours, theirs) \
  __attribute__((used, section("__DATA,__interpose"))) static struct { const void *a, *b; } swap_##theirs = { (const void *)ours, (const void *)theirs };
#endif

OURS int hunt_clock_gettime(clockid_t id, struct timespec *t) {
  int r = real(id, t);
  if (r == 0) add(id, t);
  return r;
}

OURS int hunt_gettimeofday(struct timeval *tv, void *zone) {
  (void)zone;
  struct timespec t;
  hunt_clock_gettime(CLOCK_REALTIME, &t);
  if (tv != NULL) {
    tv->tv_sec = t.tv_sec;
    tv->tv_usec = t.tv_nsec / 1000;
  }
  return 0;
}

OURS time_t hunt_time(time_t *out) {
  struct timespec t;
  hunt_clock_gettime(CLOCK_REALTIME, &t);
  if (out != NULL) *out = t.tv_sec;
  return t.tv_sec;
}

#if defined(__APPLE__) && defined(HUNT_PRELOADED)
REPLACES(hunt_clock_gettime, clock_gettime)
REPLACES(hunt_gettimeofday, gettimeofday)
REPLACES(hunt_time, time)
#else
int clock_gettime(clockid_t id, struct timespec *t) { return hunt_clock_gettime(id, t); }
#if defined(__FreeBSD__) || defined(__OpenBSD__) || defined(__DragonFly__)
int gettimeofday(struct timeval *restrict tv, struct timezone *restrict zone) { return hunt_gettimeofday(tv, zone); }
#else
int gettimeofday(struct timeval *restrict tv, void *restrict zone) { return hunt_gettimeofday(tv, zone); }
#endif
time_t time(time_t *out) { return hunt_time(out); }
#endif

#if !defined(HUNT_PRELOADED)
#include <caml/alloc.h>
#include <caml/mlvalues.h>

value hunt_move_clock(value ns) { hunt_clock_move(Long_val(ns)); return Val_unit; }
value hunt_clock_moved_by(value unit) { (void)unit; return Val_long(hunt_clock_moved()); }
value hunt_clock_real_ns(value unit) { (void)unit; return Val_long(hunt_clock_real()); }

/* whether this program asks the clock above: not where this is a library that ocamlrun loads */
value hunt_clock_can_move(value unit) {
  (void)unit;
  Dl_info here, program;
  return Val_bool(dladdr((void *)hunt_clock_move, &here) && dladdr((void *)caml_alloc_small, &program) && here.dli_fbase == program.dli_fbase);
}
#endif
