#define _GNU_SOURCE
#include <caml/mlvalues.h>
#include <caml/alloc.h>
#include <caml/custom.h>
#include <caml/memory.h>
#include <caml/signals.h>
#include <pthread.h>
#include <signal.h>
#include <stdint.h>
#include <stdlib.h>
#include <string.h>
#include <dlfcn.h>
#include <errno.h>
#include <fcntl.h>
#include <sched.h>
#include <spawn.h>
#include <stdio.h>
#include <sys/stat.h>
#include <sys/wait.h>
#include <time.h>
#include <unistd.h>
#include <sys/resource.h>
#include <sys/time.h>
#if defined(__APPLE__)
#include <mach/mach.h>
#include <mach/processor_info.h>
#endif

extern char **environ;

/* What the runtime needs of the system, here rather than via [Unix]: the runtime is linked into
   browser bundles (a library that keeps inline tests may ship to one), and the Unix module's initialisation (exception
   registration + its printer, which keeps all of Printf alive) is paid by every bundle that links
   it. Each has a JS twin (hunt_unit_stubs.js); a browser never runs a test. */

/* a monotonic clock, in nanoseconds */
static int64_t now_ns(void) {
  struct timespec ts;
  clock_gettime(CLOCK_MONOTONIC, &ts);
  return (int64_t)ts.tv_sec * 1000000000 + ts.tv_nsec;
}

value hunt_now_ns(value unit) { (void)unit; return Val_long((intnat)now_ns()); }

/* (this process's CPU time (user + system) in nanoseconds, how often this thread gave the CPU away of its own accord, to sleep or to
   wait for something; -1 where the system does not count that, as macOS) */
value hunt_usage(value unit) {
  (void)unit;
  struct rusage ru;
  intnat us = 0, pauses = -1;
  if (getrusage(RUSAGE_SELF, &ru) == 0)
    us = (intnat)(ru.ru_utime.tv_sec + ru.ru_stime.tv_sec) * 1000000 + ru.ru_utime.tv_usec + ru.ru_stime.tv_usec;
#ifdef RUSAGE_THREAD
  if (getrusage(RUSAGE_THREAD, &ru) == 0) pauses = ru.ru_nvcsw;
#endif
  value r = caml_alloc_small(2, 0);
  Field(r, 0) = Val_long(us * 1000);
  Field(r, 1) = Val_long(pauses);
  return r;
}

value hunt_isatty_stdout(value unit) {
  (void)unit;
  return Val_bool(isatty(1));
}

static int out = 1; /* where a run says what came of its tests */

/* descriptor 1 or 2 into this file, until restored -> what it was */
value hunt_divert(value which, value path) {
  int before = fcntl(Int_val(which), F_DUPFD_CLOEXEC, 10);
  if (Int_val(which) == 1 && before >= 0 && out == 1) out = before;
  int fd = open(String_val(path), O_WRONLY | O_APPEND | O_CLOEXEC);
  if (fd >= 0) {
    dup2(fd, Int_val(which));
    close(fd);
  }
  return Val_int(before);
}

value hunt_restore(value which, value before) {
  if (Int_val(before) >= 0) {
    if (Int_val(before) == out) out = 1;
    dup2(Int_val(before), Int_val(which));
    close(Int_val(before));
  }
  return Val_unit;
}

value hunt_is_link(value path) {
  struct stat s;
  return Val_bool(lstat(String_val(path), &s) == 0 && S_ISLNK(s.st_mode));
}

/* the path without a link on the way, or as it is where there is no such file */
value hunt_real_path(value path) {
  char *real = realpath(String_val(path), NULL);
  if (real == NULL) return path;
  value r = caml_copy_string(real);
  free(real);
  return r;
}

value hunt_getpid(value unit) {
  (void)unit;
  return Val_long(getpid());
}

value hunt_getppid(value unit) {
  (void)unit;
  return Val_long(getppid());
}

/* the identifier of a custom block (_j is int64, _i int32, _n nativeint), for the value printer */
value hunt_custom_id(value v) {
  return caml_copy_string(Custom_ops_val(v)->identifier);
}

value hunt_setenv(value k, value v) {
  setenv(String_val(k), String_val(v), 1);
  tzset();
  return Val_unit;
}

value hunt_unsetenv(value k) {
  unsetenv(String_val(k));
  tzset();
  return Val_unit;
}

/* the timing lock's file: an fd, or -1 */
value hunt_lock_open(value path) {
  int fd = open(String_val(path), O_CREAT | O_RDWR | O_CLOEXEC, 0600);
  return Val_int(fd);
}

value hunt_lock_close(value fd) {
  close(Int_val(fd));
  return Val_unit;
}

/* lock bytes [0, len) of the file (len 0 = to EOF and beyond): kind 0 unlock, 1 exclusive, 2 shared;
   blocks for 1/2 with the runtime released (other domains' tests keep running). Errors are ignored:
   the lock only keeps samples apart, it never decides an outcome. */
value hunt_lock(value fd, value kind, value len) {
  struct flock fl;
  memset(&fl, 0, sizeof fl);
  int k = Int_val(kind);
  fl.l_type = k == 0 ? F_UNLCK : k == 1 ? F_WRLCK : F_RDLCK;
  fl.l_whence = SEEK_SET;
  fl.l_start = 0;
  fl.l_len = Long_val(len);
  int f = Int_val(fd), r;
  caml_enter_blocking_section();
  do r = fcntl(f, k == 0 ? F_SETLK : F_SETLKW, &fl); while (r < 0 && errno == EINTR);
  caml_leave_blocking_section();
  return Val_unit;
}

/* ── slots: one byte of a file each, held by an exclusive lock ── */

#if defined(__linux__)
/* look at this file of the cgroup the program is in, a container or a service with a quota, and of each one around it */
static void each_cgroup(const char *name, void (*look)(FILE *, long long *), long long *found) {
  char line[4096], file[4200], *path = line + 3;
  int known = 0;
  FILE *f = fopen("/proc/self/cgroup", "r");
  if (f == NULL) return;
  while (!known && fgets(line, sizeof line, f) != NULL) known = strncmp(line, "0::/", 4) == 0;
  fclose(f);
  if (!known) return;
  path[strcspn(path, "\n")] = 0;
  if (path[1] == 0) path[0] = 0;
  for (char *last = path; last != NULL;) {
    snprintf(file, sizeof file, "/sys/fs/cgroup%s/%s", path, name);
    if ((f = fopen(file, "r")) != NULL) {
      look(f, found);
      fclose(f);
    }
    if ((last = strrchr(path, '/')) != NULL) *last = 0;
  }
}

static void look_at_quota(FILE *f, long long *cpus) {
  long long quota, period;
  if (fscanf(f, "%lld %lld", &quota, &period) == 2 && period > 0 && quota < *cpus * period) *cpus = (quota + period - 1) / period;
}

static void look_at_stops(FILE *f, long long *times) {
  char line[128];
  long long n;
  while (fgets(line, sizeof line, f) != NULL)
    if (sscanf(line, "nr_throttled %lld", &n) == 1) *times += n;
}
#endif

/* those this program may use: a container has a few of the machine's, or a quota of their time */
value hunt_cpus(value unit) {
  (void)unit;
  long long n = sysconf(_SC_NPROCESSORS_ONLN);
#if defined(__linux__)
  cpu_set_t ours;
  if (sched_getaffinity(0, sizeof ours, &ours) == 0) n = CPU_COUNT(&ours);
  each_cgroup("cpu.max", look_at_quota, &n);
#endif
  return Val_long(n < 1 ? 1 : n);
}

/* clock ticks of the CPUs that this program may run on, since the machine started: (idle, all, how many CPUs that is), 0 where the
   system does not say */
value hunt_cpu_ticks(value unit) {
  (void)unit;
  uint64_t idle = 0, all = 0;
  long count = 0;
#if defined(__APPLE__)
  /* for each CPU: host_statistics, which adds them up, repeats an old answer when asked often */
  static mach_port_t host;
  if (host == 0) host = mach_host_self();
  natural_t cpus;
  processor_info_array_t ticks;
  mach_msg_type_number_t n;
  if (host_processor_info(host, PROCESSOR_CPU_LOAD_INFO, &cpus, &ticks, &n) == KERN_SUCCESS) {
    for (mach_msg_type_number_t i = 0; i < n; i++) {
      all += (unsigned)ticks[i];
      if (i % CPU_STATE_MAX == CPU_STATE_IDLE) idle += (unsigned)ticks[i];
    }
    count = cpus;
    vm_deallocate(mach_task_self(), (vm_address_t)ticks, n * sizeof *ticks);
  }
#elif defined(__linux__)
  cpu_set_t ours;
  char line[256];
  int cpu;
  FILE *f = sched_getaffinity(0, sizeof ours, &ours) == 0 ? fopen("/proc/stat", "r") : NULL;
  if (f != NULL) {
    /* the sum of them all, then a line for each: cpu3 user nice system idle iowait irq softirq steal */
    while (fgets(line, sizeof line, f) != NULL && strncmp(line, "cpu", 3) == 0) {
      unsigned long long t[8] = {0};
      if (line[3] == ' ' || sscanf(line, "cpu%d %llu %llu %llu %llu %llu %llu %llu %llu", &cpu, t, t + 1, t + 2, t + 3, t + 4, t + 5, t + 6, t + 7) < 5) continue;
      if (!CPU_ISSET(cpu, &ours)) continue;
      for (int i = 0; i < 8; i++) all += t[i];
      idle += t[3] + t[4];
      count++;
    }
    fclose(f);
  }
#endif
  value r = caml_alloc_small(3, 0);
  Field(r, 0) = Val_long((intnat)idle);
  Field(r, 1) = Val_long((intnat)all);
  Field(r, 2) = Val_long(count);
  return r;
}

/* how often a container had to stop because its quota of CPU time was used up; 0 where there is none */
value hunt_throttled(value unit) {
  (void)unit;
  long long times = 0;
#if defined(__linux__)
  each_cgroup("cpu.stat", look_at_stops, &times);
#endif
  return Val_long((intnat)times);
}

static int slot(value fd, value i, int command, int type) {
  struct flock fl;
  memset(&fl, 0, sizeof fl);
  fl.l_type = type;
  fl.l_whence = SEEK_SET;
  fl.l_start = Long_val(i);
  fl.l_len = 1;
  int r = fcntl(Int_val(fd), command, &fl);
  return command == F_GETLK ? r == 0 && fl.l_type == F_UNLCK : r == 0;
}

value hunt_slot_take(value fd, value i) { return Val_bool(slot(fd, i, F_SETLK, F_WRLCK)); }
value hunt_slot_free(value fd, value i) { return Val_bool(slot(fd, i, F_GETLK, F_WRLCK)); }
value hunt_slot_give(value fd, value i) { slot(fd, i, F_SETLK, F_UNLCK); return Val_unit; }

/* ── workers ── */

/* A pipe with these numbers in it, four bytes each, and nobody to write more: reads of four bytes share them out, and the
   last is followed by the end of the file. The caller keeps them few enough for the smallest pipe buffer (4096). */
value hunt_queue(value work) {
  int ends[2];
  if (pipe(ends) != 0) return Val_int(-1);
  for (mlsize_t i = 0; i < Wosize_val(work); i++) {
    int32_t n = (int32_t)Long_val(Field(work, i));
    if (write(ends[1], &n, sizeof n) != sizeof n) break;
  }
  close(ends[1]);
  /* away from the low numbers a worker's end is moved to */
  int fd = fcntl(ends[0], F_DUPFD_CLOEXEC, 10);
  close(ends[0]);
  return Val_int(fd);
}

value hunt_queue_take(value fd) {
  int32_t n;
  ssize_t r;
  do r = read(Int_val(fd), &n, sizeof n); while (r < 0 && errno == EINTR);
  return Val_int(r == sizeof n ? n : -1);
}

value hunt_queue_close(value fd) {
  close(Int_val(fd));
  return Val_unit;
}

/* the program again, the queue as its descriptor 3 -> pid, or -1 */
value hunt_worker(value program, value argv, value fd) {
  mlsize_t n = Wosize_val(argv);
  char **a = calloc(n + 1, sizeof(char *));
  if (a == NULL) return Val_int(-1);
  for (mlsize_t i = 0; i < n; i++) a[i] = (char *)String_val(Field(argv, i));
  posix_spawn_file_actions_t files;
  posix_spawn_file_actions_init(&files);
  posix_spawn_file_actions_adddup2(&files, Int_val(fd), 3);
  pid_t pid = -1;
  if (posix_spawn(&pid, String_val(program), &files, NULL, a, environ) != 0) pid = -1;
  posix_spawn_file_actions_destroy(&files);
  free(a);
  return Val_long(pid);
}

/* its exit code, or 256 + the signal that ended it */
value hunt_wait(value pid) {
  pid_t p = Long_val(pid), r;
  int status = 0;
  caml_enter_blocking_section();
  do r = waitpid(p, &status, 0); while (r < 0 && errno == EINTR);
  caml_leave_blocking_section();
  if (r < 0) return Val_int(255);
  return Val_int(WIFSIGNALED(status) ? 256 + WTERMSIG(status) : WEXITSTATUS(status));
}

/* How long this process's threads have waited, RUNNABLE, for a CPU — in nanoseconds: time other
   processes took the CPUs, which a test's budget must not count. 0 where the system does not say.
   Returns an OCaml int: 63 bits of nanoseconds is ~146 years. */
#if defined(__APPLE__)
#include <libproc.h>
#include <mach/mach_time.h>
#include <sys/resource.h>
#include <unistd.h>

value hunt_runnable_ns(value unit) {
  (void)unit;
  struct rusage_info_v4 ri;
  if (proc_pid_rusage(getpid(), RUSAGE_INFO_V4, (rusage_info_t *)&ri) != 0) return Val_long(0);
  static mach_timebase_info_data_t tb;
  if (tb.denom == 0) mach_timebase_info(&tb);
  /* to macOS a thread that runs is runnable too */
  uint64_t ran = ri.ri_user_time + ri.ri_system_time;
  uint64_t waited = ri.ri_runnable_time > ran ? ri.ri_runnable_time - ran : 0;
  return Val_long((intnat)(waited * tb.numer / tb.denom));
}
#elif defined(__linux__)
#include <dirent.h>
#include <stdio.h>

/* each thread's second schedstat field: nanoseconds spent waiting on a run queue */
value hunt_runnable_ns(value unit) {
  (void)unit;
  int64_t total = 0;
  DIR *d = opendir("/proc/self/task");
  if (d == NULL) return Val_long(0);
  struct dirent *e;
  while ((e = readdir(d)) != NULL) {
    if (e->d_name[0] == '.') continue;
    char path[sizeof e->d_name + 32];
    snprintf(path, sizeof path, "/proc/self/task/%s/schedstat", e->d_name);
    FILE *f = fopen(path, "r");
    if (f == NULL) continue;
    unsigned long long run = 0, wait = 0;
    if (fscanf(f, "%llu %llu", &run, &wait) == 2) total += (int64_t)wait;
    fclose(f);
  }
  closedir(d);
  return Val_long((intnat)total);
}
#else
value hunt_runnable_ns(value unit) {
  (void)unit;
  return Val_long(0);
}
#endif

/* ── a test that does not end (alarm.ml) ──
   OCaml hears of a signal at its next safe place. A test that never comes to one, for it waits in C, or goes on whatever is
   raised, cannot be stopped from inside: when a third of its time has passed once more, this ends the process. Nothing here
   allocates or locks, for it may run at any moment. */

static void (*ocamls)(int) = NULL; /* how the runtime takes a signal */
static struct {
  char mark[32], name[256], file[256], heard[512];
  long line;
  pthread_t thread;
  volatile int64_t since, rang; /* since 0: none runs */
} test;

static void ring_in(long ms) {
  struct itimerval t = { { 0, 0 }, { ms / 1000, ms % 1000 * 1000 } };
  setitimer(ITIMER_REAL, &t, NULL);
}

static char *put(char *to, const char *text) { size_t n = strlen(text); memcpy(to, text, n); return to + n; }

static char *put_number(char *to, long n) {
  char digits[24], *d = digits + sizeof digits - 1;
  *d = 0;
  do *--d = (char)('0' + n % 10); while ((n /= 10) > 0);
  return put(to, d);
}

/* What the test has from hunt, a program that runs or a folder, is cleared away by a shell that waits for the end of the run, whatever
   way that comes (leftovers.ml). What it made by itself stays, as after a crash. */
static void give_up(int64_t now) {
  static char text[1536];
  char *t = put(put(put(put(text, "  "), test.mark), "  "), test.name);
  if (test.file[0]) t = put(put_number(put(put(put(t, " ("), test.file), ":"), test.line), ")");
  t = put(t, "\n     ");
  if (test.heard[0]) t = put(put(t, test.heard), "\n     It was told to stop, and goes on.");
  else {
    t = put_number(put(t, "still running after "), (long)((now - test.since) / 1000000000));
    t = put(t, " s, and nothing can stop it from inside: it waits in C, for a lock say.");
  }
  t = put(t, " So this process ends here, without the tests after it.\n");
  ssize_t written = write(out, text, (size_t)(t - text));
  (void)written;
  _exit(1);
}

static void on_alarm(int signal) {
  if (test.since == 0) return;
  int before = errno;
  int64_t now = now_ns();
  if (test.rang == 0) test.rang = now;
  int64_t patience = (test.rang - test.since) / 3;
  if (now - test.rang > patience) give_up(now);
  ring_in((long)(patience / 5000000) + 1);
  ocamls(signal);
  errno = before;
}

/* once, in so many milliseconds; 0: not any more. By then OCaml has a handler of its own */
value hunt_alarm_in(value ms) {
  struct sigaction now;
  test.rang = 0;
  if (Long_val(ms) > 0 && sigaction(SIGALRM, NULL, &now) == 0 && now.sa_handler != on_alarm) {
    ocamls = now.sa_handler;
    now.sa_handler = on_alarm;
    sigaction(SIGALRM, &now, NULL);
  }
  ring_in(Long_val(ms));
  return Val_unit;
}

static void keep(char *to, size_t room, value text) {
  size_t n = caml_string_length(text);
  if (n >= room) n = room - 1;
  memcpy(to, String_val(text), n);
  to[n] = 0;
}

/* the test that runs from now on, and the mark of one that failed */
value hunt_alarm_test(value mark, value name, value file, value line, value since) {
  keep(test.mark, sizeof test.mark, mark);
  keep(test.name, sizeof test.name, name);
  keep(test.file, sizeof test.file, file);
  test.heard[0] = 0;
  test.line = Long_val(line);
  test.thread = pthread_self();
  test.rang = 0;
  test.since = Long_val(since);
  return Val_unit;
}

/* whether this is the thread it runs in */
value hunt_alarm_here(value unit) { (void)unit; return Val_bool(pthread_equal(pthread_self(), test.thread)); }

value hunt_alarm_over(value unit) { (void)unit; test.since = 0; return Val_unit; }

/* what there is to say of it */
value hunt_alarm_heard(value words) { keep(test.heard, sizeof test.heard, words); return Val_unit; }

/* ── the time of day (hunt_clock.c) ── */

extern void hunt_clock_move(int64_t);
extern int64_t hunt_clock_moved(void);
extern int64_t hunt_clock_real(void);

value hunt_move_clock(value ns) { hunt_clock_move(Long_val(ns)); return Val_unit; }
value hunt_clock_moved_by(value unit) { (void)unit; return Val_long(hunt_clock_moved()); }
value hunt_real_ns(value unit) { (void)unit; return Val_long(hunt_clock_real()); }

/* whether this program asks the clock above: not where these stubs are a library that ocamlrun loads */
value hunt_clock_can_move(value unit) {
  (void)unit;
  Dl_info here, program;
  return Val_bool(dladdr((void *)hunt_clock_move, &here) && dladdr((void *)caml_alloc_small, &program) && here.dli_fbase == program.dli_fbase);
}
