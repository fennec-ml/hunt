/* Start a program in a session of its own, so that one kill(-pid) later reaches everything it started, however
   deep. posix_spawn rather than fork: the runner has threads, domains and an event loop. */
#define _GNU_SOURCE
#include <caml/alloc.h>
#include <caml/fail.h>
#include <caml/memory.h>
#include <caml/mlvalues.h>
#include <caml/unixsupport.h>
#include <fcntl.h>
#include <signal.h>
#include <spawn.h>
#include <stdlib.h>
#include <errno.h>
#include <sys/ioctl.h>
#include <sys/wait.h>
#include <termios.h>
#include <unistd.h>

static char **strings(value a) {
  mlsize_t n = Wosize_val(a);
  char **out = calloc(n + 1, sizeof(char *));
  if (out == NULL) caml_raise_out_of_memory();
  for (mlsize_t i = 0; i < n; i++) out[i] = (char *)String_val(Field(a, i));
  return out;
}

/* a terminal of this size: (ours, the program's). It neither repeats what is typed nor changes line ends. */
value hunt_terminal(value columns, value rows) {
  CAMLparam2(columns, rows);
  int ours = posix_openpt(O_RDWR | O_NOCTTY), theirs = -1;
  if (ours >= 0 && grantpt(ours) == 0 && unlockpt(ours) == 0) theirs = open(ptsname(ours), O_RDWR | O_NOCTTY);
  if (theirs < 0) {
    if (ours >= 0) close(ours);
    uerror("terminal", Nothing);
  }
  fcntl(ours, F_SETFD, FD_CLOEXEC);
  fcntl(theirs, F_SETFD, FD_CLOEXEC);
  struct winsize size = {.ws_col = Int_val(columns), .ws_row = Int_val(rows)};
  ioctl(theirs, TIOCSWINSZ, &size);
  struct termios t;
  if (tcgetattr(theirs, &t) == 0) {
    t.c_lflag &= ~ECHO;
    t.c_oflag &= ~ONLCR;
    tcsetattr(theirs, TCSANOW, &t);
  }
  value r = caml_alloc_small(2, 0);
  Field(r, 0) = Val_int(ours);
  Field(r, 1) = Val_int(theirs);
  CAMLreturn(r);
}

#ifndef POSIX_SPAWN_SETSID
extern char **environ;

/* The same where posix_spawn makes no sessions, as on FreeBSD. Between fork and exec there is nothing but system calls. */
static pid_t forked(value argv, value env, value cwd, value io) {
  int in = Int_val(Field(io, 0)), out = Int_val(Field(io, 1));
  const char *log = String_val(Field(io, 2)), *err = String_val(Field(io, 3)), *dir = String_val(cwd);
  int tell[2], why = 0;
  if (pipe(tell) != 0) uerror("spawn", Field(argv, 0));
  fcntl(tell[0], F_SETFD, FD_CLOEXEC);
  fcntl(tell[1], F_SETFD, FD_CLOEXEC);
  char **a = strings(argv), **e = strings(env);
  pid_t pid = fork();
  if (pid == 0) {
    sigset_t none;
    signal(SIGPIPE, SIG_DFL);
    signal(SIGINT, SIG_DFL);
    signal(SIGTERM, SIG_DFL);
    sigemptyset(&none);
    sigprocmask(SIG_SETMASK, &none, NULL);
    setsid();
    if (in < 0) in = open("/dev/null", O_RDONLY);
    if (out < 0) out = open(log, O_WRONLY | O_CREAT | O_APPEND, 0644);
    int errors = *err != 0 ? open(err, O_WRONLY | O_CREAT | O_APPEND, 0644) : out;
    if (in >= 0 && out >= 0 && errors >= 0 && dup2(in, 0) >= 0 && dup2(out, 1) >= 0 && dup2(errors, 2) >= 0 && chdir(dir) == 0) {
      environ = e;
      execvp(a[0], a);
    }
    why = errno;
    (void)!write(tell[1], &why, sizeof why);
    _exit(127);
  }
  if (pid < 0) why = errno;
  free(a);
  free(e);
  close(tell[1]);
  if (pid > 0 && read(tell[0], &why, sizeof why) == sizeof why) waitpid(pid, NULL, 0);
  close(tell[0]);
  if (why != 0) unix_error(why, "spawn", Field(argv, 0));
  return pid;
}
#endif

/* argv, environment, working folder, (stdin or -1 for none, a descriptor for the output or -1, else a file for it,
   a file for stderr or "" for the same) -> pid */
value hunt_spawn(value argv, value env, value cwd, value io) {
  CAMLparam4(argv, env, cwd, io);
#ifndef POSIX_SPAWN_SETSID
  CAMLreturn(Val_long(forked(argv, env, cwd, io)));
#else
  int in = Int_val(Field(io, 0)), out = Int_val(Field(io, 1));
  value log = Field(io, 2), err = Field(io, 3);
  posix_spawn_file_actions_t files;
  posix_spawnattr_t attr;
  sigset_t none, dflt;
  pid_t pid = 0;
  posix_spawn_file_actions_init(&files);
  posix_spawnattr_init(&attr);
  if (in >= 0) posix_spawn_file_actions_adddup2(&files, in, 0);
  else posix_spawn_file_actions_addopen(&files, 0, "/dev/null", O_RDONLY, 0);
  if (out >= 0) posix_spawn_file_actions_adddup2(&files, out, 1);
  else posix_spawn_file_actions_addopen(&files, 1, String_val(log), O_WRONLY | O_CREAT | O_APPEND, 0644);
  if (caml_string_length(err) > 0) posix_spawn_file_actions_addopen(&files, 2, String_val(err), O_WRONLY | O_CREAT | O_APPEND, 0644);
  else posix_spawn_file_actions_adddup2(&files, 1, 2);
#ifdef __APPLE__ /* renamed in macOS 26; the old name is the one every supported system has */
#pragma clang diagnostic push
#pragma clang diagnostic ignored "-Wdeprecated-declarations"
#endif
  posix_spawn_file_actions_addchdir_np(&files, String_val(cwd));
#ifdef __APPLE__
#pragma clang diagnostic pop
#endif
  /* the child starts with ordinary signals, whatever the runner blocks or ignores */
  sigemptyset(&none);
  sigemptyset(&dflt);
  sigaddset(&dflt, SIGPIPE);
  sigaddset(&dflt, SIGINT);
  sigaddset(&dflt, SIGTERM);
  posix_spawnattr_setsigmask(&attr, &none);
  posix_spawnattr_setsigdefault(&attr, &dflt);
  posix_spawnattr_setflags(&attr, POSIX_SPAWN_SETSID | POSIX_SPAWN_SETSIGMASK | POSIX_SPAWN_SETSIGDEF);
  char **a = strings(argv), **e = strings(env);
  int failed = posix_spawnp(&pid, a[0], &files, &attr, a, e); /* no OCaml allocation while a and e are in use */
  free(a);
  free(e);
  posix_spawn_file_actions_destroy(&files);
  posix_spawnattr_destroy(&attr);
  if (failed != 0) unix_error(failed, "spawn", Field(argv, 0));
  CAMLreturn(Val_long(pid));
#endif
}
