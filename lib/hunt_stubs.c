/* Start a program in a session of its own, so that kill(-pid) later reaches everything it started, however deep. */
#define _GNU_SOURCE
#include <caml/alloc.h>
#include <caml/callback.h>
#include <caml/fail.h>
#include <caml/memory.h>
#include <caml/mlvalues.h>
#include <caml/unixsupport.h>
#include <fcntl.h>
#include <signal.h>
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

/* a pipe that no program inherits */
static int private_pipe(int ends[2]) {
#ifdef __APPLE__
  if (pipe(ends) != 0) return -1;
  fcntl(ends[0], F_SETFD, FD_CLOEXEC);
  fcntl(ends[1], F_SETFD, FD_CLOEXEC);
  return 0;
#else
  return pipe2(ends, O_CLOEXEC);
#endif
}

/* whether so many bytes came before the end */
static int heard(int fd, void *into, size_t n) {
  ssize_t got;
  while ((got = read(fd, into, n)) < 0 && errno == EINTR) {}
  return got == (ssize_t)n;
}

extern char **environ;

/* The child, from fork to exec: nothing but system calls. */
static void become(char **argv, char **env, const char *dir, int in, int out, const char *log, const char *err, int gate, int tell) {
  char go;
  setsid();
  (void)!write(tell, "", 1);
  if (!heard(gate, &go, 1)) _exit(127);
  /* ordinary signals, whatever the runner blocks or ignores */
  sigset_t none;
  sigemptyset(&none);
  signal(SIGPIPE, SIG_DFL);
  signal(SIGINT, SIG_DFL);
  signal(SIGTERM, SIG_DFL);
  sigprocmask(SIG_SETMASK, &none, NULL);
  if (in < 0) in = open("/dev/null", O_RDONLY | O_CLOEXEC);
  if (out < 0) out = open(log, O_WRONLY | O_CREAT | O_APPEND | O_CLOEXEC, 0644);
  int errors = *err != 0 ? open(err, O_WRONLY | O_CREAT | O_APPEND | O_CLOEXEC, 0644) : out;
  if (in >= 0 && out >= 0 && errors >= 0 && dup2(in, 0) >= 0 && dup2(out, 1) >= 0 && dup2(errors, 2) >= 0 && chdir(dir) == 0) {
    environ = env;
    execvp(argv[0], argv + 1);
  }
  int why = errno;
  (void)!write(tell, &why, sizeof why);
  _exit(127);
}

/* (the program's file, then its argv), environment, working folder, (stdin or -1 for none, a descriptor for the output or -1, else a
   file for it, a file for stderr or "" for the same), who has to know -> pid

   The runner may be killed at any moment, and then somebody has to know what to end. So the child has its session first, waits until
   [known] has its pid, and ends if we do. posix_spawn has no such moment; and an emulated system (qemu) returns from it before the child
   has a session, and says that a program started which does not exist. */
value hunt_spawn(value argv, value env, value cwd, value io, value known) {
  CAMLparam5(argv, env, cwd, io, known);
  CAMLlocal1(said);
  int gate[2], tell[2], why = 0, raised = 0;
  char ready;
  if (private_pipe(gate) != 0) uerror("spawn", Field(argv, 0));
  if (private_pipe(tell) != 0) {
    why = errno;
    close(gate[0]);
    close(gate[1]);
    unix_error(why, "spawn", Field(argv, 0));
  }
  char **a = strings(argv), **e = strings(env);
  pid_t pid = fork();
  if (pid == 0) {
    close(gate[1]);
    become(a, e, String_val(cwd), Int_val(Field(io, 0)), Int_val(Field(io, 1)), String_val(Field(io, 2)), String_val(Field(io, 3)), gate[0], tell[1]);
  }
  if (pid < 0) why = errno;
  free(a);
  free(e);
  close(gate[0]);
  close(tell[1]);
  if (pid > 0 && heard(tell[0], &ready, 1)) {
    said = caml_callback_exn(known, Val_long(pid));
    raised = Is_exception_result(said);
    if (raised) said = Extract_exception(said);
    else (void)!write(gate[1], "", 1);
  }
  close(gate[1]);
  /* what it could not do, or the end of the pipe: the program has taken over */
  if (pid > 0 && (heard(tell[0], &why, sizeof why) || raised)) while (waitpid(pid, NULL, 0) < 0 && errno == EINTR) {}
  close(tell[0]);
  if (raised) caml_raise(said);
  if (why != 0) unix_error(why, "spawn", Field(argv, 0));
  CAMLreturn(Val_long(pid));
}

/* kill -9 for a program and all that it started -> whether nobody is left. macOS misses one that is being started at this moment, for
   the signal goes to those who were there before: ask again, until it is so. Linux misses none, and counts the dead too: where no init
   collects them, as in many a container, they are there for ever. */
value hunt_end_group(value pid) {
  int somebody = kill(-Long_val(pid), SIGKILL) == 0;
#ifdef __linux__
  somebody = 0;
#endif
  return Val_bool(!somebody);
}
