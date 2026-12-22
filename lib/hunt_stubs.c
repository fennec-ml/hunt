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

static char **strings(value a) {
  mlsize_t n = Wosize_val(a);
  char **out = calloc(n + 1, sizeof(char *));
  if (out == NULL) caml_raise_out_of_memory();
  for (mlsize_t i = 0; i < n; i++) out[i] = (char *)String_val(Field(a, i));
  return out;
}

/* argv, environment, working folder, file for stdout and stderr -> pid */
value hunt_spawn(value argv, value env, value cwd, value log) {
  CAMLparam4(argv, env, cwd, log);
  posix_spawn_file_actions_t files;
  posix_spawnattr_t attr;
  sigset_t none, dflt;
  pid_t pid = 0;
  posix_spawn_file_actions_init(&files);
  posix_spawnattr_init(&attr);
  posix_spawn_file_actions_addopen(&files, 0, "/dev/null", O_RDONLY, 0);
  posix_spawn_file_actions_addopen(&files, 1, String_val(log), O_WRONLY | O_CREAT | O_APPEND, 0644);
  posix_spawn_file_actions_adddup2(&files, 1, 2);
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
  int err = posix_spawnp(&pid, a[0], &files, &attr, a, e); /* no OCaml allocation while a and e are in use */
  free(a);
  free(e);
  posix_spawn_file_actions_destroy(&files);
  posix_spawnattr_destroy(&attr);
  if (err != 0) unix_error(err, "spawn", Field(argv, 0));
  CAMLreturn(Val_long(pid));
}
