/* Processes, signals and the terminal of Linux (POSIX). A module of WebAssembly cannot copy itself, so there is no fork, and a program
   starts others with posix_spawn */
#include <stdio.h>
#include <stdlib.h>
#include <stdarg.h>
#include <string.h>
#include <errno.h>
#include <fcntl.h>
#include <poll.h>
#include <signal.h>
#include <spawn.h>
#include <termios.h>
#include <unistd.h>
#include <sys/ioctl.h>
#include <sys/resource.h>
#include <sys/select.h>
#include <sys/stat.h>
#include <sys/utsname.h>
#include <sys/wait.h>
#include "system.h"

pid_t getpid(void) { return __call(c_getpid, 0, 0, 0); }
pid_t getppid(void) { return __call(c_getppid, 0, 0, 0); }
pid_t getpgrp(void) { return __call(c_getpgrp, 0, 0, 0); }
pid_t setsid(void) { return __call(c_setsid, 0, 0, 0); }
int setpgid(pid_t process, pid_t group) { return __call(c_setpgid, process, group, 0); }
uid_t getuid(void) { return __call(c_getuid, 0, 0, 0); }
uid_t geteuid(void) { return __call(c_geteuid, 0, 0, 0); }
gid_t getgid(void) { return __call(c_getgid, 0, 0, 0); }
gid_t getegid(void) { return __call(c_getegid, 0, 0, 0); }
int getpagesize(void) { return 4096; }
int uname(struct utsname *result) { return __call(c_uname, (long)result, 0, 0); }
int getrusage(int who, struct rusage *result) { return __call(c_getrusage, who, (long)result, 0); }

long sysconf(int name)
{
  if (name == _SC_PAGESIZE) return 4096;
  if (name == _SC_CLK_TCK) return 100;
  if (name == _SC_OPEN_MAX) return 1024;
  if (name == _SC_NPROCESSORS_ONLN) return 1;
  if (name == _SC_ARG_MAX) return 131072;
  errno = EINVAL;
  return -1;
}

/* ------ Children */

pid_t waitpid(pid_t process, int *status, int options) { return __call6(c_wait4, process, (long)status, options, 0, 0, 0); }
pid_t wait(int *status) { return waitpid(-1, status, 0); }

int posix_spawn_file_actions_init(posix_spawn_file_actions_t *actions)
{
  memset(actions, 0, sizeof *actions);
  return 0;
}

static int add_action(posix_spawn_file_actions_t *actions, int kind, int from, int to, char *name)
{
  struct __action *larger;
  if (actions->count % 8 == 0) {
    larger = realloc(actions->list, (actions->count + 8) * sizeof *larger);
    if (!larger) return ENOMEM;
    actions->list = larger;
  }
  larger = &actions->list[actions->count++];
  larger->kind = kind;
  larger->from = from;
  larger->to = to;
  larger->way = larger->mode = 0;
  larger->name = name;
  return 0;
}

int posix_spawn_file_actions_adddup2(posix_spawn_file_actions_t *actions, int from, int to)
{
  return add_action(actions, 0, from, to, 0);
}

int posix_spawn_file_actions_addclose(posix_spawn_file_actions_t *actions, int number)
{
  return add_action(actions, 1, number, 0, 0);
}

int posix_spawn_file_actions_addchdir_np(posix_spawn_file_actions_t *actions, const char *name)
{
  return add_action(actions, 2, 0, 0, strdup(name));
}

int posix_spawn_file_actions_addopen(posix_spawn_file_actions_t *actions, int number, const char *name, int way, mode_t mode)
{
  int result = add_action(actions, 3, 0, number, strdup(name));
  if (result) return result;
  actions->list[actions->count - 1].way = way;
  actions->list[actions->count - 1].mode = mode;
  return 0;
}

int posix_spawn_file_actions_destroy(posix_spawn_file_actions_t *actions)
{
  int i;
  for (i = 0; i < actions->count; i++) free(actions->list[i].name);
  free(actions->list);
  return posix_spawn_file_actions_init(actions);
}

/* The system knows dup2, close and the folder. A file to be opened is opened here, above all numbers that the actions name */
int posix_spawn(pid_t *process, const char *path, const posix_spawn_file_actions_t *actions, const posix_spawnattr_t *attributes,
                char *const arguments[], char *const variables[])
{
  int count = actions ? actions->count : 0, above = 3, i, number, way, opened = 0, result = 0;
  int (*list)[3] = malloc((2 * count + 1) * sizeof *list), n = 0;
  long answer;
  for (i = 0; i < count; i++) {
    if (actions->list[i].kind != 2 && actions->list[i].to >= above) above = actions->list[i].to + 1;
    if (actions->list[i].kind < 2 && actions->list[i].from >= above) above = actions->list[i].from + 1;
  }
  for (i = 0; i < count && !result; i++, n++) {
    struct __action *action = &actions->list[i];
    list[n][0] = action->kind;
    list[n][1] = action->from;
    list[n][2] = action->to;
    if (action->kind == 2) list[n][1] = (int)(long)action->name;
    if (action->kind != 3) continue;
    way = action->way & ~O_CLOEXEC;
    number = open(action->name, way | O_CLOEXEC, action->mode);
    if (number >= 0 && number < above) {
      way = number;
      number = fcntl(way, F_DUPFD_CLOEXEC, above);
      close(way);
    }
    if (number < 0) result = errno;
    list[n][0] = 0;
    list[n][1] = number;
    if (number >= 0) opened++;
  }
  if (!result) {
    answer = _ffc_linux(c_spawn, (long)path, (long)arguments, (long)variables, (long)list, n, 0);
    if (answer < 0) result = -answer; else if (process) *process = answer;
  }
  for (i = 0; i < n && opened > 0; i++)
    if (actions->list[i].kind == 3 && list[i][1] >= 0) close(list[i][1]);
  free(list);
  return result;
}

int posix_spawnp(pid_t *process, const char *name, const posix_spawn_file_actions_t *actions, const posix_spawnattr_t *attributes,
                 char *const arguments[], char *const variables[])
{
  const char *folders = getenv("PATH");
  char path[FILENAME_MAX];
  int length, result, last = ENOENT;
  if (strchr(name, '/')) return posix_spawn(process, name, actions, attributes, arguments, variables);
  if (!folders) folders = "/usr/bin:/bin";
  for (;; folders += length + 1) {
    length = strcspn(folders, ":");
    if (length + strlen(name) + 2 < FILENAME_MAX) {
      sprintf(path, "%.*s%s%s", length, folders, length ? "/" : "", name);
      result = posix_spawn(process, path, actions, attributes, arguments, variables);
      if (result != ENOENT && result != ENOTDIR && result != EACCES) return result;
      if (result == EACCES) last = result;
    }
    if (!folders[length]) return last;
  }
}

int posix_spawnattr_init(posix_spawnattr_t *attributes) { return 0; }
int posix_spawnattr_destroy(posix_spawnattr_t *attributes) { return 0; }

static pid_t start_shell(const char *command, const posix_spawn_file_actions_t *actions)
{
  char *arguments[4];
  pid_t process;
  int result;
  arguments[0] = "sh";
  arguments[1] = "-c";
  arguments[2] = (char *)command;
  arguments[3] = 0;
  result = posix_spawn(&process, "/bin/sh", actions, 0, arguments, environ);
  if (!result) return process;
  errno = result;
  return -1;
}

int system(const char *command)
{
  int status;
  pid_t process, answer;
  if (!command) return access("/bin/sh", X_OK) == 0;
  fflush(0);
  process = start_shell(command, 0);
  if (process < 0) return -1;
  do answer = waitpid(process, &status, 0); while (answer < 0 && errno == EINTR);
  return answer < 0 ? -1 : status;
}

static struct child { FILE *stream; pid_t process; struct child *next; } *children;

FILE *popen(const char *command, const char *mode)
{
  posix_spawn_file_actions_t actions;
  struct child *child;
  int ends[2], reads = mode[0] == 'r';
  pid_t process;
  if (pipe(ends)) return 0;
  fcntl(ends[!reads], F_SETFD, FD_CLOEXEC);
  posix_spawn_file_actions_init(&actions);
  posix_spawn_file_actions_adddup2(&actions, ends[reads], reads);
  if (ends[reads] != reads) posix_spawn_file_actions_addclose(&actions, ends[reads]);
  process = start_shell(command, &actions);
  posix_spawn_file_actions_destroy(&actions);
  close(ends[reads]);
  if (process < 0) {
    close(ends[!reads]);
    return 0;
  }
  child = malloc(sizeof *child);
  child->stream = fdopen(ends[!reads], mode);
  child->process = process;
  child->next = children;
  children = child;
  return child->stream;
}

int pclose(FILE *stream)
{
  struct child **place, *child;
  int status = -1;
  pid_t answer;
  for (place = &children; *place && (*place)->stream != stream; place = &(*place)->next) ;
  child = *place;
  if (!child) return -1;
  fclose(stream);
  do answer = waitpid(child->process, &status, 0); while (answer < 0 && errno == EINTR);
  *place = child->next;
  free(child);
  return answer < 0 ? -1 : status;
}

/* ------ Signals. The bits of a set are the signals from 1 on */

struct system_action { void (*handler)(int); unsigned long flags; void (*restorer)(void); sigset_t mask; };

int sigaction(int number, const struct sigaction *new, struct sigaction *old)
{
  struct system_action action, before;
  if (new) {
    action.handler = new->sa_handler;
    action.flags = new->sa_flags;
    action.restorer = 0;
    action.mask = new->sa_mask;
  }
  if (__call6(c_sigaction, number, new ? (long)&action : 0, old ? (long)&before : 0, sizeof(sigset_t), 0, 0) < 0) return -1;
  if (old) {
    old->sa_handler = before.handler;
    old->sa_flags = before.flags;
    old->sa_mask = before.mask;
  }
  return 0;
}

__signal_action signal(int number, __signal_action action)
{
  struct sigaction new, old;
  new.sa_handler = action;
  new.sa_flags = SA_RESTART;
  new.sa_mask = 0;
  return sigaction(number, &new, &old) ? SIG_ERR : old.sa_handler;
}

int kill(pid_t process, int number) { return __call(c_kill, process, number, 0); }
int raise(int number) { return kill(getpid(), number); }
unsigned alarm(unsigned seconds) { return __call(c_alarm, seconds, 0, 0); }
int pause(void) { return __call(c_pause, 0, 0, 0); }
int sigprocmask(int how, const sigset_t *new, sigset_t *old)
{
  return __call6(c_sigprocmask, how, (long)new, (long)old, sizeof(sigset_t), 0, 0);
}

int sigemptyset(sigset_t *set)
{
  *set = 0;
  return 0;
}

int sigfillset(sigset_t *set)
{
  *set = -1;
  return 0;
}

int sigaddset(sigset_t *set, int number)
{
  *set |= 1UL << (number - 1);
  return 0;
}

int sigdelset(sigset_t *set, int number)
{
  *set &= ~(1UL << (number - 1));
  return 0;
}

int sigismember(const sigset_t *set, int number) { return *set >> (number - 1) & 1; }

/* ------ Waiting for files, and the terminal */

int poll(struct pollfd *files, nfds_t count, int milliseconds) { return __call(c_poll, (long)files, count, milliseconds); }

int select(int count, fd_set *reads, fd_set *writes, fd_set *others, struct timeval *time)
{
  return __call6(c_select, count, (long)reads, (long)writes, (long)others, (long)time, 0);
}

int tcgetattr(int number, struct termios *result) { return ioctl(number, TCGETS, result); }
int tcsetattr(int number, int when, const struct termios *settings) { return ioctl(number, TCSETS + when, settings); }
int tcflush(int number, int queue) { return ioctl(number, TCFLSH, (long)queue); }
int tcdrain(int number) { return ioctl(number, TCSBRK, 1L); }
int tcsetpgrp(int number, pid_t group) { return ioctl(number, TIOCSPGRP, &group); }

pid_t tcgetpgrp(int number)
{
  pid_t group;
  return ioctl(number, TIOCGPGRP, &group) ? -1 : group;
}

int isatty(int number)
{
  struct termios settings;
  return tcgetattr(number, &settings) == 0;
}

char *ttyname(int number) { return isatty(number) ? "/dev/tty" : 0; }
speed_t cfgetospeed(const struct termios *settings) { return settings->c_cflag & 0x100f; }
speed_t cfgetispeed(const struct termios *settings) { return cfgetospeed(settings); }

int cfsetospeed(struct termios *settings, speed_t speed)
{
  settings->c_cflag = settings->c_cflag & ~0x100fU | speed;
  return 0;
}

int cfsetispeed(struct termios *settings, speed_t speed) { return 0; }

void cfmakeraw(struct termios *settings)
{
  settings->c_iflag &= ~(IGNBRK | BRKINT | PARMRK | ISTRIP | INLCR | IGNCR | ICRNL | IXON);
  settings->c_oflag &= ~OPOST;
  settings->c_lflag &= ~(ECHO | ECHONL | ICANON | ISIG | IEXTEN);
  settings->c_cflag = settings->c_cflag & ~(CSIZE | PARENB) | CS8;
  settings->c_cc[VMIN] = 1;
  settings->c_cc[VTIME] = 0;
}
