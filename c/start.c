/* Begin and end of a program. */
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <signal.h>
#include <time.h>
#include <sys/time.h>
#include <sys/mman.h>
#include <unistd.h>
#include <errno.h>
#include "files.h"

int main(int count, char **arguments);
int errno;

#define MOST_ARGUMENTS 4000
static char *arguments[MOST_ARGUMENTS + 1];
static void (*exit_actions[32])(void);
static int exit_count;

void _ffc_start(void)
{
  int count = __read_files(arguments, MOST_ARGUMENTS);
  exit(main(count, arguments));
}

int atexit(void (*action)(void))
{
  if (exit_count == 32) return -1;
  exit_actions[exit_count++] = action;
  return 0;
}

void _exit(int status)
{
  __write_files();
  _ffc_stop_program(status & 255);
}

void exit(int status)
{
  while (exit_count > 0) exit_actions[--exit_count]();
  _exit(status);
}

void abort(void)
{
  fputs("abort\n", stderr);
  _exit(134);
}

void __assert_failed(const char *text, const char *file, int line)
{
  fprintf(stderr, "%s:%d: assertion failed: %s\n", file, line, text);
  _exit(134);
}

/* What a program without an operating system around it finds: no variables, no signals, no clock */
char *getenv(const char *name) { return 0; }
int system(const char *command) { return -1; }
int execvp(const char *path, char *const *arguments) { return -1; }
int mprotect(void *place, size_t bytes, int rights) { return -1; }
int gettimeofday(struct timeval *result, void *zone)
{
  result->tv_sec = result->tv_usec = 0;
  return 0;
}
__signal_action signal(int number, __signal_action action) { return SIG_DFL; }
int raise(int number) { _exit(128 + number); return 0; }
pid_t getpid(void) { return 1; }
uid_t getuid(void) { return 0; }
gid_t getgid(void) { return 0; }
int getpagesize(void) { return 4096; }
int isatty(int number) { return 0; }

time_t time(time_t *place)
{
  if (place) *place = 0;
  return 0;
}

clock_t clock(void) { return 0; }
