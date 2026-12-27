/* Begin and end of a program under Linux or the Linux layer of FortOS, its arguments, variables and clock */
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <signal.h>
#include <time.h>
#include <sys/time.h>
#include <unistd.h>
#include <errno.h>
#include "system.h"

int main(int count, char **arguments, char **variables);
int errno;
char **environ;
static void (*exit_actions[32])(void);
static int exit_count;

long __call6(long number, long a, long b, long c, long d, long e, long f)
{
  long answer = _ffc_linux(number, a, b, c, d, e, f);
  if (answer >= 0 || answer < -4095) return answer;
  errno = -answer;
  return -1;
}

long __call(long number, long a, long b, long c) { return __call6(number, a, b, c, 0, 0, 0); }

void _ffc_start(void)
{
  long length = _ffc_linux(c_arguments, 0, 0, 0, 0, 0, 0), i, *counts = malloc(length + 16);
  char *text = (char *)(counts + 2), **list;
  _ffc_linux(c_arguments, (long)counts, length, 0, 0, 0, 0);
  list = malloc((counts[0] + counts[1] + 2) * sizeof *list);
  environ = list + counts[0] + 1;
  for (i = 0; i < counts[0] + counts[1]; i++) {
    list[i + (i >= counts[0])] = text;
    text += strlen(text) + 1;
  }
  list[counts[0]] = environ[counts[1]] = 0;
  exit(main(counts[0], list, environ));
}

int atexit(void (*action)(void))
{
  if (exit_count == 32) return -1;
  exit_actions[exit_count++] = action;
  return 0;
}

void _exit(int status) { _ffc_stop_program(status & 255); }

void exit(int status)
{
  while (exit_count > 0) exit_actions[--exit_count]();
  __flush_all();
  _exit(status);
}

void abort(void)
{
  raise(SIGABRT);
  _exit(134);
}

void __assert_failed(const char *text, const char *file, int line)
{
  fprintf(stderr, "%s:%d: assertion failed: %s\n", file, line, text);
  abort();
}

/* ------ Variables */

static int variable(const char *name, long length)         /* its place in environ, or that of the end */
{
  int i;
  for (i = 0; environ[i]; i++)
    if (!strncmp(environ[i], name, length) && environ[i][length] == '=') break;
  return i;
}

char *getenv(const char *name)
{
  int i = variable(name, strlen(name));
  return environ[i] ? environ[i] + strlen(name) + 1 : 0;
}

int putenv(char *text)
{
  static char **own;
  char *end = strchr(text, '='), **larger;
  int i;
  if (!end) return unsetenv(text);
  i = variable(text, end - text);
  if (!environ[i]) {
    larger = malloc((i + 2) * sizeof *larger);
    memcpy(larger, environ, i * sizeof *larger);
    larger[i + 1] = 0;
    free(own);
    environ = own = larger;
  }
  environ[i] = text;
  return 0;
}

int setenv(const char *name, const char *value, int replaces)
{
  char *text;
  if (!*name || strchr(name, '=')) {
    errno = EINVAL;
    return -1;
  }
  if (!replaces && getenv(name)) return 0;
  text = malloc(strlen(name) + strlen(value) + 2);
  sprintf(text, "%s=%s", name, value);
  return putenv(text);
}

int unsetenv(const char *name)
{
  int i = variable(name, strlen(name));
  for (; environ[i]; i++) environ[i] = environ[i + 1];
  return 0;
}

/* ------ Time */

int clock_gettime(int clock, struct timespec *result) { return __call(c_clock_gettime, clock, (long)result, 0); }
int nanosleep(const struct timespec *time, struct timespec *rest) { return __call(c_nanosleep, (long)time, (long)rest, 0); }

int gettimeofday(struct timeval *result, void *zone)
{
  struct timespec now;
  if (clock_gettime(CLOCK_REALTIME, &now)) return -1;
  result->tv_sec = now.tv_sec;
  result->tv_usec = now.tv_nsec / 1000;
  return 0;
}

time_t time(time_t *place)
{
  struct timespec now;
  clock_gettime(CLOCK_REALTIME, &now);
  if (place) *place = now.tv_sec;
  return now.tv_sec;
}

clock_t clock(void)
{
  struct timespec now;
  if (clock_gettime(CLOCK_PROCESS_CPUTIME_ID, &now) && clock_gettime(CLOCK_MONOTONIC, &now)) return -1;
  return now.tv_sec * CLOCKS_PER_SEC + now.tv_nsec / 1000;
}

unsigned sleep(unsigned seconds)
{
  struct timespec time, rest;
  time.tv_sec = seconds;
  time.tv_nsec = 0;
  rest = time;
  return nanosleep(&time, &rest) ? rest.tv_sec + (rest.tv_nsec > 0) : 0;
}

int usleep(unsigned microseconds)
{
  struct timespec time;
  time.tv_sec = microseconds / 1000000;
  time.tv_nsec = microseconds % 1000000 * 1000;
  return nanosleep(&time, 0);
}
