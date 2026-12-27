/* Files and folders of Linux (POSIX) */
#include <stdio.h>
#include <stdlib.h>
#include <stdarg.h>
#include <string.h>
#include <errno.h>
#include <fcntl.h>
#include <unistd.h>
#include <dirent.h>
#include <utime.h>
#include <sys/stat.h>
#include <sys/time.h>
#include "system.h"

int open(const char *name, int way, ...)
{
  va_list list;
  int mode = 0;
  if (way & O_CREAT) {
    va_start(list, way);
    mode = va_arg(list, int);
    va_end(list);
  }
  return __call(c_open, (long)name, way, mode);
}

int fcntl(int number, int command, ...)
{
  va_list list;
  long argument;
  va_start(list, command);
  argument = va_arg(list, long);
  va_end(list);
  return __call(c_fcntl, number, command, argument);
}

int ioctl(int number, unsigned long command, ...)
{
  va_list list;
  long argument;
  va_start(list, command);
  argument = va_arg(list, long);
  va_end(list);
  return __call(c_ioctl, number, command, argument);
}

int creat(const char *name, mode_t mode) { return open(name, O_WRONLY | O_CREAT | O_TRUNC, mode); }
ssize_t read(int number, void *to, size_t bytes) { return __call(c_read, number, (long)to, bytes); }
ssize_t write(int number, const void *from, size_t bytes) { return __call(c_write, number, (long)from, bytes); }
ssize_t pread(int number, void *to, size_t bytes, off_t place) { return __call6(c_pread, number, (long)to, bytes, place, 0, 0); }
ssize_t pwrite(int number, const void *from, size_t bytes, off_t place)
{
  return __call6(c_pwrite, number, (long)from, bytes, place, 0, 0);
}
off_t lseek(int number, off_t place, int origin) { return __call(c_lseek, number, place, origin); }
int close(int number) { return __call(c_close, number, 0, 0); }
int fsync(int number) { return __call(c_fsync, number, 0, 0); }
int fdatasync(int number) { return fsync(number); }
int ftruncate(int number, off_t length) { return __call(c_ftruncate, number, length, 0); }
int truncate(const char *name, off_t length) { return __call(c_truncate, (long)name, length, 0); }
int dup(int number) { return __call(c_dup, number, 0, 0); }
int dup2(int number, int other) { return __call(c_dup2, number, other, 0); }
int pipe(int *numbers) { return __call(c_pipe, (long)numbers, 0, 0); }

int stat(const char *name, struct stat *result) { return __call(c_stat, (long)name, (long)result, 0); }
int lstat(const char *name, struct stat *result) { return __call(c_lstat, (long)name, (long)result, 0); }
int fstat(int number, struct stat *result) { return __call(c_fstat, number, (long)result, 0); }
int access(const char *name, int rights) { return __call(c_access, (long)name, rights, 0); }
int chmod(const char *name, mode_t mode) { return __call(c_chmod, (long)name, mode, 0); }
int fchmod(int number, mode_t mode) { return __call(c_fchmod, number, mode, 0); }
int chown(const char *name, uid_t user, gid_t group) { return __call(c_chown, (long)name, user, group); }
int fchown(int number, uid_t user, gid_t group) { return __call(c_fchown, number, user, group); }
mode_t umask(mode_t mask) { return __call(c_umask, mask, 0, 0); }
int unlink(const char *name) { return __call(c_unlink, (long)name, 0, 0); }
int rmdir(const char *name) { return __call(c_rmdir, (long)name, 0, 0); }
int mkdir(const char *name, mode_t mode) { return __call(c_mkdir, (long)name, mode, 0); }
int link(const char *old, const char *new) { return __call(c_link, (long)old, (long)new, 0); }
int symlink(const char *to, const char *name) { return __call(c_symlink, (long)to, (long)name, 0); }
ssize_t readlink(const char *name, char *to, size_t room) { return __call(c_readlink, (long)name, (long)to, room); }
int rename(const char *old, const char *new) { return __call(c_rename, (long)old, (long)new, 0); }
int chdir(const char *name) { return __call(c_chdir, (long)name, 0, 0); }
int remove(const char *name) { return unlink(name) == 0 || (errno == EISDIR || errno == EPERM) && rmdir(name) == 0 ? 0 : -1; }

int utimes(const char *name, const struct timeval *times)
{
  struct timespec both[2];
  int i;
  for (i = 0; times && i < 2; i++) {
    both[i].tv_sec = times[i].tv_sec;
    both[i].tv_nsec = times[i].tv_usec * 1000;
  }
  return __call6(c_utimensat, AT_FDCWD, (long)name, times ? (long)both : 0, 0, 0, 0);
}

int utime(const char *name, const struct utimbuf *times)
{
  struct timeval both[2];
  if (!times) return utimes(name, 0);
  both[0].tv_sec = times->actime;
  both[1].tv_sec = times->modtime;
  both[0].tv_usec = both[1].tv_usec = 0;
  return utimes(name, both);
}

char *getcwd(char *name, size_t room)
{
  char *place = name;
  if (!name) place = malloc(room = room ? room : FILENAME_MAX);
  if (__call(c_getcwd, (long)place, room, 0) >= 0) return place;
  if (!name) free(place);
  return 0;
}

char *realpath(const char *name, char *result)              /* links are followed one part after the other */
{
  char rest[FILENAME_MAX], target[FILENAME_MAX], *next, *end;
  long length, n;
  int links = 0;
  char *path = result ? result : malloc(FILENAME_MAX);
  if (strlen(name) >= FILENAME_MAX) {
    errno = ENAMETOOLONG;
    goto failed;
  }
  strcpy(rest, name);
  if (*name == '/') strcpy(path, "/"); else if (!getcwd(path, FILENAME_MAX)) goto failed;
  while (*rest) {
    for (next = rest; *next == '/'; next++) ;
    for (end = next; *end && *end != '/'; end++) ;
    n = end - next;
    length = strlen(path);
    if (n == 2 && next[0] == '.' && next[1] == '.') {
      while (length > 1 && path[length - 1] != '/') length--;
      path[length > 1 ? length - 1 : 1] = 0;
    } else if (n > 0 && !(n == 1 && *next == '.')) {
      if (length + n + 2 > FILENAME_MAX) {
        errno = ENAMETOOLONG;
        goto failed;
      }
      if (length > 1) path[length++] = '/';
      memcpy(path + length, next, n);
      path[length + n] = 0;
      n = readlink(path, target, FILENAME_MAX - 1);
      if (n < 0 && errno != EINVAL) goto failed;
      if (n >= 0) {
        if (++links > 40 || n + strlen(end) >= FILENAME_MAX) {
          errno = ELOOP;
          goto failed;
        }
        strcpy(target + n, end);
        strcpy(rest, target);
        path[*rest == '/' || length <= 1 ? 1 : length - 1] = 0;
        continue;
      }
    }
    memmove(rest, end, strlen(end) + 1);
  }
  return path;
failed:
  if (!result) free(path);
  return 0;
}

/* XXXXXX in a name becomes a text that no file has. behind: characters after it */
static int make_name(char *name, int behind, int kind)     /* kind 0: only the name, 1 a file, 2 a folder */
{
  static const char letters[] = "abcdefghijklmnopqrstuvwxyz0123456789";
  static unsigned long state;
  unsigned long number;
  char *place = name + strlen(name) - behind - 6;
  int i, try, result;
  if (!state && _ffc_linux(c_getrandom, (long)&state, 8, 0, 0, 0, 0) != 8) state = time(0) * 65536 + getpid();
  for (try = 0; try < 100; try++) {
    state = state * 6364136223846793005UL + 1442695040888963407UL;
    number = state >> 24;
    for (i = 0; i < 6; i++, number /= 36) place[i] = letters[number % 36];
    if (kind == 0) result = access(name, F_OK) ? 0 : -1;
    else result = kind == 1 ? open(name, O_RDWR | O_CREAT | O_EXCL, 0600) : mkdir(name, 0700);
    if (result >= 0 || kind && errno != EEXIST) return result;
  }
  return -1;
}

int mkstemps(char *name, int behind) { return make_name(name, behind, 1); }
int mkstemp(char *name) { return mkstemps(name, 0); }
char *mkdtemp(char *name) { return make_name(name, 0, 2) < 0 ? 0 : name; }

char *mktemp(char *name)
{
  make_name(name, 0, 0);
  return name;
}

char *tmpnam(char *name)
{
  static char own[L_tmpnam];
  if (!name) name = own;
  strcpy(name, "/tmp/fileXXXXXX");
  return mktemp(name);
}

/* ------ Folders */

struct __folder {
  int number;
  long place, have;
  struct dirent entry;
  char bytes[4096];
};

DIR *opendir(const char *name)
{
  DIR *folder;
  int number = open(name, O_RDONLY | O_DIRECTORY | O_CLOEXEC);
  if (number < 0) return 0;
  folder = malloc(sizeof *folder);
  folder->number = number;
  folder->place = folder->have = 0;
  return folder;
}

struct dirent *readdir(DIR *folder)
{
  char *record;
  if (folder->place >= folder->have) {
    folder->place = 0;
    folder->have = __call(c_getdents, folder->number, (long)folder->bytes, sizeof folder->bytes);
    if (folder->have <= 0) {
      folder->have = 0;
      return 0;
    }
  }
  record = folder->bytes + folder->place;                  /* number, place of the next, length, kind, name */
  folder->place += *(unsigned short *)(record + 16);
  folder->entry.d_ino = *(long *)record;
  folder->entry.d_type = record[18];
  strcpy(folder->entry.d_name, record + 19);
  return &folder->entry;
}

void rewinddir(DIR *folder)
{
  lseek(folder->number, 0, SEEK_SET);
  folder->place = folder->have = 0;
}

int dirfd(DIR *folder) { return folder->number; }

int closedir(DIR *folder)
{
  int number = folder->number;
  free(folder);
  return close(number);
}
