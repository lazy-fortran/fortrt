/* Streams (N1570, 7.21) on open files of Linux. A stream has one buffer, which holds either bytes that were read ahead or bytes that
   still have to be written. Standard output and error output exist as streams from the start */
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <errno.h>
#include <fcntl.h>
#include <unistd.h>
#include "system.h"

struct __stream {
  int number, mode, reads, writes, ended, failed, used;
  int pushed;                   /* by ungetc: character + 1 */
  long place, have;             /* read ahead: the next byte and the end */
  long waiting;                 /* bytes to be written */
  char *bytes;
  struct __stream *next;
};

static FILE input = { 0, _IOFBF, 1, 0, 0, 0, 1 }, output = { 1, -1, 0, 1, 0, 0, 1 }, errors = { 2, _IONBF, 0, 1, 0, 0, 1 };
FILE *stdin = &input, *stdout = &output, *stderr = &errors;
static FILE *streams = &errors;

static void link_streams(void)
{
  errors.next = &output;
  output.next = &input;
}

static void write_all(FILE *stream, const char *bytes, long count)
{
  long written;
  while (count > 0) {
    written = write(stream->number, bytes, count);
    if (written < 0 && errno == EINTR) continue;
    if (written < 0) {
      stream->failed = 1;
      return;
    }
    bytes += written;
    count -= written;
  }
}

static int settle(FILE *stream)                            /* the place in the file becomes that of the stream */
{
  long waiting = stream->waiting;
  int before = stream->failed, failed;
  if (waiting) {
    stream->waiting = 0;
    stream->failed = 0;
    write_all(stream, stream->bytes, waiting);
    failed = stream->failed;
    stream->failed |= before;
    return failed ? EOF : 0;
  }
  if (stream->place < stream->have) lseek(stream->number, stream->place - stream->have, SEEK_CUR);
  stream->place = stream->have = 0;
  return 0;
}

int fflush(FILE *stream)
{
  int result = 0;
  if (stream) return settle(stream);
  link_streams();
  for (stream = streams; stream; stream = stream->next)
    if (stream->waiting && settle(stream)) result = EOF;
  return result;
}

void __flush_all(void) { fflush(0); }

FILE *fdopen(int number, const char *mode)
{
  FILE *stream;
  int both = strchr(mode, '+') != 0;
  link_streams();
  for (stream = streams; stream && stream->used; stream = stream->next) ;
  if (!stream) {
    stream = calloc(1, sizeof *stream);
    stream->next = streams;
    streams = stream;
  }
  stream->number = number;
  stream->mode = _IOFBF;
  stream->reads = both || mode[0] == 'r';
  stream->writes = both || mode[0] != 'r';
  stream->ended = stream->failed = stream->pushed = 0;
  stream->place = stream->have = stream->waiting = 0;
  stream->used = 1;
  return stream;
}

FILE *fopen(const char *name, const char *mode)
{
  int way = strchr(mode, '+') ? O_RDWR : mode[0] == 'r' ? O_RDONLY : O_WRONLY, number;
  if (mode[0] == 'w') way |= O_CREAT | O_TRUNC;
  else if (mode[0] == 'a') way |= O_CREAT | O_APPEND;
  else if (mode[0] != 'r') {
    errno = EINVAL;
    return 0;
  }
  if (strchr(mode, 'x')) way |= O_EXCL;
  if (strchr(mode, 'e')) way |= O_CLOEXEC;
  number = open(name, way, 0666);
  return number < 0 ? 0 : fdopen(number, mode);
}

int fclose(FILE *stream)
{
  int result = settle(stream);
  stream->used = 0;
  if (stream != &input && stream != &output && stream != &errors) {
    free(stream->bytes);
    stream->bytes = 0;
  }
  return close(stream->number) ? EOF : result;
}

FILE *freopen(const char *name, const char *mode, FILE *stream)
{
  FILE *other;
  settle(stream);
  if (!name) return stream;
  other = fopen(name, mode);
  if (!other) return 0;
  if (other->number != stream->number) {
    dup2(other->number, stream->number);
    close(other->number);
  }
  stream->reads = other->reads;
  stream->writes = other->writes;
  stream->ended = stream->failed = stream->pushed = 0;
  stream->used = 1;
  if (other != stream) other->used = 0;
  return stream;
}

int fileno(FILE *stream) { return stream->number; }

static int fill(FILE *stream)                              /* 0 at the end */
{
  long count;
  if (!stream->reads) {
    stream->failed = 1;
    errno = EBADF;
    return 0;
  }
  if (stream->waiting) settle(stream);
  if (stream->number == 0) fflush(stdout);
  if (!stream->bytes) stream->bytes = malloc(BUFSIZ);
  do count = read(stream->number, stream->bytes, stream->mode == _IONBF ? 1 : BUFSIZ);
  while (count < 0 && errno == EINTR);
  stream->place = stream->have = 0;
  if (count < 0) stream->failed = 1;
  if (count == 0) stream->ended = 1;
  if (count > 0) stream->have = count;
  return count > 0;
}

int getc(FILE *stream)
{
  int c;
  if (stream->pushed) {
    c = stream->pushed - 1;
    stream->pushed = 0;
    return c;
  }
  if (stream->place >= stream->have && !fill(stream)) return EOF;
  return stream->bytes[stream->place++] & 255;
}

int fgetc(FILE *stream) { return getc(stream); }
int getchar(void) { return getc(stdin); }

int ungetc(int c, FILE *stream)
{
  if (c == EOF || stream->pushed) return EOF;
  stream->ended = 0;
  if (stream->place > 0 && (stream->bytes[stream->place - 1] & 255) == (c & 255)) stream->place--;
  else stream->pushed = (c & 255) + 1;
  return c & 255;
}

char *fgets(char *line, int room, FILE *stream)
{
  int c = 0, n = 0;
  while (n < room - 1 && c != '\n' && (c = getc(stream)) != EOF) line[n++] = c;
  if (n == 0) return 0;
  line[n] = 0;
  return line;
}

ssize_t getdelim(char **line, size_t *room, int end, FILE *stream)
{
  long n = 0;
  int c = end + 1;
  if (!*line) *room = 0;
  while (c != end && (c = getc(stream)) != EOF) {
    if (n + 2 > *room) *line = realloc(*line, *room = 2 * n + 120);
    (*line)[n++] = c;
  }
  if (n == 0) return -1;
  (*line)[n] = 0;
  return n;
}

ssize_t getline(char **line, size_t *room, FILE *stream) { return getdelim(line, room, '\n', stream); }

size_t fread(void *to, size_t bytes, size_t count, FILE *stream)
{
  long wanted = bytes * count, got = 0, part;
  char *place = to;
  if (wanted == 0) return 0;
  if (stream->pushed) place[got++] = getc(stream);
  while (got < wanted) {
    if (stream->place >= stream->have) {
      if (!stream->reads || wanted - got < BUFSIZ) {
        if (!fill(stream)) break;
      } else {                                             /* large parts go to their place at once */
        if (stream->waiting) settle(stream);
        part = read(stream->number, place + got, wanted - got);
        if (part < 0 && errno == EINTR) continue;
        if (part == 0) stream->ended = 1;
        if (part < 0) stream->failed = 1;
        if (part <= 0) break;
        got += part;
        continue;
      }
    }
    part = stream->have - stream->place;
    if (part > wanted - got) part = wanted - got;
    memcpy(place + got, stream->bytes + stream->place, part);
    stream->place += part;
    got += part;
  }
  return got / bytes;
}

void __put(FILE *stream, const char *bytes, long count)
{
  long i;
  if (count <= 0) return;
  if (!stream->writes) {
    stream->failed = 1;
    errno = EBADF;
    return;
  }
  if (stream->have) settle(stream);
  stream->pushed = 0;
  if (stream->mode < 0) stream->mode = isatty(stream->number) ? _IOLBF : _IOFBF;
  if (stream->mode == _IONBF || stream->waiting + count > BUFSIZ) {
    settle(stream);
    if (stream->mode == _IONBF || count > BUFSIZ) {
      write_all(stream, bytes, count);
      return;
    }
  }
  if (!stream->bytes) stream->bytes = malloc(BUFSIZ);
  memcpy(stream->bytes + stream->waiting, bytes, count);
  stream->waiting += count;
  if (stream->mode == _IOLBF)
    for (i = count; i > 0; i--)
      if (bytes[i - 1] == '\n') {
        settle(stream);
        return;
      }
}

int putc(int c, FILE *stream)
{
  char byte = c;
  __put(stream, &byte, 1);
  return stream->failed ? EOF : c & 255;
}

int fputc(int c, FILE *stream) { return putc(c, stream); }
int putchar(int c) { return putc(c, stdout); }

int fputs(const char *text, FILE *stream)
{
  __put(stream, text, strlen(text));
  return stream->failed ? EOF : 0;
}

int puts(const char *text)
{
  fputs(text, stdout);
  return putchar('\n') == EOF ? EOF : 0;
}

size_t fwrite(const void *from, size_t bytes, size_t count, FILE *stream)
{
  int before = stream->failed, failed;
  stream->failed = 0;
  __put(stream, from, bytes * count);
  failed = stream->failed;
  stream->failed |= before;
  return failed ? 0 : count;
}

int fseek(FILE *stream, long place, int origin)
{
  if (origin == SEEK_CUR && stream->pushed) place--;
  stream->pushed = 0;
  if (settle(stream) || lseek(stream->number, place, origin) < 0) return -1;
  stream->ended = 0;
  return 0;
}

long ftell(FILE *stream)
{
  long place = lseek(stream->number, 0, SEEK_CUR);
  if (place < 0) return -1;
  return place + stream->waiting - (stream->have - stream->place) - (stream->pushed != 0);
}

int fseeko(FILE *stream, off_t place, int origin) { return fseek(stream, place, origin); }
off_t ftello(FILE *stream) { return ftell(stream); }

void rewind(FILE *stream)
{
  fseek(stream, 0, SEEK_SET);
  stream->failed = 0;
}

int feof(FILE *stream) { return stream->ended; }
int ferror(FILE *stream) { return stream->failed; }
void clearerr(FILE *stream) { stream->ended = stream->failed = 0; }

int setvbuf(FILE *stream, char *buffer, int mode, size_t bytes)
{
  settle(stream);
  stream->mode = mode;
  return 0;
}

void setbuf(FILE *stream, char *buffer) { setvbuf(stream, 0, buffer ? _IOFBF : _IONBF, 0); }
void setlinebuf(FILE *stream) { setvbuf(stream, 0, _IOLBF, 0); }
void perror(const char *text) { fprintf(stderr, "%s%s%s\n", text ? text : "", text && *text ? ": " : "", strerror(errno)); }

FILE *tmpfile(void)
{
  char name[] = "/tmp/fileXXXXXX";
  int number = mkstemp(name);
  if (number < 0) return 0;
  unlink(name);
  return fdopen(number, "w+");
}
