/* Names of users and groups, from the lists in /etc */
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <pwd.h>
#include <grp.h>

static char *line;
static size_t room;

/* The first line whose name or number fits, cut at the colons. The texts stay until the next search */
static int find(const char *list, const char *name, long number, char *part[7])
{
  FILE *stream = fopen(list, "r");
  char *place;
  int count, i, found = 0;
  if (!stream) return 0;
  while (!found && getline(&line, &room, stream) >= 0) {
    line[strcspn(line, "\n")] = 0;
    for (i = 0; i < 7; i++) part[i] = "";
    for (count = 0, place = line; place && count < 7; count++) {
      part[count] = place;
      place = strchr(place, ':');
      if (place) *place++ = 0;
    }
    found = count > 2 && (name ? !strcmp(part[0], name) : atol(part[2]) == number);
  }
  fclose(stream);
  return found;
}

static struct passwd *user(const char *name, long number)
{
  static struct passwd result;
  char *part[7];
  if (!find("/etc/passwd", name, number, part)) return 0;
  result.pw_name = part[0];
  result.pw_passwd = part[1];
  result.pw_uid = atoi(part[2]);
  result.pw_gid = atoi(part[3]);
  result.pw_gecos = part[4];
  result.pw_dir = part[5];
  result.pw_shell = part[6];
  return &result;
}

static struct group *group(const char *name, long number)
{
  static struct group result;
  static char *members[1];
  char *part[7];
  if (!find("/etc/group", name, number, part)) return 0;
  result.gr_name = part[0];
  result.gr_passwd = part[1];
  result.gr_gid = atoi(part[2]);
  result.gr_mem = members;                                 /* empty: nobody asked for them yet */
  return &result;
}

struct passwd *getpwuid(uid_t number) { return user(0, number); }
struct passwd *getpwnam(const char *name) { return user(name, 0); }
struct group *getgrgid(gid_t number) { return group(0, number); }
struct group *getgrnam(const char *name) { return group(name, 0); }
