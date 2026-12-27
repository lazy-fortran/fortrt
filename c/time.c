/* Date and time as text, and the settings of a language. Local time is UTC */
#include <stdio.h>
#include <string.h>
#include <time.h>
#include <locale.h>

struct tm *gmtime_r(const time_t *time, struct tm *result)
{
  long days = *time / 86400, rest = *time % 86400, year = 1970, month = 0, length;
  static const int lengths[12] = { 31, 28, 31, 30, 31, 30, 31, 31, 30, 31, 30, 31 };
  if (rest < 0) rest += 86400, days--;
  result->tm_hour = rest / 3600;
  result->tm_min = rest / 60 % 60;
  result->tm_sec = rest % 60;
  result->tm_wday = ((days + 4) % 7 + 7) % 7;
#define LEAP(y) ((y) % 4 == 0 && ((y) % 100 != 0 || (y) % 400 == 0))
  while (days < 0) days += 365 + LEAP(--year);
  while (days >= 365 + LEAP(year)) days -= 365 + LEAP(year), year++;
  result->tm_year = year - 1900;
  result->tm_yday = days;
  for (; days >= (length = lengths[month] + (month == 1 && LEAP(year))); month++) days -= length;
  result->tm_mon = month;
  result->tm_mday = days + 1;
  result->tm_isdst = 0;
  return result;
}

struct tm *gmtime(const time_t *time)
{
  static struct tm result;
  return gmtime_r(time, &result);
}

struct tm *localtime_r(const time_t *time, struct tm *result) { return gmtime_r(time, result); }
struct tm *localtime(const time_t *time) { return gmtime(time); }

time_t mktime(struct tm *t)
{
  long year = t->tm_year + 1900L + t->tm_mon / 12, month = t->tm_mon % 12, days, result;
  static const int before[12] = { 0, 31, 59, 90, 120, 151, 181, 212, 243, 273, 304, 334 };
  if (month < 0) month += 12, year--;
  days = (year - 1970) * 365 + before[month] + (month > 1 && LEAP(year)) + t->tm_mday - 1;
  year--;
  days += year / 4 - year / 100 + year / 400 - 477;        /* leap days from 1970 on */
  result = 60 * (60 * (24 * days + t->tm_hour) + t->tm_min) + t->tm_sec;
  *t = *gmtime(&result);
  return result;
}

double difftime(time_t a, time_t b) { return a - b; }

static const char day_names[7][10] = { "Sunday", "Monday", "Tuesday", "Wednesday", "Thursday", "Friday", "Saturday" };
static const char month_names[12][10] = { "January", "February", "March", "April", "May", "June", "July", "August", "September",
                                          "October", "November", "December" };

size_t strftime(char *to, size_t room, const char *format, const struct tm *t)
{
  size_t count = 0, length;
  char part[60];
  for (; *format; format++) {
    if (*format != '%') sprintf(part, "%c", *format);
    else switch (*++format) {
    case 'a': sprintf(part, "%.3s", day_names[t->tm_wday]); break;
    case 'A': sprintf(part, "%s", day_names[t->tm_wday]); break;
    case 'b': case 'h': sprintf(part, "%.3s", month_names[t->tm_mon]); break;
    case 'B': sprintf(part, "%s", month_names[t->tm_mon]); break;
    case 'c': strftime(part, sizeof part, "%a %b %e %H:%M:%S %Y", t); break;
    case 'd': sprintf(part, "%02d", t->tm_mday); break;
    case 'D': case 'x': strftime(part, sizeof part, "%m/%d/%y", t); break;
    case 'e': sprintf(part, "%2d", t->tm_mday); break;
    case 'F': strftime(part, sizeof part, "%Y-%m-%d", t); break;
    case 'H': sprintf(part, "%02d", t->tm_hour); break;
    case 'I': sprintf(part, "%02d", (t->tm_hour + 11) % 12 + 1); break;
    case 'j': sprintf(part, "%03d", t->tm_yday + 1); break;
    case 'm': sprintf(part, "%02d", t->tm_mon + 1); break;
    case 'M': sprintf(part, "%02d", t->tm_min); break;
    case 'p': sprintf(part, "%s", t->tm_hour < 12 ? "AM" : "PM"); break;
    case 'S': sprintf(part, "%02d", t->tm_sec); break;
    case 'T': case 'X': strftime(part, sizeof part, "%H:%M:%S", t); break;
    case 'w': sprintf(part, "%d", t->tm_wday); break;
    case 'y': sprintf(part, "%02d", t->tm_year % 100); break;
    case 'Y': sprintf(part, "%d", t->tm_year + 1900); break;
    case 'Z': sprintf(part, "UTC"); break;
    case 'z': sprintf(part, "+0000"); break;
    default: sprintf(part, "%c", *format);
    }
    length = strlen(part);
    if (count + length >= room) return 0;
    strcpy(to + count, part);
    count += length;
  }
  return count;
}

char *ctime(const time_t *time)
{
  static char text[40];
  strftime(text, sizeof text, "%c\n", gmtime(time));
  return text;
}

char *setlocale(int category, const char *name) { return "C"; }

struct lconv *localeconv(void)
{
  static struct lconv result = { "." };
  return &result;
}
