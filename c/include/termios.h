#ifndef TERMIOS_H
#define TERMIOS_H
#include <sys/types.h>
typedef unsigned int tcflag_t;
typedef unsigned int speed_t;
typedef unsigned char cc_t;
#define NCCS 19
struct termios { tcflag_t c_iflag, c_oflag, c_cflag, c_lflag; cc_t c_line, c_cc[NCCS]; };       /* as the system has it */
#define VINTR 0
#define VQUIT 1
#define VERASE 2
#define VKILL 3
#define VEOF 4
#define VTIME 5
#define VMIN 6
#define VSTART 8
#define VSTOP 9
#define VSUSP 10
#define VEOL 11
#define VWERASE 14
#define VLNEXT 15
#define VEOL2 16
#define IGNBRK 0001
#define BRKINT 0002
#define IGNPAR 0004
#define PARMRK 0010
#define INPCK 0020
#define ISTRIP 0040
#define INLCR 0100
#define IGNCR 0200
#define ICRNL 0400
#define IXON 02000
#define IXANY 04000
#define IXOFF 010000
#define OPOST 0001
#define ONLCR 0004
#define CSIZE 0060
#define CS5 0000
#define CS6 0020
#define CS7 0040
#define CS8 0060
#define CSTOPB 0100
#define CREAD 0200
#define PARENB 0400
#define PARODD 01000
#define HUPCL 02000
#define CLOCAL 04000
#define ISIG 0001
#define ICANON 0002
#define ECHO 0010
#define ECHOE 0020
#define ECHOK 0040
#define ECHONL 0100
#define NOFLSH 0200
#define TOSTOP 0400
#define IEXTEN 0100000
#define TCSANOW 0
#define TCSADRAIN 1
#define TCSAFLUSH 2
#define TCIFLUSH 0
#define TCOFLUSH 1
#define TCIOFLUSH 2
#define B0 0
#define B9600 13
#define B38400 15
#define B115200 0x1002
int tcgetattr(int number, struct termios *result);
int tcsetattr(int number, int when, const struct termios *settings);
int tcflush(int number, int queue);
int tcdrain(int number);
speed_t cfgetospeed(const struct termios *settings);
speed_t cfgetispeed(const struct termios *settings);
int cfsetospeed(struct termios *settings, speed_t speed);
int cfsetispeed(struct termios *settings, speed_t speed);
void cfmakeraw(struct termios *settings);
#endif
