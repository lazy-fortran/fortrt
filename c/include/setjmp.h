#ifndef SETJMP_H
#define SETJMP_H
typedef long jmp_buf[8];            /* ffc and cseed use 3, other compilers also keep registers */
int _ffc_save_place(long *place);
void _ffc_restore_place(long *place, long value);
#define setjmp(place) _ffc_save_place(place)
#define longjmp(place, value) _ffc_restore_place(place, (value) ? (value) : 1)
#define _setjmp setjmp
#define _longjmp longjmp
#define sigjmp_buf jmp_buf
#define sigsetjmp(place, with_signals) setjmp(place)
#define siglongjmp longjmp
#endif
