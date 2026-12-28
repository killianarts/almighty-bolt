/* What bolt_mobile.c and the compiled Lisp (src/mobile/native-c.lisp, which defines these) share:
 * the shell's callbacks and its userdata. */

#ifndef BOLT_INTERNAL_H
#define BOLT_INTERNAL_H

#include "../include/bolt_mobile.h"

extern bolt_callbacks bolt_shell;
extern void *bolt_userdata;

#endif
