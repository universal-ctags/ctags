/*
 *
 *  Copyright (c) 2026, Red Hat, Inc.
 *  Copyright (c) 2026, Masatake YAMATO
 *
 *  Author: Masatake YAMATO <yamato@redhat.com>
 *
 *   This source code is released for free distribution under the terms of the
 *   GNU General Public License version 2 or (at your option) any later version.
 *
 */
#ifndef CTAGS_MAIN_STACK_GUARD_H
#define CTAGS_MAIN_STACK_GUARD_H

/*
*   INCLUDE FILES
*/
#include "general.h"
#include "parse.h"

/* Visual Studio 2013 uses the I modifier for size_t. */
#if defined (_MSC_VER) && _MSC_VER < 1900
# define STACK_GUARD_SIZE_FORMAT "%Iu"
#else
# define STACK_GUARD_SIZE_FORMAT "%zu"
#endif

/*
*   FUNCTION PROTOTYPES
*/
extern size_t stackGuardGetLimit (void);
extern void stackGuardSetLimit (const size_t limit);
/* The outermost caller keeps base alive until its matching release. */
extern void stackGuardPrepare (discardInputFn gotoEOF, const volatile void *base);
extern void stackGuardRelease (void);
extern size_t stackGuardObservedPeak (const char **input);

extern char *makeStackGuardHelpDescription(const char *template);
#endif	/* CTAGS_MAIN_STACK_GUARD_H */
