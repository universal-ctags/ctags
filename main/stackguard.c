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

/*
*   INCLUDE FILES
*/
#include "general.h"  /* must always come first */

#include "debug.h"
#include "inline.h"
#include "ptrarray.h"
#include "read.h"
#include "routines.h"
#include "stackguard_p.h"
#include "trashbox.h"
#include "vstring.h"

#include <stdint.h>

#if HAVE_SYS_RESOURCE_H
#include <sys/resource.h>
#elif HAVE_GETCURRENTTHREADSTACKLIMITS && !NEED_PROTO_GETCURRENTTHREADSTACKLIMITS
#include <windows.h>
#endif

/*
*   TYPE DECLARATIONS
*/
/* https://github.com/universal+ctags/ctags/pull/4387#discussion_r2839408399
 * A function pointer cannot be stored to a void* variable.
 * You can store only a data object to void* variable.
 * struct discardInputAction is a data type for storing a function
 * point to ptrArray.
 */
struct discardInputAction {
	discardInputFn fn;
};

/*
*   DATA DECLARATIONS
*/
static size_t limit_;
static volatile size_t raw_limit_;		/* for debugging */

#define MARGIN (32 * 1024)
#define DEFAULT_LIMIT ((1024 * 1024) - MARGIN)
static size_t peakUsage;

static struct stackGuard {
	uintptr_t base;
	ptrArray *gotoEOFs;
} *stackGuard;

static vString *peakStackUsageInput;

/*
*   FUNCTION DEFINITIONS
*/
CTAGS_INLINE size_t getDefaultLimit (void)
{
	size_t cur_size = 0;
	bool haveStackSize = false;

#if HAVE_SYS_RESOURCE_H
	struct rlimit rlim;
	if (getrlimit (RLIMIT_STACK, &rlim) == 0 && rlim.rlim_cur != RLIM_INFINITY)
	{
		uintmax_t bytes = (uintmax_t) rlim.rlim_cur;
		cur_size = bytes > SIZE_MAX ? SIZE_MAX : (size_t) bytes;
		haveStackSize = true;
	}
#elif HAVE_GETCURRENTTHREADSTACKLIMITS && !NEED_PROTO_GETCURRENTTHREADSTACKLIMITS
	ULONG_PTR low, high;
	GetCurrentThreadStackLimits (&low, &high);
	if (high > low)
	{
		cur_size = (size_t) (high - low);
		haveStackSize = true;
	}
#endif

	raw_limit_ = cur_size;
	if (haveStackSize)
	{
		/* Reserve at most half the available stack on small stacks. */
		size_t margin = cur_size / 2;
		if (margin > MARGIN)
			margin = MARGIN;
		return cur_size - margin;
	}

	return DEFAULT_LIMIT;
}

extern size_t stackGuardGetLimit (void)
{
	if (limit_)
		return limit_;

	limit_ = getDefaultLimit ();
	return limit_;
}

extern void stackGuardSetLimit (const size_t limit)
{
	if (limit != 0)
	{
		size_t defaultLimit = getDefaultLimit ();
		if (limit > defaultLimit)
		{
			error (WARNING, "don't specify stack limit larger than default: "
				   STACK_GUARD_SIZE_FORMAT " > " STACK_GUARD_SIZE_FORMAT,
				   limit, defaultLimit);
			limit_ = defaultLimit;
			return;
		}
	}

	limit_ = limit;
}

extern void stackGuardPrepare (discardInputFn gotoEOF, const volatile void *base)
{
	if (stackGuard == NULL)
	{
		stackGuard = xMalloc (1, struct stackGuard);
		stackGuard->gotoEOFs = ptrArrayNew (eFree);
		stackGuard->base = (uintptr_t)base;
	}

	struct discardInputAction *a = xMalloc (1, struct discardInputAction);
	a->fn = gotoEOF;
	ptrArrayAdd (stackGuard->gotoEOFs, a);
}

extern void stackGuardRelease (void)
{
	Assert (stackGuard);
	Assert (stackGuard->gotoEOFs);
	Assert (ptrArrayCount(stackGuard->gotoEOFs) > 0);

	ptrArrayDeleteLast (stackGuard->gotoEOFs);
	if (ptrArrayCount (stackGuard->gotoEOFs) == 0)
	{
		ptrArrayDelete (stackGuard->gotoEOFs);
		stackGuard->gotoEOFs = NULL;
		eFree (stackGuard);
		stackGuard = NULL;
	}
}

extern bool stackGuardCheck (void *dataForDiscardFunc)
{
	volatile int inner;
	bool safe = true;

	Assert (stackGuard);
	Assert (stackGuard->gotoEOFs);
	Assert (ptrArrayCount(stackGuard->gotoEOFs) > 0);

	uintptr_t inner_pos = (uintptr_t)&inner;
	size_t used = (inner_pos > stackGuard->base)
		? (inner_pos - stackGuard->base)
		: (stackGuard->base - inner_pos);

	size_t limit = stackGuardGetLimit ();
	if (used > limit)
	{
		safe = false;

		notice ("call stack exceeds the limit (" STACK_GUARD_SIZE_FORMAT
				") during processing input: %s",
				limit,
				getInputFileName ());

		struct discardInputAction *a = ptrArrayLast (stackGuard->gotoEOFs);
		a->fn (dataForDiscardFunc);
	}

	if (used > peakUsage)
	{
		peakUsage = used;

		if (!peakStackUsageInput)
		{
			peakStackUsageInput = vStringNew();
			DEFAULT_TRASH_BOX (peakStackUsageInput, vStringDelete);
		}
		vStringCopyS (peakStackUsageInput, getInputFileName ());
	}

	return safe;
}

extern size_t stackGuardObservedPeak (const char **input)
{
	if (input)
		*input = peakStackUsageInput ? vStringValue (peakStackUsageInput) : NULL;

	return peakUsage;
}

extern char *makeStackGuardHelpDescription (const char *template)
{
	vString *vstr = vStringNewInit (template);
	char buf[64] = {'\0'};

	snprintf (buf, sizeof (buf), "[" STACK_GUARD_SIZE_FORMAT "].", stackGuardGetLimit ());
	vStringCatS (vstr, buf);
	return vStringDeleteUnwrap (vstr);
}
