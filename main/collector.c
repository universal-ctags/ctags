/*
*   Copyright (c) 2025, Red Hat, Inc.
*   Copyright (c) 2025, Masatake YAMATO
*
*   This source code is released for free distribution under the terms of the
*   GNU General Public License version 2 or (at your option) any later version.
*/

/*
*   INCLUDE FILES
*/
#include "general.h"

#include "collector.h"
#include "routines.h"

#include <string.h>

/*
*   FUNCTION DEFINITIONS
*/

void collectorInit (collector *collector, size_t lenLimit, int xdata)
{
	collector->repr = vStringNew ();
	collector->lastLen = 0;
	collector->lenLimit = lenLimit;
	collector->xdata = xdata;
	collector->initial_xdata = xdata;
}

void collectorFini (collector *collector)
{
	vStringDelete (collector->repr);
}

vString *collectorFiniSteal (collector *collector)
{
	vString *r = collector->repr;
	collector->repr = NULL;
	collector->lastLen = 0;
	collector->xdata = collector->initial_xdata;
	return r;
}

int collectorStamp (collector *collector, int xdata)
{
	int last_xdata = collector->xdata;

	collector->lastLen = vStringLength (collector->repr);
	collector->xdata = xdata;

	return last_xdata;
}

char *collectorStrdup (collector *collector)
{
	return eStrdup (vStringValue (collector->repr));
}

void collectorPut (collector *collector, char c)
{
	if (!collectorCanAppend (collector, 1))
		return;

	collector->lastLen = vStringLength (collector->repr);
	vStringPut (collector->repr, c);
}

void collectorPutSeparator (collector *collector, char c)
{
	char last = collectorLastSafe (collector);
	if (last != 0 && last != c)
		collectorPut (collector, c);
}

void collectorCat (collector *collector, vString *vstr)
{
	if (!collectorCanAppend (collector, vStringLength (vstr)))
		return;

	collector->lastLen = vStringLength (collector->repr);
	vStringCat (collector->repr, vstr);
}

void collectorCatCol (collector *dst, const collector *src)
{
	if (collectorIsEmpty (src))
	{
		dst->lastLen = vStringLength (dst->repr);
		return;
	}

	collectorCat (dst, src->repr);
}

void collectorCatWrapped (collector *collector, char open, vString *vstr, char close)
{
	if (!collectorCanAppend (collector, vStringLength (vstr) + 2))
		return;

	collector->lastLen = vStringLength (collector->repr);
	vStringPut (collector->repr, open);
	vStringCat (collector->repr, vstr);
	vStringPut (collector->repr, close);
}

void collectorCatS (collector *collector, const char *cstr)
{
	size_t cstr_len = strlen (cstr);
	if (cstr_len == 0)
	{
		collector->lastLen = vStringLength (collector->repr);
		return;
	}

	if (!collectorCanAppend (collector, cstr_len))
		return;

	collector->lastLen = vStringLength (collector->repr);
	vStringNCatSUnsafe (collector->repr, cstr, cstr_len);
}

void collectorJoin (collector *collector, char c, vString *vstr)
{
	if (!collectorCanAppend (collector, 1 + vStringLength (vstr)))
		return;

	collector->lastLen = vStringLength (collector->repr);
	vStringJoin (collector->repr, c, vstr);
}

const char *collectorValue (const collector *collector)
{
	return (collector && collector->repr) ? vStringValue (collector->repr) : "";
}

size_t collectorLength (const collector *collector)
{
	return (collector && collector->repr) ? vStringLength (collector->repr) : 0;
}

bool collectorIsEmpty(const collector *collector)
{
	return !(collector && collector->repr && vStringLength(collector->repr));
}

char collectorLastSafe (const collector *collector)
{
	return vStringLastSafe (collector->repr);
}

bool collectorDoesEndWith (const collector *collector, const char *suffix)
{
	size_t suffix_len = strlen (suffix);
	size_t len = vStringLength (collector->repr);

	if (len < suffix_len)
		return false;

	return strcmp (vStringValue (collector->repr) + (len - suffix_len), suffix) == 0;
}

bool collectorCanAppend (const collector *collector, size_t n_to_append)
{
	if (collector->lenLimit == 0)
		return true;

	size_t current_len = vStringLength (collector->repr);
	if (current_len >= collector->lenLimit)
		return false;
	if (n_to_append == 0)
		return true;
	if (n_to_append > collector->lenLimit)
		return false;
	return n_to_append <= collector->lenLimit - current_len;
}

void collectorTruncate (collector *collector, size_t len)
{
	if (len < vStringLength (collector->repr))
		vStringTruncate (collector->repr, len);
	collector->lastLen = vStringLength (collector->repr);
}

void collectorChop (collector *collector)
{
	vStringChop (collector->repr);
	collector->lastLen = vStringLength (collector->repr);
}

void collectorCompact (collector *collector, bool dropLast)
{
	if (dropLast)
		vStringTruncate (collector->repr, collector->lastLen);

	vStringStripLeading (collector->repr);
	vStringStripTrailing (collector->repr);
	collector->lastLen = vStringLength (collector->repr);
}

void collectorReset (collector *collector)
{
	if (collector->repr)
		vStringClear (collector->repr);

	collector->lastLen = 0;
	collector->xdata = collector->initial_xdata;
}
