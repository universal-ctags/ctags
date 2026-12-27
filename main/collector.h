/*
*   Copyright (c) 2025, Red Hat, Inc.
*   Copyright (c) 2025, Masatake YAMATO
*
*   This source code is released for free distribution under the terms of the
*   GNU General Public License version 2 or (at your option) any later version.
*/
#ifndef CTAGS_MAIN_COLLECTOR_H
#define CTAGS_MAIN_COLLECTOR_H

/*
*   INCLUDE FILES
*/
#include "general.h"
#include "vstring.h"

/*
*   DATA DECLARATIONS
*/

/* vString-based string collector.
 *
 * This data type is for building values for typeref and signature fields
 * from tokens, tailored for token-based parsers.  Basically, it wraps a
 * vString buffer that dynamically appends characters and strings.  Its main
 * feature is the ability to drop the last appended character or string after
 * appending it (using lastLen and collectorCompact()).
 */
struct sCollector {
	vString *repr;
	size_t lastLen;
	size_t lenLimit;			/* Only used in collectorCanAppend. 0 means no limit. */
	int xdata;
	int initial_xdata;
};
typedef struct sCollector collector;

#define COLLECTOR(REPR, LEN_LIMIT, XDATA) \
	{ .repr = (REPR), .lastLen = 0, .lenLimit = (LEN_LIMIT), \
	  .xdata = (XDATA), .initial_xdata = (XDATA) }

/*
*   FUNCTION PROTOTYPES
*/
/* Initialize collector with a new vString buffer.
 * lenLimit == 0 means no limit. */
void collectorInit (collector *collector, size_t lenLimit, int xdata);
void collectorFini (collector *collector);
/* Finish collector and return ownership of its internal vString. */
vString *collectorFiniSteal (collector *collector);
int collectorStamp (collector *collector, int xdata);
char *collectorStrdup (collector *collector);
void collectorPut (collector *collector, char c);
/* Append c as a separator when collector is non-empty and does not
 * already end with c. */
void collectorPutSeparator (collector *collector, char c);
void collectorCat (collector *collector, vString *vstr);
void collectorCatCol (collector *dst, const collector *src);
/* Append open + vstr + close as one unit (single lastLen and lenLimit check). */
void collectorCatWrapped (collector *collector, char open, vString *vstr, char close);
void collectorCatS (collector *collector, const char *cstr);
void collectorJoin (collector *collector, char c, vString *vstr);

/* Return the collected C string, or "" when collector is NULL or uninitialized. */
const char *collectorValue (const collector *collector);
/* Return the length of the collected string, or 0 when NULL or uninitialized. */
size_t collectorLength (const collector *collector);
/* Return true when collector is NULL, uninitialized (repr == NULL), or empty. */
bool collectorIsEmpty(const collector *collector);
char collectorLastSafe (const collector *collector);
bool collectorDoesEndWith (const collector *collector, const char *suffix);
bool collectorCanAppend (const collector *collector, size_t n_to_append);
/* Truncate collected string to len bytes (no-op if len >= current length)
 * and keep lastLen consistent. */
void collectorTruncate (collector *collector, size_t len);
/* Remove the last character if non-empty and keep lastLen consistent. */
void collectorChop (collector *collector);
/* Drop the last appended character or string (when dropLast is true) and
 * strip leading and trailing whitespace. */
void collectorCompact (collector *collector, bool dropLast);
void collectorReset (collector *collector);

#endif	/* CTAGS_MAIN_COLLECTOR_H */
