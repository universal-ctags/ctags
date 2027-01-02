/*
*   Copyright (c) 2000-2003, Darren Hiebert
*   Copyright (c) 2014-2016, Colomban Wendling <ban@herbesfolles.org>
*
*   This source code is released for free distribution under the terms of the
*   GNU General Public License version 2 or (at your option) any later version.
*
*   This module contains functions for generating tags for Python language
*   files.
*
*   References:
*
*   - [Python] https://docs.python.org/3/reference/index.html
*   - [Cython] https://cython.readthedocs.io/en/latest/src/userguide/language_basics.html
*/

#include "general.h"  /* must always come first */

#include <ctype.h>
#include <string.h>

#include "collector.h"
#include "entry.h"
#include "nestlevel.h"
#include "read.h"
#include "parse.h"
#include "vstring.h"
#include "keyword.h"
#include "routines.h"
#include "debug.h"
#include "xtag.h"
#include "objpool.h"
#include "ptrarray.h"
#include "trace.h"

#include "x-python.h"

#define isIdentifierChar(c) \
	(isalnum (c) || (c) == '_' || (c) >= 0x80)
#define newToken() (objPoolGet (TokenPool))
#define deleteToken(t) (objPoolPut (TokenPool, (t)))
/* bounds the recursion on nested f-strings and format specs */
#define MAX_FSTRING_NESTING 32

/* A token holding a soft keyword
 * has TOKEN_IDENTIFIER as its type member and
 * SOFT_KEYWORD_* as its keyword member.
 */
#define isSoftKeyword(K) (K < 0 && K != KEYWORD_NONE)
enum {
	SOFT_KEYWORD_cdef = -7,
	SOFT_KEYWORD_cimport,
	SOFT_KEYWORD_cpdef,
	SOFT_KEYWORD_extern,
	SOFT_KEYWORD_inline,
	SOFT_KEYWORD_type, /* -2 */
	/* KEYWORD_NONE occupies -1. */
	KEYWORD_as = 0,
	KEYWORD_async,
	KEYWORD_class,
	KEYWORD_def,
	KEYWORD_from,
	KEYWORD_import,
	KEYWORD_lambda,
	KEYWORD_pass,
	KEYWORD_return,
	KEYWORD_REST
};
typedef int keywordId; /* to allow KEYWORD_NONE */

typedef enum {
	ACCESS_PRIVATE,
	ACCESS_PROTECTED,
	ACCESS_PUBLIC,
	COUNT_ACCESS
} accessType;

static const char *const PythonAccesses[COUNT_ACCESS] = {
	"private",
	"protected",
	"public"
};

typedef enum {
	F_DECORATORS,
	F_NAMEREF,
	COUNT_FIELD
} pythonField;

static fieldDefinition PythonFields[COUNT_FIELD] = {
	{ .name = "decorators",
	  .description = "decorators on functions and classes",
	  .enabled = false },
	{ .name = "nameref",
	  .description = "the original name for the tag",
	  .enabled = true },
};

typedef enum {
	PYTHON_UNKNOWN_IMPORTED,
	PYTHON_UNKNOWN_INDIRECTLY_IMPORTED,
} pythonUnknownRole;

/* Roles related to `import'
 * ==========================
 * import X              X = (kind:module, role:imported)
 *
 * import X as Y         X = (kind:module, role:indirectlyImported),
 *                       Y = (kind:namespace, nameref:module:X)
 *                       ------------------------------------------------
 *                       Don't confuse the kind of Y with namespace role of module kind.
 *
 * from X import *       X = (kind:module,  role:namespace)
 *
 * from X import Y       X = (kind:module,  role:namespace),
 *                       Y = (kind:unknown, role:imported, scope:module:X)
 *
 * from X import Y as Z  X = (kind:module,  role:namespace),
 *                       Y = (kind:unknown, role:indirectlyImported, scope:module:X)
 *                       Z = (kind:unknown, nameref:unknown:Y) */

static roleDefinition PythonModuleRoles [] = {
	{ true, "imported",
	  "imported modules" },
	{ true, "namespace",
	  "namespace from where classes/variables/functions are imported" },
	{ true, "indirectlyImported",
	  "module imported in alternative name" },
	{ true, "entryPoint",
	  "specified as a module of an entry point",
	  .version = 1 },
};

static roleDefinition PythonUnknownRoles [] = {
	{ true, "imported",   "imported from the other module" },
	{ true, "indirectlyImported",
	  "classes/variables/functions/modules imported in alternative name" },
};

static roleDefinition PythonFunctionRoles [] = {
	{ true, "entryPoint",
	  "specified as an entry point",
	  .version = 1 },
};

static kindDefinition PythonKinds[PYTHON_COUNT_KIND] = {
	{true, 'c', "class",    "classes"},
	{true, 'f', "function", "functions",
	 .referenceOnly = false, ATTACH_ROLES(PythonFunctionRoles) },
	{true, 'm', "member",   "class members"},
	{true, 'v', "variable", "variables"},
	{true, 'I', "namespace", "name referring a module defined in other file"},
	{true, 'i', "module",    "modules",
	 .referenceOnly = true,  ATTACH_ROLES(PythonModuleRoles)},
	{true, 'Y', "unknown",   "name referring a class/variable/function/module defined in other module",
	 .referenceOnly = false, ATTACH_ROLES(PythonUnknownRoles)},
	{false, 'z', "parameter", "function parameters" },
	{false, 'l', "local",    "local variables" },
};

static const keywordTable PythonKeywordTable[] = {
	/* keyword			keyword ID */
	{ "as",				KEYWORD_as				},
	{ "async",			KEYWORD_async			},
	{ "cdef",			SOFT_KEYWORD_cdef		},
	{ "cimport",		SOFT_KEYWORD_cimport	},
	{ "class",			KEYWORD_class			},
	{ "cpdef",			SOFT_KEYWORD_cpdef		},
	{ "def",			KEYWORD_def				},
	{ "extern",			SOFT_KEYWORD_extern		},
	{ "from",			KEYWORD_from			},
	{ "import",			KEYWORD_import			},
	{ "inline",			SOFT_KEYWORD_inline		},
	{ "lambda",			KEYWORD_lambda			},
	{ "pass",			KEYWORD_pass			},
	{ "return",			KEYWORD_return			},
	{ "type",			SOFT_KEYWORD_type		},
};

/* Taken from https://docs.python.org/3/reference/lexical_analysis.html#keywords */
static const struct keywordGroup PythonRestKeywords = {
	.value = KEYWORD_REST,
	.addingUnlessExisting = true,
	.keywords = {
		"False",      "await",      "else",       "import",     "pass",
		"None",       "break",      "except",     "in",         "raise",
		"True",       "class",      "finally",    "is",         "return",
		"and",        "continue",   "for",        "lambda",     "try",
		"as",         "def",        "from",       "nonlocal",   "while",
		"assert",     "del",        "global",     "not",        "with",
		"async",      "elif",       "if",         "or",         "yield",
		NULL
	},
};

typedef enum eTokenType {
	/* 0..255 are the byte's value */
	TOKEN_EOF = 256,
	TOKEN_UNDEFINED,
	TOKEN_INDENT,
	TOKEN_KEYWORD,
	TOKEN_OPERATOR,
	TOKEN_IDENTIFIER,
	TOKEN_STRING,
	TOKEN_ARROW,				/* -> */
	TOKEN_WHITESPACE,
} tokenType;

typedef struct {
	int				type;
	keywordId		keyword;
	vString *		string;
	int				indent;
	unsigned long 	lineNumber;
	MIOPos			filePosition;
} tokenInfo;

struct pythonNestingLevelUserData {
	int indentation;
};
#define PY_NL(nl) ((struct pythonNestingLevelUserData *) nestingLevelGetUserData (nl))

static langType Lang_python;
static unsigned int TokenContinuationDepth = 0;
static tokenInfo *NextToken = NULL;
/* set when the prefix just read makes the following string an f-string */
static bool FStringFollows = false;
static NestingLevels *PythonNestingLevels = NULL;
static objPool *TokenPool = NULL;


/* follows PEP-8, and always reports single-underscores as protected
 * See:
 * - http://www.python.org/dev/peps/pep-0008/#method-names-and-instance-variables
 * - http://www.python.org/dev/peps/pep-0008/#designing-for-inheritance
 */
static accessType accessFromIdentifier (const vString *const ident,
                                        pythonKind kind, int parentKind)
{
	const char *const p = vStringValue (ident);
	const size_t len = vStringLength (ident);

	/* inside a function/method, private */
	if (parentKind != -1 && parentKind != PYTHON_CLASS_KIND)
		return ACCESS_PRIVATE;
	/* not starting with "_", public */
	else if (len < 1 || p[0] != '_')
		return ACCESS_PUBLIC;
	/* "__...__": magic methods */
	else if (kind == PYTHON_FUNCTION_KIND && parentKind == PYTHON_CLASS_KIND &&
	         len > 3 && p[1] == '_' && p[len - 2] == '_' && p[len - 1] == '_')
		return ACCESS_PUBLIC;
	/* "__...": name mangling */
	else if (parentKind == PYTHON_CLASS_KIND && len > 1 && p[1] == '_')
		return ACCESS_PRIVATE;
	/* "_...": suggested as non-public, but easily accessible */
	else
		return ACCESS_PROTECTED;
}

static void initPythonEntry (tagEntryInfo *const e, const tokenInfo *const token,
                             const pythonKind kind)
{
	accessType access;
	int parentKind = -1;
	NestingLevel *nl;

	initTagEntry (e, vStringValue (token->string), kind);

	updateTagLine (e, token->lineNumber, token->filePosition);

	nl = nestingLevelsGetCurrent (PythonNestingLevels);
	if (nl)
	{
		tagEntryInfo *nlEntry = getEntryOfNestingLevel (nl);

		e->extensionFields.scopeIndex = nl->corkIndex;

		/* nlEntry can be NULL if a kind was disabled.  But what can we do
		 * here?  Even disabled kinds should count for the hierarchy I
		 * guess -- as it'd otherwise be wrong -- but with cork we're
		 * fucked up as there's nothing to look up.  Damn. */
		if (nlEntry)
		{
			parentKind = nlEntry->kindIndex;

			/* functions directly inside classes are methods, fix it up */
			if (kind == PYTHON_FUNCTION_KIND && parentKind == PYTHON_CLASS_KIND)
				e->kindIndex = PYTHON_METHOD_KIND;
		}
	}

	access = accessFromIdentifier (token->string, kind, parentKind);
	e->extensionFields.access = PythonAccesses[access];
	/* FIXME: should we really set isFileScope in addition to access? */
	if (access == ACCESS_PRIVATE)
		e->isFileScope = true;
}

static int makeClassTag (const tokenInfo *const token,
                         const collector *const inheritance,
                         const collector *const decorators)
{
	if (PythonKinds[PYTHON_CLASS_KIND].enabled)
	{
		tagEntryInfo e;

		initPythonEntry (&e, token, PYTHON_CLASS_KIND);

		e.extensionFields.inheritance = collectorValue (inheritance);
		if (!collectorIsEmpty (decorators))
		{
			attachParserField (&e, PythonFields[F_DECORATORS].ftype,
			                   collectorValue (decorators));
		}

		return makeTagEntry (&e);
	}

	return CORK_NIL;
}

static int makeFunctionTag (const tokenInfo *const token,
                            const collector *const arglist,
                            const collector *const decorators)
{
	if (PythonKinds[PYTHON_FUNCTION_KIND].enabled)
	{
		tagEntryInfo e;

		initPythonEntry (&e, token, PYTHON_FUNCTION_KIND);

		if (!collectorIsEmpty (arglist))
			e.extensionFields.signature = collectorValue (arglist);
		if (!collectorIsEmpty (decorators))
		{
			attachParserField (&e, PythonFields[F_DECORATORS].ftype,
			                   collectorValue (decorators));
		}

		return makeTagEntry (&e);
	}

	return CORK_NIL;
}

static int makeSimplePythonTag (const tokenInfo *const token, pythonKind const kind)
{
	if (PythonKinds[kind].enabled)
	{
		tagEntryInfo e;

		initPythonEntry (&e, token, kind);
		return makeTagEntry (&e);
	}

	return CORK_NIL;
}

static int makeSimplePythonRefTag (const tokenInfo *const token,
                                   const vString *const altName,
                                   pythonKind const kind,
                                   int roleIndex, xtagType xtag)
{
	if (isXtagEnabled (XTAG_REFERENCE_TAGS) &&
	    PythonKinds[kind].roles[roleIndex].enabled)
	{
		tagEntryInfo e;

		initRefTagEntry (&e, vStringValue (altName ? altName : token->string),
		                 kind, roleIndex);

		updateTagLine (&e, token->lineNumber, token->filePosition);

		if (xtag != XTAG_UNKNOWN)
			markTagExtraBit (&e, xtag);

		return makeTagEntry (&e);
	}

	return CORK_NIL;
}

static void *newPoolToken (void *createArg CTAGS_ATTR_UNUSED)
{
	tokenInfo *token = xMalloc (1, tokenInfo);
	token->string = vStringNew ();
	return token;
}

static void deletePoolToken (void *data)
{
	tokenInfo *token = data;
	vStringDelete (token->string);
	eFree (token);
}

static void clearPoolToken (void *data)
{
	tokenInfo *token = data;

	token->type			= TOKEN_UNDEFINED;
	token->keyword		= KEYWORD_NONE;
	token->indent		= 0;
	token->lineNumber   = getInputLineNumber ();
	token->filePosition = getInputFilePosition ();
	vStringClear (token->string);
}

static void copyToken (tokenInfo *const dest, const tokenInfo *const src)
{
	dest->lineNumber = src->lineNumber;
	dest->filePosition = src->filePosition;
	dest->type = src->type;
	dest->keyword = src->keyword;
	dest->indent = src->indent;
	vStringCopy(dest->string, src->string);
}

/* Skip a single or double quoted string.  Returns false if the line or the
 * file ends before the string does. */
static bool readString (vString *const string, const int delimiter)
{
	int escaped = 0;
	int c;

	while ((c = getcFromInputFile ()) != EOF)
	{
		if (escaped)
		{
			vStringPut (string, c);
			escaped--;
		}
		else if (c == '\\')
			escaped++;
		else if (c == delimiter || c == '\n' || c == '\r')
		{
			if (c != delimiter)
				ungetcToInputFile (c);
			return c == delimiter;
		}
		else
			vStringPut (string, c);
	}
	return false;
}

/* Skip a single or double triple quoted string. */
static bool readTripleString (vString *const string, const int delimiter)
{
	int c;
	int escaped = 0;
	int n = 0;
	while ((c = getcFromInputFile ()) != EOF)
	{
		if (c == delimiter && ! escaped)
		{
			if (++n >= 3)
				return true;
		}
		else
		{
			for (; n > 0; n--)
				vStringPut (string, delimiter);
			if (c != '\\' || escaped)
				vStringPut (string, c);
			n = 0;
		}

		if (escaped)
			escaped--;
		else if (c == '\\')
			escaped++;
	}
	return false;
}

/* f"..." and t"...", optionally raw */
static bool isFStringPrefix (const char *const s)
{
	const size_t len = strlen (s);

	if (len == 1)
		return strchr ("fFtT", s[0]) != NULL;
	if (len == 2)
	{
		const int a = tolower ((unsigned char) s[0]);
		const int b = tolower ((unsigned char) s[1]);

		return ((a == 'r' && (b == 'f' || b == 't')) ||
		        (b == 'r' && (a == 'f' || a == 't')));
	}
	return false;
}

static bool readQuoted (vString *const string, const int quote,
                        const bool isFString, const int nesting);

/* Looks for "def ", "class " or "async def " next in the input without
 * consuming it. */
static bool isDefinitionNext (void)
{
	/* sizeof (w) counts the NUL, which leaves one slot of the unget buffer
	 * for the newline that readReplacementField() puts back after this */
#define CHECK_DEF_WORD(w) \
	((w) + CTAGS_STATIC_ASSERT_EXPR (sizeof (w) <= INPUT_UNGETC_BUF_SIZE))
	static const char *const words[] = {
		CHECK_DEF_WORD ("def "),
		CHECK_DEF_WORD ("class "),
		CHECK_DEF_WORD ("async def "),
	};
#undef CHECK_DEF_WORD
	bool found = false;

	for (unsigned int i = 0; i < ARRAY_SIZE (words) && ! found; i++)
	{
		int seen[INPUT_UNGETC_BUF_SIZE];
		unsigned int n = 0;
		bool matched = true;

		while (matched && words[i][n] != '\0')
		{
			seen[n] = getcFromInputFile ();
			matched = (seen[n] == words[i][n]);
			n++;
		}
		while (n > 0)
			ungetcToInputFile (seen[--n]);
		found = matched;
	}
	return found;
}

/* Reads from just after the '{' of a replacement field to its '}'.  Since
 * Python 3.12 the expression may span lines, hold comments, and use the same
 * quotes as the f-string around it.  Returns false if the code looks broken,
 * so the caller gives up on the string instead of reading on. */
static bool readReplacementField (vString *const string, const int delimiter,
                                  const bool isTriple, const int nesting)
{
	vString *word = vStringNew (); /* may be the prefix of a nested string */
	bool inFormatSpec = false;
	bool ok = true;
	int depth = 0;
	int c;

	while ((c = getcFromInputFile ()) != EOF)
	{
		if (inFormatSpec)
		{
			/* '#' and quotes are plain characters here */
			if (c == delimiter || (! isTriple && (c == '\n' || c == '\r')))
			{
				ungetcToInputFile (c);
				break;
			}
			vStringPut (string, c);
			if (c == '}')
				break;
			if (c == '{' && nesting < MAX_FSTRING_NESTING &&
			    ! (ok = readReplacementField (string, delimiter,
			                                  isTriple, nesting + 1)))
				break;
			continue;
		}

		if (c == '\'' || c == '"')
		{
			const bool closed =
				readQuoted (string, c,
				            nesting < MAX_FSTRING_NESTING &&
				            isFStringPrefix (vStringValue (word)),
				            nesting + 1);

			vStringClear (word);
			/* most likely a missing '}', as in f"{x" */
			if (! closed && ! isTriple)
			{
				ok = false;
				break;
			}
			continue;
		}

		if (c == '#')
		{
			do
				c = getcFromInputFile ();
			while (c != EOF && c != '\n' && c != '\r');
			if (c == EOF)
				break;
		}
		if (c == '\n' || c == '\r')
		{
			/* neither can be part of an expression */
			if (! isTriple && isDefinitionNext ())
			{
				ungetcToInputFile (c);
				ok = false;
				break;
			}
			/* keep line breaks and indentation out of signatures */
			do
				c = getcFromInputFile ();
			while (c == ' ' || c == '\t');
			ungetcToInputFile (c);
			c = ' ';
		}
		vStringPut (string, c);

		if (isIdentifierChar (c))
			vStringPut (word, c);
		else
			vStringClear (word);

		if (c == '(' || c == '[' || c == '{')
			depth++;
		else if (c == ')' || c == ']')
		{
			if (depth > 0)
				depth--;
		}
		else if (c == '}')
		{
			if (depth == 0)
				break;
			depth--;
		}
		else if (c == ':' && depth == 0)
			inFormatSpec = true;
	}
	vStringDelete (word);
	return ok;
}

/* Reads an f-string up to and including its closing quote or quotes. */
static bool readFString (vString *const string, const int delimiter,
                         const bool isTriple, const int nesting)
{
	int quotes = 0;
	int c;

	while ((c = getcFromInputFile ()) != EOF)
	{
		if (c == delimiter)
		{
			if (! isTriple || ++quotes == 3)
				return true;
			continue;
		}
		for (; quotes > 0; quotes--)
			vStringPut (string, delimiter);

		if (c == '\\')
		{
			c = getcFromInputFile ();
			if (c == '{' || c == '}' || c == EOF)
				ungetcToInputFile (c); /* a backslash does not escape braces */
			else
				vStringPut (string, c);
		}
		else if (c == '{')
		{
			vStringPut (string, c);
			c = getcFromInputFile ();
			if (c == '{')
				vStringPut (string, c);
			else
			{
				ungetcToInputFile (c);
				if (! readReplacementField (string, delimiter, isTriple, nesting))
					return false;
			}
		}
		else if (! isTriple && (c == '\n' || c == '\r'))
		{
			ungetcToInputFile (c);
			break;
		}
		else
			vStringPut (string, c);
	}
	return false;
}

/* Reads the rest of a string literal whose first quote was just read. */
static bool readQuoted (vString *const string, const int quote,
                        const bool isFString, const int nesting)
{
	int d = getcFromInputFile ();
	bool isTriple = false;
	bool closed = true;

	vStringPut (string, quote);
	if (d != quote)
		ungetcToInputFile (d);
	else if ((d = getcFromInputFile ()) == quote)
		isTriple = true;
	else /* empty string */
	{
		ungetcToInputFile (d);
		vStringPut (string, quote);
		return true;
	}

	if (isFString)
		closed = readFString (string, quote, isTriple, nesting);
	else if (isTriple)
		closed = readTripleString (string, quote);
	else
		closed = readString (string, quote);
	vStringPut (string, quote);
	return closed;
}

static void readIdentifier (vString *const string, const int firstChar)
{
	int c = firstChar;
	do
	{
		vStringPut (string, c);
		c = getcFromInputFile ();
	}
	while (isIdentifierChar (c));
	ungetcToInputFile (c);
}

static void ungetToken (tokenInfo *const token)
{
	Assert (NextToken == NULL);
	NextToken = newToken ();
	copyToken (NextToken, token);
}

static void readTokenFull (tokenInfo *const token, bool inclWhitespaces)
{
	int c;
	int n;

	/* if we've got a token held back, emit it */
	if (NextToken)
	{
		/* Only TOKEN_INDENT updates the current indentation.  A token read by
		 * peekToken() starts with indent 0, so preserve the caller's indent
		 * when replaying any other token. */
		int indent = token->indent;
		copyToken (token, NextToken);
		if (token->type != TOKEN_INDENT)
			token->indent = indent;
		deleteToken (NextToken);
		NextToken = NULL;
		return;
	}

	token->type		= TOKEN_UNDEFINED;
	token->keyword	= KEYWORD_NONE;
	vStringClear (token->string);

getNextChar:

	n = 0;
	do
	{
		c = getcFromInputFile ();
		n++;
	}
	while (c == ' ' || c == '\t' || c == '\f');

	token->lineNumber   = getInputLineNumber ();
	token->filePosition = getInputFilePosition ();

	if (inclWhitespaces && n > 1 && c != '\r' && c != '\n')
	{
		ungetcToInputFile (c);
		vStringPut (token->string, ' ');
		token->type = TOKEN_WHITESPACE;
		return;
	}

	switch (c)
	{
		case EOF:
			token->type = TOKEN_EOF;
			break;

		case '\'':
		case '"':
		{
			token->type = TOKEN_STRING;
			readQuoted (token->string, c, FStringFollows, 0);
			FStringFollows = false;
			token->lineNumber = getInputLineNumber ();
			token->filePosition = getInputFilePosition ();
			break;
		}

		case '=':
		{
			int d = getcFromInputFile ();
			vStringPut (token->string, c);
			if (d == c)
			{
				vStringPut (token->string, d);
				token->type = TOKEN_OPERATOR;
			}
			else
			{
				ungetcToInputFile (d);
				token->type = c;
			}
			break;
		}

		case '-':
		{
			int d = getcFromInputFile ();
			if (d == '>')
			{
				vStringPut (token->string, c);
				vStringPut (token->string, d);
				token->type = TOKEN_ARROW;
				break;
			}
			ungetcToInputFile (d);
			/* fall through */
		}
		case '+':
		case '*':
		case '%':
		case '<':
		case '>':
		case '/':
		{
			int d = getcFromInputFile ();
			vStringPut (token->string, c);
			if (d != '=')
			{
				ungetcToInputFile (d);
				token->type = c;
			}
			else
			{
				vStringPut (token->string, d);
				token->type = TOKEN_OPERATOR;
			}
			break;
		}

		/* eats newline to implement line continuation  */
		case '\\':
		{
			int d = getcFromInputFile ();
			if (d == '\r')
				d = getcFromInputFile ();
			if (d != '\n')
				ungetcToInputFile (d);
			goto getNextChar;
		}

		case '#': /* comment */
		case '\r': /* newlines for indent */
		case '\n':
		{
			int indent = 0;
			do
			{
				if (c == '#')
				{
					do
						c = getcFromInputFile ();
					while (c != EOF && c != '\r' && c != '\n');
				}
				if (c == '\r')
				{
					int d = getcFromInputFile ();
					if (d != '\n')
						ungetcToInputFile (d);
				}
				indent = 0;
				while ((c = getcFromInputFile ()) == ' ' || c == '\t' || c == '\f')
				{
					if (c == '\t')
						indent += 8 - (indent % 8);
					else if (c == '\f') /* yeah, it's weird */
						indent = 0;
					else
						indent++;
				}
			} /* skip completely empty lines, so retry */
			while (c == '\r' || c == '\n' || c == '#');
			if (c == EOF) /* only white spaces on the last line */
				indent = 0;
			ungetcToInputFile (c);
			if (TokenContinuationDepth > 0)
			{
				if (inclWhitespaces)
				{
					vStringPut (token->string, ' ');
					token->type = TOKEN_WHITESPACE;
				}
				else
					goto getNextChar;
			}
			else
			{
				token->type = TOKEN_INDENT;
				token->indent = indent;
			}
			break;
		}

		default:
			if (! isIdentifierChar (c))
			{
				vStringPut (token->string, c);
				token->type = c;
			}
			else
			{
				/* FIXME: handle U, B, R and F string prefixes? */
				readIdentifier (token->string, c);
				if (isFStringPrefix (vStringValue (token->string)))
				{
					int d = getcFromInputFile ();
					ungetcToInputFile (d);
					FStringFollows = (d == '\'' || d == '"');
				}
				token->keyword = lookupKeyword (vStringValue (token->string), Lang_python);
				if (token->keyword == KEYWORD_NONE
					|| isSoftKeyword(token->keyword))
					token->type = TOKEN_IDENTIFIER;
				else
					token->type = TOKEN_KEYWORD;
			}
			break;
	}

	/* handle implicit continuation lines not to emit INDENT inside brackets
	 * https://docs.python.org/3.6/reference/lexical_analysis.html#implicit-line-joining */
	if (token->type == '(' ||
	    token->type == '{' ||
	    token->type == '[')
	{
		TokenContinuationDepth ++;
	}
	else if (TokenContinuationDepth > 0 &&
	         (token->type == ')' ||
	          token->type == '}' ||
	          token->type == ']'))
	{
		TokenContinuationDepth --;
	}
}

static void readToken (tokenInfo *const token)
{
	readTokenFull (token, false);
}

static const tokenInfo *peekToken (void)
{
	if (NextToken == NULL)
	{
		tokenInfo *t = newToken ();
		readToken (t);
		NextToken = t;
	}
	return NextToken;
}

/*================================= parsing =================================*/


static void pythonCollectorAppend (collector *const repr, const tokenInfo *const token)
{
	if (token->type != TOKEN_INDENT &&
	    token->type != TOKEN_WHITESPACE)
	{
		collectorCat (repr, token->string);
	}
	else
	{
		collectorPutSeparator (repr, ' ');
	}
}

static bool skipOverPair (tokenInfo *const token, int tOpen, int tClose,
                             collector *const repr, bool reprOuterPair)
{
	if (token->type == tOpen)
	{
		int depth = 1;

		if (repr && reprOuterPair)
			pythonCollectorAppend (repr, token);
		do
		{
			readTokenFull (token, true);
			if (repr && (reprOuterPair || token->type != tClose || depth > 1))
			{
				pythonCollectorAppend (repr, token);
			}
			if (token->type == tOpen)
				depth ++;
			else if (token->type == tClose)
				depth --;
		}
		while (token->type != TOKEN_EOF && depth > 0);
	}

	return token->type == tClose;
}

static bool skipLambdaArglist (tokenInfo *const token, collector *const repr)
{
	while (token->type != TOKEN_EOF && token->type != ':' &&
	       /* avoid reading too much, just in case */
	       token->type != TOKEN_INDENT)
	{
		bool readNext = true;

		if (token->type == '(')
			readNext = skipOverPair (token, '(', ')', repr, true);
		else if (token->type == '[')
			readNext = skipOverPair (token, '[', ']', repr, true);
		else if (token->type == '{')
			readNext = skipOverPair (token, '{', '}', repr, true);
		else if (token->keyword == KEYWORD_lambda)
		{ /* handle lambdas in a default value */
			if (repr)
				pythonCollectorAppend (repr, token);
			readTokenFull (token, true);
			readNext = skipLambdaArglist (token, repr);
			if (token->type == ':')
				readNext = true;
			if (readNext && repr)
				pythonCollectorAppend (repr, token);
		}
		else if (repr)
		{
			pythonCollectorAppend (repr, token);
		}

		if (readNext)
			readTokenFull (token, true);
	}
	return false;
}

static void readQualifiedName (tokenInfo *const nameToken)
{
	readToken (nameToken);

	if (nameToken->type == TOKEN_IDENTIFIER ||
	    nameToken->type == '.')
	{
		vString *qualifiedName = vStringNew ();
		tokenInfo *token = newToken ();
		bool expectDot = false;

		while ((expectDot && nameToken->type == '.') ||
		       (! expectDot && (nameToken->type == TOKEN_IDENTIFIER ||
		                        nameToken->type == '.')))
		{
			expectDot = (nameToken->type == TOKEN_IDENTIFIER);
			vStringCat (qualifiedName, nameToken->string);
			copyToken (token, nameToken);

			readToken (nameToken);
		}
		/* put the last, non-matching, token back */
		ungetToken (nameToken);

		copyToken (nameToken, token);
		nameToken->type = TOKEN_IDENTIFIER;
		vStringCopy (nameToken->string, qualifiedName);

		deleteToken (token);
		vStringDelete (qualifiedName);
	}
}

static bool isExpectedAfterCDef (const tokenInfo *const next)
{
	return (next->type == TOKEN_IDENTIFIER ||
	        next->keyword == KEYWORD_class ||
	        next->keyword == KEYWORD_import ||
	        next->type == '(');
}

static bool readCDefName (tokenInfo *const token, pythonKind *kind)
{
	readToken (token);

	if (token->keyword == SOFT_KEYWORD_extern ||
	    token->keyword == KEYWORD_import)
	{
		readToken (token);
		if (token->keyword == KEYWORD_from)
			return false;
	}

	if (token->keyword == KEYWORD_class)
	{
		*kind = PYTHON_CLASS_KIND;
		readToken (token);
	}
	else
	{
		/* skip the optional type declaration -- everything on the same line
		 * until an identifier followed by "(". */
		while (token->type != TOKEN_EOF &&
		       token->type != TOKEN_INDENT &&
		       token->type != '=' &&
		       token->type != ',' &&
		       token->type != ':')
		{
			if (token->type == '[')
			{
				if (skipOverPair (token, '[', ']', NULL, false))
					readToken (token);
			}
			else if (token->type == '(')
			{
				if (skipOverPair (token, '(', ')', NULL, false))
					readToken (token);
			}
			else if (token->type == TOKEN_IDENTIFIER &&
			         token->keyword != SOFT_KEYWORD_inline &&
			         peekToken ()->type == '(')
			{ /* okay, we really found a function, use this */
				*kind = PYTHON_FUNCTION_KIND;
				break;
			}
			else
				readToken (token);
		}
	}

	return token->type == TOKEN_IDENTIFIER;
}

static vString *parseParamTypeAnnotation (tokenInfo *const token,
										  collector *arglist)
{
	TRACE_ENTER();
	if (peekToken ()->type != ':')
	{
		TRACE_LEAVE_TEXT("type != :");
		return NULL;
	}
	readToken (token);

	pythonCollectorAppend (arglist, token);
	int depth = 0;
	collector t;
	collectorInit (&t, 0, 0);
	while (true)
	{
		readTokenFull (token, true);
		if (token->type == TOKEN_WHITESPACE)
		{
			pythonCollectorAppend (arglist, token);
			continue;
		}
		else if (token->type == TOKEN_EOF)
			break;

		if (token->type == '(' ||
			token->type == '[' ||
			token->type == '{')
			depth ++;
		else if (token->type == ')' ||
				 token->type == ']' ||
				 token->type == '}')
			depth --;

		if (depth < 0
			|| (depth == 0 && (token->type == '='
							   || token->type == ',')))
		{
			ungetToken (token);
			TRACE_LEAVE_TEXT("= or ,");
			return collectorFiniSteal (&t);
		}
		pythonCollectorAppend (arglist, token);
		pythonCollectorAppend (&t, token);
	}
	collectorFini (&t);
	TRACE_LEAVE_TEXT("return NULL");
	return NULL;
}

static vString *parseReturnTypeAnnotation (tokenInfo *const token)
{
	if (peekToken ()->type != TOKEN_ARROW)
		return NULL;
	readToken (token);

	int depth = 0;
	collector t;
	collectorInit (&t, 0, 0);
	while (true)
	{
		readToken (token);
		if (token->type == TOKEN_EOF)
			break;

		if (token->type == '(' ||
			token->type == '[' ||
			token->type == '{')
			depth ++;
		else if (token->type == ')' ||
				 token->type == ']' ||
				 token->type == '}')
			depth --;
		if (depth == 0 && token->type == ':')
		{
			ungetToken (token);
			return collectorFiniSteal (&t);
		}
		else
			pythonCollectorAppend (&t, token);
	}
	collectorFini (&t);
	return NULL;
}

struct typedParam {
	tokenInfo *token;
	vString *type;
};

static struct typedParam *makeTypedParam (tokenInfo *token, vString *type)
{
	struct typedParam *p = xMalloc (1, struct typedParam);
	p->token = token;
	p->type = type;
	return p;
}

static struct typedParam *makeTypedParamWithCopy (const tokenInfo *token, const vString *type)
{
	tokenInfo *token_copied = newToken ();
	copyToken (token_copied, token);


	vString *type_copied = type? vStringNewCopy (type): NULL;
	return makeTypedParam (token_copied, type_copied);
}

static void deleteTypedParam (struct typedParam *p)
{
	deleteToken (p->token);
	vStringDelete (p->type);	/* NULL is acceptable. */
	eFree (p);
}

static void parseArglist (tokenInfo *const token, const int kind,
						  collector *const arglist, ptrArray *const parameters)
{
	TRACE_ENTER();
	int prevTokenType = token->type;
	int depth = 1;

	if (kind != PYTHON_CLASS_KIND)
		pythonCollectorAppend (arglist, token);

	do
	{
		if (token->type != TOKEN_WHITESPACE &&
			/* for easy `*args` and `**kwargs` support, we also ignore
			 * `*`, which anyway can't otherwise screw us up */
			token->type != '*')
		{
			prevTokenType = token->type;
		}

		readTokenFull (token, true);
		if (kind != PYTHON_CLASS_KIND || token->type != ')' || depth > 1)
			pythonCollectorAppend (arglist, token);

		if (token->type == '(' ||
			token->type == '[' ||
			token->type == '{')
			depth ++;
		else if (token->type == ')' ||
				 token->type == ']' ||
				 token->type == '}')
			depth --;
		else if (kind != PYTHON_CLASS_KIND && depth == 1 &&
				 token->type == TOKEN_IDENTIFIER &&
				 (prevTokenType == '(' || prevTokenType == ',') &&
				 PythonKinds[PYTHON_PARAMETER_KIND].enabled)
		{
			tokenInfo *parameterName;
			vString *parameterType;
			struct typedParam *parameter;

			parameterName = newToken ();
			copyToken (parameterName, token);
			parameterType = parseParamTypeAnnotation (token, arglist);

			parameter = makeTypedParam (parameterName, parameterType);
			ptrArrayAdd (parameters, parameter);
		}
	}
	while (token->type != TOKEN_EOF && depth > 0);
	TRACE_LEAVE();
}

static void parseCArglist (tokenInfo *const token, const int kind,
						  collector *const arglist, ptrArray *const parameters)
{
	TRACE_ENTER();
	int depth = 1;
	tokenInfo *pname = newToken ();
	vString *ptype = vStringNew ();
	collectorCat (arglist, token->string);	/* '(' */

	while (true)
	{
		readToken (token);
		if (token->type == TOKEN_EOF)
		{
			/* Unexpected input. */
			collectorReset (arglist);
			ptrArrayClear (parameters);
			break;
		}

		if (depth == 1 && (token->type == ',' || token->type == ')'))
		{
			if (pname->type == TOKEN_IDENTIFIER)
			{
				struct typedParam *p;

				/*
				 * Clean up the type string.
				 * The type string includes the parameter name at the end.
				 * 1. Trim the parameter name at the end.
				 * 2. Then, trim the white space at the end of the type string.
				 * 3. If the type string is not empty,
				 *    3.a append (the type string + ' ' + the parameter name) to arglist.
				 *    3.b else just append the parameter name to arglist.
				 *
				 * FIXME:
				 * This doesn't work well with an array and a function pointer.
				 *
				 *   f(..., int seq [dim], ...)
				 *      in this case, dim is extracted as a parameter.
				 *
				 *   f(..., int (*fn)(int), ...)
				 *      in this case , int is extracted as a parameter.
				 */
				Assert (vStringLength (ptype) >= vStringLength (pname->string));
				size_t ptype_len = vStringLength (ptype) - vStringLength (pname->string);
				vStringTruncate (ptype, ptype_len);

				if (vStringLength (ptype) > 0)
				{
					vStringStripTrailing (ptype);
					if (vStringLength (ptype) > 0)
					{
						collectorCat (arglist, ptype);
						collectorPut (arglist, ' ');
					}
				}
				collectorCat (arglist, pname->string);

				p = makeTypedParamWithCopy (pname, vStringIsEmpty(ptype)? NULL: ptype);
				ptrArrayAdd (parameters, p);
			}
			if (token->type == ')')
			{
				collectorPut (arglist, ')');
				break;
			}
			collectorCatS (arglist, ", ");
			vStringClear (ptype);
			pname->type = TOKEN_UNDEFINED;
			continue;
		}

		if (token->type == '(' ||
			token->type == '[' ||
			token->type == '{')
		{
			vStringPut (ptype, token->type);
			depth ++;
			continue;
		}

		if (token->type == ')' ||
			token->type == ']' ||
			token->type == '}')
		{
			vStringPut (ptype, token->type);
			depth --;
			continue;
		}

		if (token->type == TOKEN_IDENTIFIER || token->type == TOKEN_KEYWORD)
		{
			if (vStringLength (ptype) > 0
				&& (isalnum ((unsigned char)vStringLast (ptype))
					|| vStringLast (ptype) == ','))
				vStringPut (ptype, ' ');
			vStringCat (ptype, token->string);

			if (!isdigit ((unsigned char)vStringLast (token->string)))
				copyToken (pname, token);
			continue;
		}

		vStringCat (ptype, token->string);
	}

	vStringDelete (ptype);
	deleteToken (pname);
	TRACE_LEAVE();
}

static bool parseClassOrDef (tokenInfo *const token,
                                const collector *const decorators,
                                pythonKind kind, bool isCDef)
{
	TRACE_ENTER();
	tokenInfo *name = NULL;
	ptrArray *parameters = NULL;
	NestingLevel *lv;
	int corkIndex;

	if (isCDef)
	{
		if (! readCDefName (token, &kind))
		{
			TRACE_LEAVE_TEXT("!readCDefName");
			return false;
		}
	}
	else
	{
		readToken (token);
		if (token->type != TOKEN_IDENTIFIER)
		{
			TRACE_LEAVE_TEXT("token->type != TOKEN_IDENTIFIER");
			return false;
		}
	}

	name = newToken ();
	copyToken (name, token);

	readToken (token);
	/* skip the type parameters:
	 *   def f[T] (...): ...
	 *   class C[T] (...): ...
	 * https://docs.python.org/3/reference/compound_stmts.html#type-params */
	if (token->type == '[')
	{
		if (skipOverPair (token, '[', ']', NULL, false))
			readToken (token);
	}

	/* collect parameters or inheritance */
	collector arglist;
	collectorInit (&arglist, 0, 0);

	if (token->type == '(')
	{
		parameters = ptrArrayNew ((ptrArrayDeleteFunc)deleteTypedParam);

		if (isCDef && kind != PYTHON_CLASS_KIND)
			parseCArglist (token, kind, &arglist, parameters);
		else
			parseArglist (token, kind, &arglist, parameters);
	}

	if (kind == PYTHON_CLASS_KIND)
		corkIndex = makeClassTag (name, &arglist, decorators);
	else
		corkIndex = makeFunctionTag (name, &arglist, decorators);

	lv = nestingLevelsPush (PythonNestingLevels, corkIndex);
	PY_NL (lv)->indentation = token->indent;

	deleteToken (name);
	collectorFini (&arglist);

	if (parameters && !ptrArrayIsEmpty (parameters))
	{
		unsigned int i;

		for (i = 0; i < ptrArrayCount (parameters); i++)
		{
			struct typedParam *parameter = ptrArrayItem (parameters, i);
			int paramCorkIndex = makeSimplePythonTag (parameter->token, PYTHON_PARAMETER_KIND);
			tagEntryInfo *e = getEntryInCorkQueue (paramCorkIndex);
			if (e && parameter->type)
			{
				e->extensionFields.typeRef [0] = eStrdup ("typename");
				e->extensionFields.typeRef [1] = vStringDeleteUnwrap (parameter->type);
				parameter->type = NULL;
			}
		}
	}
	ptrArrayDelete (parameters); /* NULL is acceptable. */

	tagEntryInfo *e;
	vString *t;
	if (kind != PYTHON_CLASS_KIND
		&& (e = getEntryInCorkQueue (corkIndex))
		&& (t = parseReturnTypeAnnotation (token)))
	{
		e->extensionFields.typeRef [0] = eStrdup ("typename");
		e->extensionFields.typeRef [1] = vStringDeleteUnwrap (t);
	}

	TRACE_LEAVE_TEXT("return true");
	return true;
}

static bool isDotsFollowedByCImport (const tokenInfo *const token, size_t *dotCount)
{
	if (token->keyword != SOFT_KEYWORD_cimport)
		return false;

	const char *s = vStringValue (token->string);
	size_t i = 0;

	while (s[i] == '.')
		i++;

	if (i > 0 && strcmp (s + i, "cimport") == 0)
	{
		if (dotCount)
			*dotCount = i;
		return true;
	}
	return false;
}

static bool parseImport (tokenInfo *const token)
{
	TRACE_ENTER();
	tokenInfo *fromModule = NULL;

	if (token->keyword == KEYWORD_from)
	{
		readQualifiedName (token);
		if (token->type == TOKEN_IDENTIFIER)
		{
			fromModule = newToken ();
			copyToken (fromModule, token);
			readToken (token);

			/* Because readToken() skips whitespace, readQualifiedName()
			 * produces the same token "..cimport" for both valid Python
			 * "from ..cimport import baz" (a relative module named
			 * "cimport") and valid Cython "from .. cimport rel_sym"
			 * (a relative cimport from "..").  Since "cimport" is a
			 * reserved word in Cython, checking whether the next token
			 * is "import" distinguishes the two. */
			size_t dotCount;
			if (token->keyword != KEYWORD_import &&
			    isDotsFollowedByCImport (fromModule, &dotCount))
			{
				ungetToken (token);
				vStringTruncate (fromModule->string, dotCount);
				fromModule->keyword = KEYWORD_NONE;
				token->type = TOKEN_IDENTIFIER;
				token->keyword = SOFT_KEYWORD_cimport;
				vStringCopyS (token->string, "cimport");
			}
		}
	}

	if (token->keyword == KEYWORD_import ||
	    token->keyword == SOFT_KEYWORD_cimport)
	{
		bool parenthesized = false;
		int moduleIndex;

		if (fromModule)
		{
			/* from X import ...
			 * --------------------
			 * X = (kind:module, role:namespace) */
			moduleIndex = makeSimplePythonRefTag (fromModule, NULL, PYTHON_MODULE_KIND,
												  PYTHON_MODULE_NAMESPACE,
												  XTAG_UNKNOWN);
		}

		do
		{
			readQualifiedName (token);

			/* support for `from x import (...)` */
			if (fromModule && ! parenthesized && token->type == '(')
			{
				parenthesized = true;
				readQualifiedName (token);
			}

			if (token->type == TOKEN_IDENTIFIER)
			{
				tokenInfo *name = newToken ();

				copyToken (name, token);
				readToken (token);
				/* if there is an "as", use it as the name */
				if (token->keyword == KEYWORD_as)
				{
					readToken (token);
					if (token->type == TOKEN_IDENTIFIER)
					{
						if (fromModule)
						{
							/* from x import Y as Z
							 * ----------------------------
							 * x = (kind:module,  role:namespace),
							 * Y = (kind:unknown, role:indirectlyImported, scope:module:X),
							 * Z = (kind:unknown, nameref:unknown:Y) */
							int index;

							/* Y */
							index = makeSimplePythonRefTag (name, NULL, PYTHON_UNKNOWN_KIND,
															PYTHON_UNKNOWN_INDIRECTLY_IMPORTED,
															XTAG_UNKNOWN);
							/* fill the scope field for Y */
							tagEntryInfo *e = getEntryInCorkQueue (index);
							if (e)
								e->extensionFields.scopeIndex = moduleIndex;

							/* Z */
							index = makeSimplePythonTag (token, PYTHON_UNKNOWN_KIND);
							/* fill the nameref filed for Y */
							if (PythonFields[F_NAMEREF].enabled)
							{
								vString *nameref = vStringNewInit (PythonKinds [PYTHON_UNKNOWN_KIND].name);
								vStringPut (nameref, ':');
								vStringCat (nameref, name->string);
								attachParserFieldToCorkEntry (index, PythonFields[F_NAMEREF].ftype,
															  vStringValue (nameref));
								vStringDelete (nameref);
							}
						}
						else
						{
							/* import x as Y
							 * ----------------------------
							 * x = (kind:module, role:indirectlyImported)
							 * Y = (kind:namespace, nameref:module:x)*/
							/* x */
							makeSimplePythonRefTag (name, NULL, PYTHON_MODULE_KIND,
							                        PYTHON_MODULE_INDIRECTLY_IMPORTED,
							                        XTAG_UNKNOWN);
							/* Y */
							int index = makeSimplePythonTag (token, PYTHON_NAMESPACE_KIND);
							/* fill the nameref filed for Y */
							if (PythonFields[F_NAMEREF].enabled)
							{
								vString *nameref = vStringNewInit (PythonKinds [PYTHON_MODULE_KIND].name);
								vStringPut (nameref, ':');
								vStringCat (nameref, name->string);
								attachParserFieldToCorkEntry (index, PythonFields[F_NAMEREF].ftype,
															  vStringValue (nameref));
								vStringDelete (nameref);
							}
						}

						copyToken (name, token);
						readToken (token);
					}
				}
				else
				{
					if (fromModule)
					{
						/* from x import Y
						   --------------
						   x = (kind:module,  role:namespace),
						   Y = (kind:unknown, role:imported, scope:module:x) */
						/* Y */
						int index = makeSimplePythonRefTag (name, NULL, PYTHON_UNKNOWN_KIND,
															PYTHON_UNKNOWN_IMPORTED,
															XTAG_UNKNOWN);
						/* fill the scope field for Y */
						tagEntryInfo *e = getEntryInCorkQueue (index);
						if (e)
							e->extensionFields.scopeIndex = moduleIndex;
					}
					else
					{
						/* import X
						   --------------
						   X = (kind:module, role:imported) */
						makeSimplePythonRefTag (name, NULL, PYTHON_MODULE_KIND,
						                        PYTHON_MODULE_IMPORTED,
						                        XTAG_UNKNOWN);
					}
				}

				deleteToken (name);
			}
		}
		while (token->type == ',');

		if (parenthesized && token->type == ')')
			readToken (token);
	}

	if (fromModule)
		deleteToken (fromModule);

	TRACE_LEAVE();
	return false;
}

/* this only handles the most common cases, but an annotation can be any
 * expression in theory.
 * this function assumes there must be an annotation, and doesn't do any check
 * on the token on which it is called: the caller should do that part. */
static bool skipVariableTypeAnnotation (tokenInfo *const token, collector *const repr)
{
	bool readNext = true;

	readToken (token);
	switch (token->type)
	{
		case '[': readNext = skipOverPair (token, '[', ']', repr, true); break;
		case '(': readNext = skipOverPair (token, '(', ')', repr, true); break;
		case '{': readNext = skipOverPair (token, '{', '}', repr, true); break;
		default: pythonCollectorAppend (repr, token);
	}
	if (readNext)
		readToken (token);
	/* skip subscripts and calls */
	while (token->type == '[' || token->type == '(' || token->type == '.' || token->type == '|')
	{
		switch (token->type)
		{
			case '[': readNext = skipOverPair (token, '[', ']', repr, true); break;
			case '(': readNext = skipOverPair (token, '(', ')', repr, true); break;
			case '|':
				pythonCollectorAppend (repr, token);
				skipVariableTypeAnnotation (token, repr);
				readNext = false;
				break;
			case '.':
				pythonCollectorAppend (repr, token);
				readToken (token);
				readNext = token->type == TOKEN_IDENTIFIER;
				if (readNext)
					pythonCollectorAppend (repr, token);
				break;
			default:  readNext = false; break;
		}
		if (readNext)
			readToken (token);
	}

	return false;
}

static bool isAtSimpleNamespace (tokenInfo *const token)
{
	if (token->type == TOKEN_IDENTIFIER
		&& vStringEqC (token->string, "SimpleNamespace"))
	{
		if (peekToken ()->type != '(')
			return false;
		readToken (token);
		return true;
	}

	if (token->type == TOKEN_IDENTIFIER
		&& vStringEqC (token->string, "types"))
	{
		readQualifiedName(token);
		if (token->type == TOKEN_IDENTIFIER
			&& vStringEqC (token->string, ".SimpleNamespace"))
		{
			if (peekToken ()->type != '(')
				return false;
			readToken (token);
			return true;
		}
	}
	return false;
}

static void parseSimpleNamespace (tokenInfo *const token, int namespaceIndex)
{
	TRACE_ENTER();

	nestingLevelsPush (PythonNestingLevels, namespaceIndex);
	int prevTokenType = token->type;
	int depth = 1;
	int lastIndex = CORK_NIL;

	do
	{
		if (token->type != TOKEN_WHITESPACE)
			prevTokenType = token->type;

		readTokenFull (token, true);

		if (token->type == '(' ||
			token->type == '[' ||
			token->type == '{')
			depth ++;
		else if (token->type == ')' ||
				 token->type == ']' ||
				 token->type == '}')
			depth --;
		else if (depth == 1 &&
				 token->type == TOKEN_IDENTIFIER &&
				 (prevTokenType == '(' || prevTokenType == ','))
			lastIndex = makeSimplePythonTag (token, PYTHON_UNKNOWN_KIND);
		else if (depth == 1 &&
				 token->keyword == KEYWORD_lambda &&
				 prevTokenType == '=' &&
				 lastIndex != CORK_NIL)
		{
			tagEntryInfo *e = getEntryInCorkQueue (lastIndex);
			if (e)
				e->kindIndex = PYTHON_FUNCTION_KIND; /* PYTHON_METHOD_KIND? */
			lastIndex = CORK_NIL;
		}
	}
	while (token->type != TOKEN_EOF && depth > 0);
	nestingLevelsPop (PythonNestingLevels);

	TRACE_LEAVE();
}

static void deleteNameToken (void *data)
{
	/* NULL stands for a name that is not tagged */
	if (data)
		deleteToken (data);
}

/* Reads an item that can be a target of an assignment, like `a' or `a.b[0]'.
 * Only a plain name is added to names; NULL is added for the others.
 * Returns false if the item can't be a target. */
static bool readAssignmentTarget (tokenInfo *const token, ptrArray *const names)
{
	if (token->type == '*')
		readToken (token);
	if (token->type != TOKEN_IDENTIFIER)
		return false;

	tokenInfo *name = newToken ();
	copyToken (name, token);
	readToken (token);

	while (token->type == '.' || token->type == '[' || token->type == '(')
	{
		if (name)
			deleteToken (name);
		name = NULL;

		if (token->type == '.')
		{
			readToken (token);
			/* `1.' is tokenized as `1' and `.' */
			if (token->type != TOKEN_IDENTIFIER)
				break;
		}
		else
		{
			while (TokenContinuationDepth > 0 && token->type != TOKEN_EOF)
				readToken (token);
		}
		readToken (token);
	}

	ptrArrayAdd (names, name);
	return token->type == ',' || token->type == '=';
}

static bool parseVariable (tokenInfo *const token, const pythonKind kind)
{
	TRACE_ENTER();
	/* In order to support proper tag type for lambdas in multiple
	 * assignations, we first collect all the names, and then try and map
	 * an assignation to it */
	ptrArray *nameTokens = ptrArrayNew (deleteNameToken);
	ptrArray *nameTypes = ptrArrayNew ((ptrArrayDeleteFunc)vStringDelete);
	collector type;
	collectorInit (&type, 0, 0);

	/* first, collect variable name tokens */
	while (token->type == TOKEN_IDENTIFIER)
	{
		tokenInfo *name = newToken ();
		copyToken (name, token);

		readToken (token);
		if (token->type == '.')
		{
			/* FIXME: what to do with dotted names?  We currently ignore them
			 *        as we need to do something not to break the whole
			 *        declaration, but the expected behavior is questionable */
			deleteToken (name);
			name = NULL;

			do
			{
				readToken (token);
			}
			while (token->type == TOKEN_IDENTIFIER ||
			       token->type == '.');
		}

		ptrArrayAdd (nameTokens, name);

		/* (parse and) skip annotations.  we need not to be too permissive because we
		 * aren't yet sure we're actually parsing a variable. */
		if (token->type == ':' && skipVariableTypeAnnotation (token, &type))
			readToken (token);

		if (collectorIsEmpty (&type))
			ptrArrayAdd (nameTypes, NULL);
		else
		{
			ptrArrayAdd (nameTypes, collectorFiniSteal (&type));
			collectorInit (&type, 0, 0);
		}

		if (token->type != ',')
			break;
		readToken (token);
		if (token->type == '*')
			readToken (token);
	}
	collectorFini (&type);

	/* then, if it's a proper assignation, try and map assignations so that
	 * we catch lambdas and alike.  In `a = b = 1', what comes after the first
	 * `=' is not a value but the next targets: collect them for the next turn. */
	while (token->type == '=')
	{
		TRACE_PRINT("operator: =");
		const unsigned int nameCount = ptrArrayCount (nameTokens);
		unsigned int i = 0;
		ptrArray *nextTokens = ptrArrayNew (deleteNameToken);
		bool atTarget = true;

		do
		{
			const tokenInfo *const nameToken = i < nameCount
				? ptrArrayItem (nameTokens, i) : NULL;
			const vString *const type = i < ptrArrayCount (nameTypes)
				? ptrArrayItem (nameTypes, i) : NULL;
			i++;

			readToken (token);

			if (! nameToken)
				/* nothing */;
			else if (token->keyword == KEYWORD_lambda)
			{
				TRACE_PRINT("keyword: lambda");
				tokenInfo *anon  = NULL;
				collector arglist;
				collectorInit (&arglist, 0, 0);
				if (type)
				{
					anon = newToken ();
					copyToken (anon, token);
				}
				readToken (token);
				collectorPut (&arglist, '(');
				skipLambdaArglist (token, &arglist);
				collectorPut (&arglist, ')');
				if (type)
				{
					/* How to handle lambda assigned to a variable
					 * --------------------------------------------
					 *
					 * input.py:
					 *
					 * 	  id = lambda var: var
					 * 	  id_t: Callable[[int], int] = lambda var: var
					 *
					 * `id' is tagged as a function kind object like:
					 *
					 *    id	input.py	/^id = lambda var: var$/;"	function
					 *
					 * For `id_t' we cannot do the same as `id'.
					 *
					 * We should not store `Callable[[int], int]' to typeref
					 * field of the tag of `id_t' if the tag has "function" as
					 * its kind because users expect the typeref field of a
					 * function kind represents a type for the value returned
					 * from the function (return type).
					 *
					 * the unexpected tag:
					 *
					 *    id_t	input.py	/^id_t: Callable[[int], int] = lambda var: var$/;"	function \
					 *                          typeref:typename:Callable[[int], int]
					 *
					 * If we make a tag for `id_t' as a function, we should
					 * attach `typeref:typename:int' and `signature:(int)'. To
					 * achieve this, we have to make ctags analyze
					 * `Callable[[int], int]'.  However, we want to avoid the
					 * level of analyzing.
					 *
					 * For recording `Callable[[int], int]', a valuable
					 * information in the input, we use indirection.
					 *
					 *    id_t	input.py	/^id_t: Callable[[int], int] = lambda var: var$/;"	variable \
					 *                          typeref:typename:Callable[[int], int]	nameref:function:anonFuncNNN
					 *    anonFuncNNN	input.py	/^id_t: Callable[[int], int] = lambda var: var$/;"	function \
					 *                          extras:anonymous
					 */
					int vindex = makeSimplePythonTag (nameToken, kind);
					vStringClear (anon->string);
					anonGenerate (anon->string, "anonFunc", PYTHON_FUNCTION_KIND);
					int findex = makeFunctionTag (anon, &arglist, NULL);
					tagEntryInfo *fe = getEntryInCorkQueue (findex);
					if (fe)
						markTagExtraBit (fe, XTAG_ANONYMOUS);

					tagEntryInfo *ve = getEntryInCorkQueue (vindex);
					if (ve)
					{
						ve->extensionFields.typeRef [0] = eStrdup ("typename");
						ve->extensionFields.typeRef [1] = vStringStrdup (type);
						vString *nameref = vStringNewInit (PythonKinds [PYTHON_FUNCTION_KIND].name);
						vStringPut (nameref, ':');
						vStringCat (nameref, anon->string);
						attachParserField (ve, PythonFields[F_NAMEREF].ftype,
										   vStringValue (nameref));
						vStringDelete (nameref);
					}
					if (anon)
						deleteToken (anon);
				}
				else
					makeFunctionTag (nameToken, &arglist, NULL);
				collectorFini (&arglist);
			}
			else
			{
				TRACE_PRINT("name: %s", vStringValue(nameToken->string));
				bool isAtSN = isAtSimpleNamespace(token);
				int index = makeSimplePythonTag (nameToken,
												 ((kind != PYTHON_LOCAL_VARIABLE_KIND) && isAtSN)
												 ? PYTHON_NAMESPACE_KIND
												 : kind);
				if (isAtSN)
					parseSimpleNamespace(token, index);
				tagEntryInfo *e = getEntryInCorkQueue (index);
				if (e && type)
				{
					e->extensionFields.typeRef [0] = eStrdup ("typename");
					e->extensionFields.typeRef [1] = vStringStrdup (type);
				}
			}

			atTarget = atTarget && readAssignmentTarget (token, nextTokens);

			/* skip until next initializer */
			while (! atTarget &&
			       (TokenContinuationDepth > 0 || token->type != ',') &&
			       token->type != TOKEN_EOF &&
			       token->type != ';' &&
			       token->type != TOKEN_INDENT)
			{
				readToken (token);
			}
		}
		while (token->type == ',' && (atTarget || i < nameCount));

		/* if we got leftover to initialize, just make variables out of them.
		 * This handles cases like `a, b, c = (c, d, e)` -- or worse */
		for (; i < nameCount; i++)
		{
			const tokenInfo *const nameToken = ptrArrayItem (nameTokens, i);
			if (nameToken)
				makeSimplePythonTag (nameToken, kind);
		}

		ptrArrayDelete (nameTokens);
		nameTokens = nextTokens;
		ptrArrayClear (nameTypes);

		if (! atTarget)
			break;
	}

	ptrArrayDelete (nameTokens);
	ptrArrayDelete (nameTypes);

	TRACE_LEAVE_TEXT("return false");
	return false;
}

/* pops any level >= to indent */
static void setIndent (tokenInfo *const token)
{
	NestingLevel *lv = nestingLevelsGetCurrent (PythonNestingLevels);

	while (lv && PY_NL (lv)->indentation >= token->indent)
	{
		setTagEndLineToCorkEntry (lv->corkIndex, token->lineNumber);

		nestingLevelsPop (PythonNestingLevels);
		lv = nestingLevelsGetCurrent (PythonNestingLevels);
	}
}

static bool parseType (tokenInfo *const token, pythonKind kind)
{
	TRACE_ENTER();
	/* https://docs.python.org/3.14/reference/simple_stmts.html#type */
	int index = makeSimplePythonTag (token, kind);
	tagEntryInfo *e = getEntryInCorkQueue (index);
	if (e)
	{
		/* Technically the type statement creates variables of type typing.TypeAliasType,
		 * which is a different thing from typing.TypeAlias (which is deprecated).
		 * Thus it would be misleading to claim they're of type TypeAlias. */
		e->extensionFields.typeRef [0] = eStrdup ("typename");
		e->extensionFields.typeRef [1] = eStrdup ("TypeAliasType");
	}

	readToken (token);

	if (token->type == '[')
	{
		if (skipOverPair (token, '[', ']', NULL, false))
			readToken (token);
	}
	if (token->type == TOKEN_EOF)
	{
		TRACE_LEAVE_TEXT("Unexpected EOF");
		return false;
	}

	collector tspec;
	collectorInit (&tspec, 0, 0);
	bool r = skipVariableTypeAnnotation (token, &tspec);
	collectorFini (&tspec);
	TRACE_LEAVE();
	return r;
}

static void findPythonTags (void)
{
	TRACE_ENTER();

	tokenInfo *const token = newToken ();
	collector decorators;
	collectorInit (&decorators, 0, 0);
	bool atStatementStart = true;

	TokenContinuationDepth = 0;
	NextToken = NULL;
	FStringFollows = false;
	PythonNestingLevels = nestingLevelsNew (sizeof (struct pythonNestingLevelUserData));

	readToken (token);
	while (token->type != TOKEN_EOF)
	{
		tokenType iterationTokenType = token->type;
		bool readNext = true;

		/* skip async keyword that confuses decorator parsing before a def */
		if (token->keyword == KEYWORD_async)
			readToken (token);

		if (token->type == TOKEN_INDENT)
			setIndent (token);
		else if (token->keyword == KEYWORD_class ||
		         token->keyword == KEYWORD_def)
		{
			pythonKind kind = token->keyword == KEYWORD_class ? PYTHON_CLASS_KIND : PYTHON_FUNCTION_KIND;

			readNext = parseClassOrDef (token, &decorators, kind, false);
		}
		else if ((token->keyword == SOFT_KEYWORD_cdef ||
		          token->keyword == SOFT_KEYWORD_cpdef) &&
		         atStatementStart &&
		         isExpectedAfterCDef (peekToken ()))
		{
			readNext = parseClassOrDef (token, &decorators, PYTHON_FUNCTION_KIND, true);
		}
		else if (token->keyword == KEYWORD_from ||
		         token->keyword == KEYWORD_import ||
		         (token->keyword == SOFT_KEYWORD_cimport &&
		          atStatementStart &&
		          peekToken ()->type == TOKEN_IDENTIFIER))
		{
			readNext = parseImport (token);
		}
		else if (token->type == '(')
		{ /* skip parentheses to avoid finding stuff inside them */
			readNext = skipOverPair (token, '(', ')', NULL, false);
		}
		else if (token->type == TOKEN_IDENTIFIER && atStatementStart)
		{
			NestingLevel *lv = nestingLevelsGetCurrent (PythonNestingLevels);
			tagEntryInfo *lvEntry = getEntryOfNestingLevel (lv);
			pythonKind kind = PYTHON_VARIABLE_KIND;

			if (lvEntry && lvEntry->kindIndex != PYTHON_CLASS_KIND)
				kind = PYTHON_LOCAL_VARIABLE_KIND;

			if (token->keyword == SOFT_KEYWORD_type &&
			    peekToken ()->type == TOKEN_IDENTIFIER)
			{
				/* Yes. this is a type statement. */
				readToken (token);
				readNext = parseType (token, kind);
			}
			else
				readNext = parseVariable (token, kind);
		}
		else if (token->type == '@' && atStatementStart &&
		         PythonFields[F_DECORATORS].enabled)
		{
			/* collect decorators */
			readQualifiedName (token);
			if (token->type != TOKEN_IDENTIFIER)
				readNext = false;
			else
			{
				collectorJoin (&decorators, ',', token->string);
				readToken (token);
				readNext = skipOverPair (token, '(', ')', &decorators, true);
			}
		}

		/* clear collected decorators for any non-decorator tokens non-indent
		 * token.  decorator collection takes care of skipping the possible
		 * argument list, so we should never hit here parsing a decorator */
		if (iterationTokenType != TOKEN_INDENT &&
		    iterationTokenType != '@' &&
		    PythonFields[F_DECORATORS].enabled)
		{
			collectorReset (&decorators);
		}

		atStatementStart = (token->type == TOKEN_INDENT || token->type == ';');

		if (readNext)
			readToken (token);
	}

	/* close the scopes left open when the last line has no newline */
	token->indent = 0;
	setIndent (token);

	nestingLevelsFree (PythonNestingLevels);
	collectorFini (&decorators);
	deleteToken (token);
	Assert (NextToken == NULL);
	TRACE_LEAVE();
}

static void initialize (const langType language)
{
	Lang_python = language;

	TokenPool = objPoolNew (16, newPoolToken, deletePoolToken, clearPoolToken, NULL);
	addKeywordGroup (&PythonRestKeywords, Lang_python);
}

static void finalize (langType language CTAGS_ATTR_UNUSED, bool initialized)
{
	if (!initialized)
		return;

	objPoolDelete (TokenPool);
}

extern parserDefinition* PythonParser (void)
{
	static const char *const extensions[] = { "py", "pyw", "pyx", "pxd", "pxi", "scons",
											  "wsgi", NULL };
	static const char *const aliases[] = { "python[23]*", "scons", NULL };
	parserDefinition *def = parserNew ("Python");
	def->kindTable = PythonKinds;
	def->kindCount = ARRAY_SIZE (PythonKinds);
	def->extensions = extensions;
	def->aliases = aliases;
	def->parser = findPythonTags;
	def->initialize = initialize;
	def->finalize = finalize;
	def->keywordTable = PythonKeywordTable;
	def->keywordCount = ARRAY_SIZE (PythonKeywordTable);
	def->fieldTable = PythonFields;
	def->fieldCount = ARRAY_SIZE (PythonFields);
	def->useCork = CORK_QUEUE;
	def->requestAutomaticFQTag = true;
	def->versionCurrent = 1;
	def->versionAge = 1;
	return def;
}
