/*
 *	 Copyright (c) 2019, Karol Samborski
 *
 *	 This source code is released for free distribution under the terms of the
 *	 GNU General Public License version 2 or (at your option) any later version.
 *
 *	 This module contains functions for generating tags for TypeScript language
 *	 files.
 *
 *	 Reference: https://github.com/Microsoft/TypeScript/blob/master/doc/TypeScript%20Language%20Specification.pdf
 *
 */

/*
 *	 INCLUDE FILES
 */
#include "general.h"    /* must always come first */

#include <stdio.h>
#include <stdarg.h>
#include <string.h>

#include "parse.h"
#include "objpool.h"
#include "keyword.h"
#include "read.h"
#include "numarray.h"
#include "routines.h"
#include "entry.h"
#include "inline.h"
#include "unwindi.h"
#include "trace.h"

#define STATUS2STRING(status)									\
	((status) == PARSER_FINISHED ? "FINISHED" :					\
	 (status) == PARSER_NEEDS_MORE_INPUT ? "needs_more_input" :	\
	 (status) == PARSER_FAILED ? "failed" : "unknown")
#define TRACE_LEAVE_WITH_RESULT(RESULT)					\
	TRACE_LEAVE_TEXT("status: %s, unusedChars: %u",		\
					 STATUS2STRING((RESULT)->status),	\
					 (RESULT)->unusedChars)
#define TRACE_LEAVE_WITH_RESULT_AND_TOKEN(RESULT,TOKEN)					\
	TRACE_LEAVE_TEXT("status: %s, unusedChars: %u%s%s%s%s",				\
					 STATUS2STRING((RESULT)->status),					\
					 (RESULT)->unusedChars,								\
					 ((RESULT)->status == PARSER_FAILED)?"":", ",		\
					 ((RESULT)->status == PARSER_FAILED)?"":decodeToken(TOKEN), \
					 ((RESULT)->status == PARSER_FAILED)?"":", str: ",	\
					 ((RESULT)->status == PARSER_FAILED)?"":vStringValue((TOKEN)->string))
#define TRACE_LEAVE_IN_THE_MIDDLE()				\
	TRACE_LEAVE_TEXT("(in the middle)")
#define TRACE_LEAVE_IN_THE_STAGE(STAGE)				\
	TRACE_LEAVE_TEXT("(at the stage %d)", STAGE)
#ifdef DO_TRACING
static const char *encodeString (const char *str)
{
	static vString *buf;
	buf = vStringNewOrClearWithAutoRelease (buf);

	while (*str)
	{
		if (*str == '\n')
		{
			vStringPut (buf, '\\');
			vStringPut (buf, 'n');
		}
		else if (*str == '\t')
		{
			vStringPut (buf, '\\');
			vStringPut (buf, 't');
		}
		else if (*str == '\r')
		{
			vStringPut (buf, '\\');
			vStringPut (buf, 'r');
		}
		else if (*str == '\f')
		{
			vStringPut (buf, '\\');
			vStringPut (buf, 'f');
		}
		else
			vStringPut (buf, *str);
		str++;
	}

	return vStringValue (buf);
}

static const char *encodeChar (const char c)
{
	const char str[] = {c, '\0'};
	return encodeString(str);
}
#endif

#define isType(token,t)     (bool) ((token)->type == (t))
#define isKeyword(token,k)  (bool) ((token)->keyword == (k))
#define newToken() (objPoolGet (TokenPool))
#define deleteToken(t) (objPoolPut (TokenPool, (t)))
#define isIdentChar(c) \
	(isalpha (c) || isdigit (c) || (c) == '$' || \
	 (c) == '@' || (c) == '_' || (c) == '#' || \
	 (c) >= 0x80)

#define PARSER_DEF(fname, pfun, word, stateField) \
	CTAGS_INLINE void parse ## fname (const int c, tokenInfo * const token, \
									  parserState *state, \
									  parserResult * const result)	\
	{ \
		TRACE_ENTER();									   \
		pfun (c, token, word, &state->stateField, result); \
		TRACE_LEAVE_WITH_RESULT_AND_TOKEN(result, token);	\
	}

#define SINGLE_CHAR_PARSER_DEF(fname, ch, ttype) \
	CTAGS_INLINE void parse ## fname (const int c, tokenInfo * const token, \
									  parserState *state, \
									  parserResult * const result)	\
	{ \
		TRACE_ENTER();								\
		parseOneChar (c, token, ch, ttype, result); \
		TRACE_LEAVE_WITH_RESULT_AND_TOKEN(result, token);	\
	}

#define MULTI_CHAR_PARSER_DEF(fname, chs, ...) \
	CTAGS_INLINE void parse ## fname (const int c, tokenInfo * const token, \
									  parserState *state, \
									  parserResult * const result)	\
	{ \
		TRACE_ENTER();								\
		tokenType types[] = { __VA_ARGS__ }; \
		parseChar (c, token, state, result, chs, types); \
		TRACE_LEAVE_WITH_RESULT_AND_TOKEN(result, token);	\
	}

#define WORD_TOKEN_PARSER_DEF(fname, w, ttype) \
	CTAGS_INLINE void parse ## fname (const int c, tokenInfo * const token, \
									  parserState *state, \
									  parserResult * const result)	\
	{ \
		TRACE_ENTER();								\
		parseWordToken (c, token, w, ttype, &state->num, result); \
		TRACE_LEAVE_WITH_RESULT_AND_TOKEN(result, token);	\
	}

#define BLOCK_PARSER_DEF(fname, start, end, ttype) \
	CTAGS_INLINE void parse ## fname (const int c, tokenInfo * const token, \
									  parserState *state, \
									  parserResult * const result)	\
	{ \
		TRACE_ENTER();								\
		parseBlock (c, token, ttype, start, end, &state->block, result); \
		TRACE_LEAVE_WITH_RESULT_AND_TOKEN(result, token);	\
	}

/*
 *	DATA DEFINITIONS
 */
static langType Lang_ts;
static objPool *TokenPool = NULL;

/*	Used to specify type of keyword.
 */
enum eKeywordId {
	KEYWORD_as,
	KEYWORD_async,
	KEYWORD_await,
	KEYWORD_class,
	KEYWORD_constructor,
	KEYWORD_const,
	KEYWORD_enum,
	KEYWORD_extends,
	KEYWORD_for,
	KEYWORD_function,
	KEYWORD_instanceof,
	KEYWORD_in,
	KEYWORD_interface,
	KEYWORD_implements,
	KEYWORD_let,
	KEYWORD_namespace,
	KEYWORD_new,
	KEYWORD_of,
	KEYWORD_private,
	KEYWORD_protected,
	KEYWORD_public,
	KEYWORD_return,
	KEYWORD_readonly,
	KEYWORD_static,
	KEYWORD_this,
	KEYWORD_type,
	KEYWORD_typeof,
	KEYWORD_var,
	KEYWORD_while
};
typedef int keywordId; /* to allow KEYWORD_NONE */

typedef enum eTokenType {
	TOKEN_UNDEFINED,
	TOKEN_EOF,
	TOKEN_CHARACTER,
	TOKEN_SEMICOLON,
	TOKEN_COLON,
	TOKEN_QUESTION_MARK,
	TOKEN_COMMA,
	TOKEN_KEYWORD,
	TOKEN_IDENTIFIER,
	TOKEN_STRING,
	TOKEN_GENERIC,
	TOKEN_PERIOD,
	TOKEN_OPEN_CURLY,
	TOKEN_CLOSE_CURLY,
	TOKEN_OPEN_PAREN,
	TOKEN_CLOSE_PAREN,
	TOKEN_OPEN_SQUARE,
	TOKEN_CLOSE_SQUARE,
	TOKEN_EQUAL_SIGN,
	TOKEN_STAR,
	TOKEN_NL,
	TOKEN_COMMENT_BLOCK,
	TOKEN_PARENS,
	TOKEN_SQUARES,
	TOKEN_CURLIES,
	TOKEN_PIPE,
	TOKEN_AMPERSAND,
	TOKEN_ARROW,
	TOKEN_NUMBER,
	TOKEN_AT,
	TOKEN_MINUS,
	TOKEN_PLUS,
	TOKEN_BANG,
	TOKEN_DIV,
	TOKEN_POWER,
	TOKEN_GREATER,
	TOKEN_LOWER
} tokenType;

typedef enum {
	TSTAG_FUNCTION,
	TSTAG_CLASS,
	TSTAG_INTERFACE,
	TSTAG_ENUM,
	TSTAG_ENUMERATOR,
	TSTAG_METHOD,
	TSTAG_NAMESPACE,
	TSTAG_PARAMETER,
	TSTAG_PROPERTY,
	TSTAG_VARIABLE,
	TSTAG_LOCAL,
	TSTAG_CONSTANT,
	TSTAG_GENERATOR,
	TSTAG_ALIAS
} tsKind;

typedef enum {
	F_PROPERTIES,
} tsField;

typedef struct sTokenInfo {
	tokenType type;
	keywordId keyword;
	vString *string;
	int scope;
	unsigned long lineNumber;
	MIOPos filePosition;
	keywordId accessKeyword;
	bool isStatic;
} tokenInfo;
#include "d-typescript.h"

typedef struct sCommentState {
	int parsed;
	int blockParsed;
	bool isBlock;
} commentState;

typedef struct sBlockState {
	int parsed;
	int nestLevel;
	int curlyLevel;
	/* The last character outside spaces, comments, and literals, and the
	 * identifier ending at it, for telling regex literals from divisions. */
	int lastChar;
	char word[sizeof ("instanceof")];
	size_t wordLen;
} blockState;

static fieldDefinition TsFields[] = {
	{
		.name = "properties",
		.description = "properties (static)",
		.enabled = false,
		.version = 1,
	},
};

static const keywordTable TsKeywordTable [] = {
	/* keyword		  keyword ID */
	{ "as"	        , KEYWORD_as          },
	{ "async"       , KEYWORD_async       },
	{ "await"       , KEYWORD_await       },
	{ "class"       , KEYWORD_class       },
	{ "const"       , KEYWORD_const       },
	{ "constructor" , KEYWORD_constructor },
	{ "enum"        , KEYWORD_enum        },
	{ "extends"     , KEYWORD_extends     },
	{ "for"         , KEYWORD_for         },
	{ "function"    , KEYWORD_function    },
	{ "in"          , KEYWORD_in          },
	{ "interface"   , KEYWORD_interface   },
	{ "implements"  , KEYWORD_implements  },
	{ "let"         , KEYWORD_let         },
	{ "namespace"   , KEYWORD_namespace   },
	{ "new"			, KEYWORD_new		  },
	{ "of"          , KEYWORD_of          },
	{ "private"     , KEYWORD_private     },
	{ "protected"   , KEYWORD_protected   },
	{ "public"      , KEYWORD_public      },
	{ "static"      , KEYWORD_static      },
	{ "this"        , KEYWORD_this        },
	{ "type"        , KEYWORD_type        },
	{ "typeof"      , KEYWORD_typeof      },
	{ "var"         , KEYWORD_var         },
	{ "while"       , KEYWORD_while       }
};

static kindDefinition TsKinds [] = {
	{ true,  'f', "function",     "functions"                                       },
	{ true,  'c', "class",        "classes"                                         },
	{ true,  'i', "interface",    "interfaces"                                      },
	{ true,  'g', "enum",         "enums"                                           },
	{ true,  'e', "enumerator",   "enumerators (values inside an enumeration)"      },
	{ true,  'm', "method",       "methods"                                         },
	{ true,  'n', "namespace",    "namespaces"                                      },
	{ false, 'z', "parameter",    "function parameters inside function definitions" },
	{ true,  'p', "property",     "properties"                                      },
	{ true,  'v', "variable",     "variables"                                       },
	{ false, 'l', "local",        "local variables"                                 },
	{ true,  'C', "constant",     "constants"                                       },
	{ true,  'G', "generator",    "generators"                                      },
	{ true,  'a', "alias",        "aliases",                                        }
};

typedef enum eParserResult {
	PARSER_FINISHED,
	PARSER_NEEDS_MORE_INPUT,
	PARSER_FAILED
} parserResultStatus;

typedef struct sParserResult {
	parserResultStatus status;
	unsigned int unusedChars;
} parserResult;

typedef union uParserState {
	int num;
	blockState block;
	commentState comment;
	char ch;
} parserState;

static struct sUwiStats tsUwiStats;

typedef void (*Parser)(const int c, tokenInfo *const,
					   parserState *state, parserResult *const);

static bool tryParser(Parser parser, tokenInfo *const token, bool skipWhite);
CTAGS_INLINE void parseStringRegex(const int c, tokenInfo * const token,
								   parserState *state, parserResult * const result);
CTAGS_INLINE void parseStringSQuote(const int c, tokenInfo * const token,
									parserState *state, parserResult * const result);
CTAGS_INLINE void parseStringDQuote(const int c, tokenInfo * const token,
									parserState *state, parserResult * const result);
CTAGS_INLINE void parseStringTemplate(const int c, tokenInfo * const token,
									  parserState *state, parserResult * const result);

static int emitTag(const tokenInfo *const token, const tsKind kind)
{
	TRACE_PRINT("tag: %s", vStringValue (token->string));

	if (! TsKinds [kind].enabled)
		return CORK_NIL;

	static const char *const access [3] = {
		"private",
		"protected",
		"public"
	};

	const char *name = vStringValue (token->string);
	tagEntryInfo e;

	initTagEntry (&e, name, kind);
	updateTagLine (&e, token->lineNumber, token->filePosition);
	e.extensionFields.scopeIndex = token->scope;

	switch (token->accessKeyword)
	{
		case KEYWORD_public:
			e.extensionFields.access = access [2];
			break;
		case KEYWORD_protected:
			e.extensionFields.access = access [1];
			break;
		case KEYWORD_private:
			e.extensionFields.access = access [0];
			break;
	}

	if (token->isStatic)
		attachParserField (&e, TsFields[F_PROPERTIES].ftype, "static");

	return makeTagEntry (&e);
}

static void *newPoolToken (void *createArg CTAGS_ATTR_UNUSED)
{
	tokenInfo *token = xMalloc (1, tokenInfo);
	token->scope = CORK_NIL;
	token->string = NULL;

	return token;
}

static void clearPoolToken (void *data)
{
	tokenInfo *token = data;

	token->type            = TOKEN_UNDEFINED;
	token->keyword         = KEYWORD_NONE;
	token->lineNumber      = uwiGetLineNumber ();
	token->filePosition    = uwiGetFilePosition ();

	token->scope = CORK_NIL;

	token->accessKeyword = KEYWORD_NONE;
	token->isStatic      = false;

	token->string = vStringNewOrClear (token->string);
}

static void deletePoolToken (void *data)
{
	tokenInfo *token = data;
	vStringDelete (token->string); /* NULL is acceptable */
	eFree (token);
}

static void copyToken (tokenInfo *const dest, const tokenInfo *const src,
					   bool scope)
{
	dest->lineNumber = src->lineNumber;
	dest->filePosition = src->filePosition;
	dest->type = src->type;
	dest->keyword = src->keyword;
	vStringCopy (dest->string, src->string);
	if (scope)
		dest->scope = src->scope;
}

static void initToken (tokenInfo *const token, tokenType type)
{
	token->type = type;
	token->keyword = KEYWORD_NONE;
	token->lineNumber   = uwiGetLineNumber ();
	token->filePosition = uwiGetFilePosition ();
}

CTAGS_INLINE bool whiteChar(const int c)
{
	return c == ' ' || c == '\r' || c == '\t';
}

CTAGS_INLINE void parseWhiteChars(const int c, tokenInfo *const token,
								  parserState *state,
								  parserResult * const result)
{
	TRACE_ENTER();

	if (whiteChar (c))
	{
		result->status = PARSER_NEEDS_MORE_INPUT;
		state->num += 1;

		TRACE_LEAVE_WITH_RESULT(result);
		return;
	}

	if (state->num == 0)
	{
		result->status = PARSER_FAILED;

		TRACE_LEAVE_WITH_RESULT(result);
		return;
	}

	result->status = PARSER_FINISHED;
	result->unusedChars = 1;

	TRACE_LEAVE_WITH_RESULT(result);
}

CTAGS_INLINE void parseOneChar(const int c, tokenInfo *const token, const char expected,
							   const tokenType type, parserResult *const result)
{
	TRACE_ENTER_TEXT("char: %c", expected);

	if (c != expected)
	{
		result->status = PARSER_FAILED;

		TRACE_LEAVE_WITH_RESULT(result);
		return;
	}

	initToken (token, type);
	result->status = PARSER_FINISHED;

	TRACE_LEAVE_WITH_RESULT(result);
}

CTAGS_INLINE void parseChar(const int c, tokenInfo *const token, void *state,
							parserResult *const result,
							const char *chars, const tokenType *types)
{
	TRACE_ENTER_TEXT("chars: %s", encodeString (chars));

	const char *pos = strchr (chars, c);

	if (pos)
	{
		TRACE_PRINT("found: %s", encodeChar(*pos));

		result->status = PARSER_FINISHED;
		initToken (token, types[pos - chars]);

		TRACE_LEAVE_WITH_RESULT(result);
		return;
	}

	result->status = PARSER_FAILED;

	TRACE_LEAVE_WITH_RESULT(result);
}

CTAGS_INLINE void parseWord(const int c, tokenInfo *const token, const char *word, int *parsed,
							parserResult *const result)
{
	TRACE_ENTER();

	if (word [*parsed] == '\0')
	{
		if (isIdentChar (c))
		{
			result->status = PARSER_FAILED;

			TRACE_LEAVE_WITH_RESULT(result);
			return;
		}

		vStringCatS (token->string, word);
		initToken (token, TOKEN_KEYWORD);
		token->keyword = lookupKeyword (vStringValue (token->string), Lang_ts);

		result->unusedChars = 1;
		result->status = PARSER_FINISHED;

		TRACE_LEAVE_WITH_RESULT(result);
		return;
	}

	if (c == word [*parsed])
	{
		*parsed += 1;

		result->status = PARSER_NEEDS_MORE_INPUT;

		TRACE_LEAVE_WITH_RESULT(result);
		return;
	}

	result->status = PARSER_FAILED;

	TRACE_LEAVE_WITH_RESULT(result);
}

CTAGS_INLINE void parseNumber(const int c, tokenInfo *const token, int *parsed,
							  parserResult *const result)
{
	TRACE_ENTER();

	if (*parsed == 0)
	{
		if (c == '-')
		{
			result->status = PARSER_NEEDS_MORE_INPUT;
			*parsed += 1;

			TRACE_LEAVE_WITH_RESULT(result);
			return;
		}
	}

	if (isdigit (c))
	{
		result->status = PARSER_NEEDS_MORE_INPUT;
		*parsed += 1;

		TRACE_LEAVE_WITH_RESULT(result);
		return;
	}
	else if (*parsed == 0)
	{
		result->status = PARSER_FAILED;

		TRACE_LEAVE_WITH_RESULT(result);
		return;
	}

	initToken (token, TOKEN_NUMBER);

	result->unusedChars = 1;
	result->status = PARSER_FINISHED;

	TRACE_LEAVE_WITH_RESULT(result);
}

CTAGS_INLINE void parseWordToken(const int c, tokenInfo *const token, const char *word,
								 const tokenType type, int *parsed,
								 parserResult *const result)
{
	TRACE_ENTER();

	if (c == word [*parsed])
	{
		*parsed += 1;

		if (word [*parsed] == '\0')
		{
			initToken (token, type);
			result->status = PARSER_FINISHED;

			TRACE_LEAVE_WITH_RESULT(result);
			return;
		}

		result->status = PARSER_NEEDS_MORE_INPUT;

		TRACE_LEAVE_WITH_RESULT(result);
		return;
	}

	result->status = PARSER_FAILED;

	TRACE_LEAVE_WITH_RESULT(result);
}

CTAGS_INLINE void parseComment(const int c, tokenInfo *const token, parserState *state,
							   parserResult *const result)
{
	TRACE_ENTER();

	if (state->comment.parsed < 2)
	{
		parseWordToken (c, token, "//", TOKEN_COMMENT_BLOCK, &state->comment.parsed,
						result);

		if (result->status == PARSER_FAILED)
		{
			parseWordToken (c, token, "/*", TOKEN_COMMENT_BLOCK, &state->comment.parsed,
							result);
			if (result->status == PARSER_FINISHED)
			{
				result->status = PARSER_NEEDS_MORE_INPUT;
				state->comment.isBlock = true;
			}
		}
		else if (result->status == PARSER_FINISHED)
		{
			result->status = PARSER_NEEDS_MORE_INPUT;
			state->comment.isBlock = false;
		}

		TRACE_LEAVE_WITH_RESULT(result);
		return;
	}

	state->comment.parsed += 1;

	if (c == EOF)
		result->status = PARSER_FINISHED;
	else if (state->comment.isBlock)
	{
		parseWordToken (c, token, "*/", TOKEN_COMMENT_BLOCK, &state->comment.blockParsed,
						result);

		if (result->status == PARSER_FAILED)
		{
			state->comment.blockParsed = c == '*' ? 1 : 0;
			result->status = PARSER_NEEDS_MORE_INPUT;
		}
	}
	else if (c == '\n')
	{
		result->status = PARSER_FINISHED;
		result->unusedChars = 1;
	}

	if (result->status == PARSER_FINISHED)
	{
		initToken (token, TOKEN_COMMENT_BLOCK);

		TRACE_LEAVE_WITH_RESULT(result);
		return;
	}

	result->status = PARSER_NEEDS_MORE_INPUT;

	TRACE_LEAVE_WITH_RESULT(result);
}

CTAGS_INLINE void parseString(const int c, tokenInfo *const token, const char quote, char *prev,
							  parserResult *const result)
{
	TRACE_ENTER();

	if (*prev == '\0')
	{
		if (c == quote)
		{
			*prev = c;
			result->status = PARSER_NEEDS_MORE_INPUT;
		}
		else
			result->status = PARSER_FAILED;

		TRACE_LEAVE_WITH_RESULT(result);
		return;
	}
	else if (c == EOF)
	{
		result->status = PARSER_FAILED;

		TRACE_LEAVE_WITH_RESULT(result);
		return;
	}

	if (c == '\\' && *prev == '\\')
	{
		*prev = '\1';
		result->status = PARSER_NEEDS_MORE_INPUT;

		TRACE_LEAVE_WITH_RESULT(result);
		return;
	}
	else if (c == quote && *prev != '\\')
	{
		result->status = PARSER_FINISHED;
		initToken (token, TOKEN_STRING);

		TRACE_LEAVE_WITH_RESULT(result);
		return;
	}
	else if (quote == '/' && c == '\n') // regex cannot contain new lines
	{
		result->status = PARSER_FAILED;

		TRACE_LEAVE_WITH_RESULT(result);
		return;
	}

	*prev = c;
	result->status = PARSER_NEEDS_MORE_INPUT;

	TRACE_LEAVE_WITH_RESULT(result);
}


/* A '/' right after an operand is a division operator, not the start of
 * a regex literal. Parsing "h / 2 }, // x" as a regex literal swallows
 * the closing bracket and everything after it. regexAllowed tracks this
 * for tokens read by tryInSequence(); blockState tracks it inside
 * blocks. */
static bool regexAllowed;

static bool isKeywordBeforeRegex (const char *word, size_t len)
{
	static const char *const keywords[] = {
		"await", "case", "delete", "do", "else", "in", "instanceof",
		"new", "of", "return", "throw", "typeof", "void", "yield",
	};

	for (size_t i = 0; i < ARRAY_SIZE (keywords); i++)
	{
		if (strlen (keywords[i]) == len && strncmp (keywords[i], word, len) == 0)
			return true;
	}
	return false;
}

static bool isRegexAllowedInBlock (const blockState *state)
{
	switch (state->lastChar)
	{
		case ')': case ']': case '"':
			return false;
	}

	if (isIdentChar (state->lastChar))
		return isKeywordBeforeRegex (state->word, state->wordLen);
	return true;
}

CTAGS_INLINE void parseBlock(const int c, tokenInfo *const token, tokenType const ttype,
							 const char start, const char end, blockState *state,
							 parserResult *const result)
{
	if (state->parsed == 0)
	{
		if (c != start)
		{
			result->status = PARSER_FAILED;
			return;
		}

		state->parsed = 1;
	}

	if (c == '{')
		state->curlyLevel += 1;
	else if (c == '}')
		state->curlyLevel -= 1;

	if (c == start)
		state->nestLevel += 1;
	else if (c == end)
		state->nestLevel -= 1;
	else if ((state->curlyLevel < 1 && c == ';') || c == EOF)
	{
		result->status = PARSER_FAILED;
		return;
	}

	if (state->nestLevel <= 0)
	{
		initToken (token, ttype);
		result->status = PARSER_FINISHED;

		return;
	}

	if (isIdentChar (c))
	{
		if (! isIdentChar (state->lastChar))
			state->wordLen = 0;
		if (state->wordLen < sizeof (state->word))
			state->word[state->wordLen] = c;
		state->wordLen++;
	}
	if (! whiteChar (c) && c != '\n')
		state->lastChar = c;

	//skip comments:
	tryParser ((Parser) parseComment, token, false);
	//skip strings, remembering each as an operand:
	if (isRegexAllowedInBlock (state)
		&& tryParser ((Parser) parseStringRegex, token, false))
		state->lastChar = '"';
	if (tryParser ((Parser) parseStringSQuote, token, false))
		state->lastChar = '"';
	if (tryParser ((Parser) parseStringDQuote, token, false))
		state->lastChar = '"';
	if (tryParser ((Parser) parseStringTemplate, token, false))
		state->lastChar = '"';

	result->status = PARSER_NEEDS_MORE_INPUT;
}


CTAGS_INLINE void parseIdentifierCommon(const int c, tokenInfo *const token, int *parsed,
										parserResult *const result, bool acceptFqName)
{
	if (isIdentChar (c) || (acceptFqName && c == '.'))
	{
		vStringPut (token->string, c);
		*parsed = *parsed + 1;
		result->status = PARSER_NEEDS_MORE_INPUT;

		return;
	}

	if (*parsed > 0)
	{
		initToken (token, TOKEN_IDENTIFIER);
		result->status = PARSER_FINISHED;
		result->unusedChars = 1;
		return;
	}

	result->status = PARSER_FAILED;
}

CTAGS_INLINE void parseIdentifier(const int c, tokenInfo *const token, int *parsed,
								  parserResult *const result)
{
	TRACE_ENTER();
	parseIdentifierCommon (c, token, parsed, result, false);
	TRACE_LEAVE_WITH_RESULT_AND_TOKEN(result, token);
}

CTAGS_INLINE void parseFQIdentifier(const int c, tokenInfo *const token, int *parsed,
									parserResult *const result)
{
	TRACE_ENTER();
	parseIdentifierCommon (c, token, parsed, result, true);
	TRACE_LEAVE_WITH_RESULT_AND_TOKEN(result, token);
}

PARSER_DEF (AsKeyword, parseWord, "as", num)
PARSER_DEF (AsyncKeyword, parseWord, "async", num)
PARSER_DEF (AwaitKeyword, parseWord, "await", num)
PARSER_DEF (ClassKeyword, parseWord, "class", num)
PARSER_DEF (ConstKeyword, parseWord, "const", num)
PARSER_DEF (ConstructorKeyword, parseWord, "constructor", num)
PARSER_DEF (EnumKeyword, parseWord, "enum", num)
PARSER_DEF (ExtendsKeyword, parseWord, "extends", num)
PARSER_DEF (ForKeyword, parseWord, "for", num)
PARSER_DEF (FunctionKeyword, parseWord, "function", num)
PARSER_DEF (InKeyword, parseWord, "in", num)
PARSER_DEF (InterfaceKeyword, parseWord, "interface", num)
PARSER_DEF (ImplementsKeyword, parseWord, "implements", num)
PARSER_DEF (LetKeyword, parseWord, "let", num)
PARSER_DEF (NamespaceKeyword, parseWord, "namespace", num)
PARSER_DEF (NewKeyword, parseWord, "new", num)
PARSER_DEF (OfKeyword, parseWord, "of", num)
PARSER_DEF (PrivateKeyword, parseWord, "private", num)
PARSER_DEF (ProtectedKeyword, parseWord, "protected", num)
PARSER_DEF (PublicKeyword, parseWord, "public", num)
PARSER_DEF (ReadonlyKeyword, parseWord, "readonly", num)
PARSER_DEF (StaticKeyword, parseWord, "static", num)
PARSER_DEF (ThisKeyword, parseWord, "this", num)
PARSER_DEF (TypeKeyword, parseWord, "type", num)
PARSER_DEF (TypeofKeyword, parseWord, "typeof", num)
PARSER_DEF (VarKeyword, parseWord, "var", num)
PARSER_DEF (WhileKeyword, parseWord, "while", num)

SINGLE_CHAR_PARSER_DEF (Colon, ':', TOKEN_COLON)
SINGLE_CHAR_PARSER_DEF (Period, '.', TOKEN_PERIOD)
SINGLE_CHAR_PARSER_DEF (OpenCurly, '{', TOKEN_OPEN_CURLY)
SINGLE_CHAR_PARSER_DEF (Star, '*', TOKEN_STAR)
SINGLE_CHAR_PARSER_DEF (At, '@', TOKEN_AT)
SINGLE_CHAR_PARSER_DEF (NewLine, '\n', TOKEN_NL)
SINGLE_CHAR_PARSER_DEF (Div, '/', TOKEN_DIV)

WORD_TOKEN_PARSER_DEF (Arrow, "=>", TOKEN_ARROW)

PARSER_DEF (StringSQuote, parseString, '\'', ch)
PARSER_DEF (StringDQuote, parseString, '"', ch)
PARSER_DEF (StringTemplate, parseString, '`', ch)
PARSER_DEF (StringRegex, parseString, '/', ch)

BLOCK_PARSER_DEF (Parens, '(', ')', TOKEN_PARENS)
BLOCK_PARSER_DEF (Squares, '[', ']', TOKEN_SQUARES)
BLOCK_PARSER_DEF (Generic, '<', '>', TOKEN_GENERIC)
BLOCK_PARSER_DEF (Curlies, '{', '}', TOKEN_CURLIES)

CTAGS_INLINE bool tryParser(Parser parser, tokenInfo *const token, bool skipWhite)
{
	TRACE_ENTER();

	parserState currentState;
	parserResult result;
	int c;

	result.status = PARSER_NEEDS_MORE_INPUT;
	result.unusedChars = 0;
	memset(&currentState, 0, sizeof (currentState));

	uwiPushMarker();

	c = uwiGetC ();
	if (skipWhite && whiteChar (c))
	{
		do
			c = uwiGetC ();
		while (whiteChar (c));
	}
	parser (c, token, &currentState, &result);

	while (result.status == PARSER_NEEDS_MORE_INPUT)
	{
		c = uwiGetC ();
		parser (c, token, &currentState, &result);
	}

	if (result.status == PARSER_FAILED)
		uwiPopMarker (-1, true);
	else if (result.unusedChars > 0)
		uwiPopMarker (result.unusedChars, true);
	else
		uwiDropMaker ();

	TRACE_LEAVE_TEXT("result: %d", result.status == PARSER_FINISHED);
	return result.status == PARSER_FINISHED;
}

static bool isOperand (const tokenInfo *const token)
{
	switch (token->type)
	{
		case TOKEN_IDENTIFIER:
			return ! isKeywordBeforeRegex (vStringValue (token->string),
										   vStringLength (token->string));
		case TOKEN_KEYWORD:
			return token->keyword == KEYWORD_this;
		case TOKEN_STRING:
		case TOKEN_NUMBER:
		case TOKEN_CLOSE_PAREN:
		case TOKEN_CLOSE_SQUARE:
		case TOKEN_PARENS:
		case TOKEN_SQUARES:
			return true;
		default:
			return false;
	}
}

static bool tryInSequence(tokenInfo *const token, bool skipUnparsed, Parser parser, ...)
{
	TRACE_ENTER();

	Parser currentParser = NULL;
	bool result = false;

	tryParser (parseWhiteChars, token, false);

	va_list args;
	va_start (args, parser);

	currentParser = parser;
	while (! result && currentParser)
	{
		if (currentParser == parseStringRegex && ! regexAllowed)
			currentParser = parseDiv;
		result = tryParser (currentParser, token, false);
		currentParser = va_arg (args, Parser);
	}

	va_end (args);

	if (result && ! isType (token, TOKEN_COMMENT_BLOCK) && ! isType (token, TOKEN_NL))
		regexAllowed = ! isOperand (token);

	if (skipUnparsed && ! result)
	{
		bool skippedNextWord = false;
		char word[sizeof ("instanceof")];
		size_t wordLen = 0;
		int c = uwiGetC ();

		while (c != EOF && isIdentChar(c))
		{
			if (wordLen < sizeof (word))
				word[wordLen] = c;
			wordLen++;
			c = uwiGetC ();
			skippedNextWord = true;
		}

		if (skippedNextWord)
			regexAllowed = isKeywordBeforeRegex (word, wordLen);
		else if (! whiteChar (c) && c != '\n')
			regexAllowed = (c != ')' && c != ']');

		if (c != EOF && skippedNextWord)
			uwiUngetC (c);

		TRACE_LEAVE_TEXT("(skipUnparsed) result: %d", c != EOF);
		return c != EOF;
	}

	TRACE_LEAVE_TEXT("result: %d", result);
	return result;
}

MULTI_CHAR_PARSER_DEF (DecoratorChars, "@\n", TOKEN_AT, TOKEN_NL)
static void parseDecorator (tokenInfo *const token)
{
	TRACE_ENTER();

	bool parsed = false;

	do
	{
		clearPoolToken (token);
		parsed = tryInSequence (token, false, parseDecoratorChars, parseComment,
								NULL);
	} while (parsed && token->type != TOKEN_PARENS);

	do
	{
		clearPoolToken (token);

		parsed = tryInSequence (token, false, parseNewLine, parseComment, parseIdentifier,
								NULL);
	} while (parsed && (token->type != TOKEN_IDENTIFIER
						|| tryParser ((Parser) parsePeriod, token, true)));

	//parse optional parens block
	tryParser ((Parser) parseParens, token, true);

	TRACE_LEAVE();
}

MULTI_CHAR_PARSER_DEF (InterfaceBodyChars, "}:;.,|&",
		TOKEN_CLOSE_CURLY, TOKEN_COLON,
		TOKEN_SEMICOLON, TOKEN_PERIOD, TOKEN_COMMA,
		TOKEN_PIPE, TOKEN_AMPERSAND)
static void parseInterfaceBody (const int scope, tokenInfo *const token)
{
	TRACE_ENTER();

	bool parsed;

	do
	{
		parsed = tryInSequence (token, true,
								parseComment,
								parseGeneric,
								parseStringSQuote,
								parseStringDQuote,
								parseStringTemplate,
								parseStringRegex,
								parseParens,
								parseSquares,
								parseOpenCurly,
								NULL);
	} while (parsed && ! isType (token, TOKEN_OPEN_CURLY));

	if (! parsed)
	{
		TRACE_LEAVE_IN_THE_MIDDLE();
		return;
	}

	tokenInfo *member = NULL;
	bool parsingType = false;
	int visibility = 0;

	do
	{
		clearPoolToken (token);

		parsed = tryInSequence (token, true,
								parseGeneric,
								parseComment,
								parseStringSQuote,
								parseStringDQuote,
								parseStringTemplate,
								parseStringRegex,
								parseParens,
								parseSquares,
								parseCurlies,
								parseNumber,
								parsePrivateKeyword,
								parseProtectedKeyword,
								parsePublicKeyword,
								parseReadonlyKeyword,
								parseStaticKeyword,
								parseArrow,
								parseTypeofKeyword,
								parseInterfaceBodyChars,
								parseIdentifier,
								NULL);

		if (parsed)
		{
			switch (token->type)
			{
				case TOKEN_KEYWORD:
					switch (token->keyword)
					{
						case KEYWORD_private:
						case KEYWORD_public:
						case KEYWORD_protected:
							if (member)
							{
								emitTag (member, TSTAG_PROPERTY);
								deleteToken (member);
								member = NULL;
							}
							visibility = token->keyword;
							parsingType = false;
							break;
						case KEYWORD_typeof:
							parsingType = true;
							break;
					}
					break;
				case TOKEN_COLON:
				case TOKEN_PERIOD:
				case TOKEN_PIPE:
				case TOKEN_AMPERSAND:
				case TOKEN_ARROW:
					parsingType = true;
					break;
				case TOKEN_IDENTIFIER:
					if (member)
					{
						emitTag (member, TSTAG_PROPERTY);
						deleteToken (member);
						member = NULL;
						visibility = 0;
					}

					if (!parsingType)
					{
						member = newToken ();
						copyToken (member, token, false);
						member->scope = scope;
						if (visibility)
							member->accessKeyword = visibility;
						else
							member->accessKeyword = KEYWORD_public;
					}
					parsingType = false;
					break;
				case TOKEN_PARENS:
					if (!parsingType && member)
					{
						emitTag (member, TSTAG_METHOD);
						deleteToken (member);
						member = NULL;
						visibility = 0;
					}
				case TOKEN_SQUARES:
				case TOKEN_CURLIES:
				case TOKEN_GENERIC:
				case TOKEN_SEMICOLON:
				case TOKEN_COMMA:
				case TOKEN_STRING:
				case TOKEN_NUMBER:
					parsingType = false;
					break;
				default:
					break;
			}
		}
	} while (parsed && ! isType (token, TOKEN_CLOSE_CURLY));

	if (member)
	{
		emitTag (member, TSTAG_PROPERTY);
		deleteToken (member);
	}

	TRACE_LEAVE();
}

static void parseInterface (const int scope, tokenInfo *const token)
{
	TRACE_ENTER();

	bool parsed;

	do
	{
		clearPoolToken (token);
		parsed = tryInSequence (token, false,
								parseNewLine,
								parseComment,
								parseIdentifier,
								NULL);
	} while (parsed && token->type != TOKEN_IDENTIFIER);

	if (! parsed)
	{
		TRACE_LEAVE_IN_THE_MIDDLE();
		return;
	}

	token->scope = scope;

	const int nscope = emitTag (token, TSTAG_INTERFACE);

	parseInterfaceBody (nscope, token);

	TRACE_LEAVE();
}

MULTI_CHAR_PARSER_DEF (TypeChars, ":;,=|&",
		TOKEN_COLON, TOKEN_SEMICOLON, TOKEN_COMMA,
		TOKEN_EQUAL_SIGN, TOKEN_PIPE, TOKEN_AMPERSAND)
static void parseType (const int scope, tokenInfo *const token)
{
	TRACE_ENTER();

	bool parsed;
	bool parsingType = false;
	bool shouldEnd = false;

	do
	{
		clearPoolToken (token);
		parsed = tryInSequence (token, false,
								parseComment,
								parseGeneric,
								parseStringSQuote,
								parseStringDQuote,
								parseStringTemplate,
								parseStringRegex,
								parseParens,
								parseSquares,
								parseCurlies,
								parseArrow,
								parseNumber,
								parseTypeofKeyword,
								parseTypeChars,
								parseIdentifier,
								NULL);
		if (parsed)
		{
			switch (token->type)
			{
				case TOKEN_KEYWORD:
					switch (token->keyword)
					{
						case KEYWORD_typeof:
							shouldEnd = true;
							parsingType = true;
							break;
						default:
							break;
					}
					break;
				case TOKEN_COLON:
				case TOKEN_GENERIC:
				case TOKEN_STRING:
				case TOKEN_PARENS:
				case TOKEN_SQUARES:
				case TOKEN_CURLIES:
				case TOKEN_NUMBER:
					shouldEnd = true;
					parsingType = false;
					break;
				case TOKEN_EQUAL_SIGN:
				case TOKEN_PIPE:
				case TOKEN_AMPERSAND:
				case TOKEN_ARROW:
					parsingType = true;
					break;
				case TOKEN_IDENTIFIER:
					if (! parsingType && ! shouldEnd)
					{
						token->scope = scope;
						emitTag (token, TSTAG_ALIAS);
					}
					else if (! parsingType && shouldEnd)
					{
						for (int i = vStringLength(token->string); i >= 0; i--)
							uwiUngetC (vStringChar(token->string, i));

						parsed = false;
					}
					parsingType = false;
					break;
				default:
					break;
			}
		}
	} while (parsed && ! isType (token, TOKEN_COMMA)
			 && ! isType (token, TOKEN_SEMICOLON));

	clearPoolToken(token);

	TRACE_LEAVE();
}

MULTI_CHAR_PARSER_DEF (EnumBodyChars, "},=|&.",
		TOKEN_CLOSE_CURLY, TOKEN_COMMA, TOKEN_EQUAL_SIGN,
		TOKEN_PIPE, TOKEN_AMPERSAND, TOKEN_PERIOD)
static void parseEnumBody (const int scope, tokenInfo *const token)
{
	TRACE_ENTER();

	bool parsed;

	do
	{
		parsed = tryInSequence (token, true,
								parseGeneric,
								parseComment,
								parseStringSQuote,
								parseStringDQuote,
								parseStringTemplate,
								parseStringRegex,
								parseParens,
								parseSquares,
								parseOpenCurly,
								NULL);
	} while (parsed && token->type != TOKEN_OPEN_CURLY);

	if (! parsed)
	{
		TRACE_LEAVE_IN_THE_MIDDLE();
		return;
	}

	tokenInfo *member = NULL;
	bool parsingValue = false;
	do
	{
		clearPoolToken (token);
		parsed = tryInSequence (token, true,
								parseGeneric,
								parseComment,
								parseStringSQuote,
								parseStringDQuote,
								parseStringTemplate,
								parseStringRegex,
								parseParens,
								parseSquares,
								parseCurlies,
								parseNumber,
								parseEnumBodyChars,
								parseNewKeyword,
								parseIdentifier,
								NULL);

		if (parsed)
		{
			switch (token->type)
			{
				case TOKEN_KEYWORD:
					switch (token->keyword)
					{
						case KEYWORD_new:
							parsingValue = true;
							break;
					}
					break;
				case TOKEN_EQUAL_SIGN:
				case TOKEN_PIPE:
				case TOKEN_AMPERSAND:
				case TOKEN_PERIOD:
					parsingValue = true;
					break;
				case TOKEN_COMMA:
				case TOKEN_SEMICOLON:
				case TOKEN_STRING:
				case TOKEN_PARENS:
				case TOKEN_SQUARES:
				case TOKEN_CURLIES:
				case TOKEN_NUMBER:
					parsingValue = false;
					break;
				case TOKEN_IDENTIFIER:
					if (!parsingValue)
					{
						member = newToken ();
						copyToken (member, token, false);
						member->scope = scope;
						emitTag (member, TSTAG_ENUMERATOR);
						deleteToken (member);
						member = NULL;
					}
					parsingValue = false;
					break;
				default:
					break;
			}
		}
	} while (parsed && ! isType (token, TOKEN_CLOSE_CURLY));

	if (member)
		deleteToken (member);

	TRACE_LEAVE();
}

static void parseEnum (const int scope, tokenInfo *const token)
{
	TRACE_ENTER();

	bool parsed;

	do
	{
		clearPoolToken (token);
		parsed = tryInSequence (token, false,
								parseComment,
								parseIdentifier,
								NULL);
	} while (parsed && token->type != TOKEN_IDENTIFIER);

	if (! parsed)
	{
		TRACE_LEAVE_IN_THE_MIDDLE();
		return;
	}

	token->scope = scope;
	const int nscope = emitTag (token, TSTAG_ENUM);

	parseEnumBody (nscope, token);

	TRACE_LEAVE();
}

MULTI_CHAR_PARSER_DEF (VariableChars, "|&=?[]{}()\n:;,.-+/^<>*!",
		TOKEN_PIPE, TOKEN_AMPERSAND, TOKEN_EQUAL_SIGN, TOKEN_QUESTION_MARK,
		TOKEN_OPEN_SQUARE, TOKEN_CLOSE_SQUARE, TOKEN_OPEN_CURLY, TOKEN_CLOSE_CURLY,
		TOKEN_OPEN_PAREN, TOKEN_CLOSE_PAREN, TOKEN_NL, TOKEN_COLON, TOKEN_SEMICOLON,
		TOKEN_COMMA, TOKEN_PERIOD, TOKEN_MINUS, TOKEN_PLUS,
		TOKEN_DIV, TOKEN_POWER, TOKEN_LOWER, TOKEN_GREATER, TOKEN_STAR, TOKEN_BANG)
static void parseVariable (bool constVar, bool localVar, const int scope, tokenInfo *const token)
{
	TRACE_ENTER();

	tokenInfo *member = NULL;
	bool parsed = false;
	bool parsingType = false;
	bool expectingVariable = false;
	bool mayBeFun = false;
	bool isFunction = false;
	int nestLevel = 0, parenLevel = 0;
	tsKind varKind = constVar ? TSTAG_CONSTANT : (localVar
												  ? TSTAG_LOCAL
												  : TSTAG_VARIABLE);

	do
	{
		clearPoolToken (token);
		parsed = tryInSequence (token, false,
								parseGeneric,
								parseComment,
								parseStringRegex,
								parseStringSQuote,
								parseStringDQuote,
								parseStringTemplate,
								parseNumber,
								parseArrow,
								parseAsKeyword,
								parseAwaitKeyword,
								parseForKeyword,
								parseFunctionKeyword,
								parseWhileKeyword,
								parseThisKeyword,
								parseEnumKeyword,
								parseOfKeyword,
								parseInKeyword,
								parseNewKeyword,
								parseTypeofKeyword,
								parseVariableChars,
								parseIdentifier,
								NULL);

		if (parsed)
		{
			switch (token->type)
			{
				case TOKEN_OPEN_SQUARE:
				case TOKEN_OPEN_CURLY:
					nestLevel += 1;
					break;
				case TOKEN_OPEN_PAREN:
					parenLevel += 1;
					nestLevel += 1;
					if (mayBeFun)
						isFunction = true;
					break;
				case TOKEN_CLOSE_SQUARE:
					nestLevel -= 1;
					break;
				case TOKEN_CLOSE_PAREN:
					parenLevel -= 1;
					nestLevel -= 1;
					break;
				case TOKEN_CLOSE_CURLY:
					nestLevel -= 1;
					if (nestLevel <= 0)
						isFunction = false;
					break;
				case TOKEN_COMMA:
					expectingVariable = true;
				case TOKEN_SEMICOLON:
				case TOKEN_NUMBER:
				case TOKEN_STRING:
					if (nestLevel <= 0)
					{
						parsingType = false;
						nestLevel = 0;
					}
					break;
				case TOKEN_BANG:
				case TOKEN_STAR:
				case TOKEN_MINUS:
				case TOKEN_PLUS:
				case TOKEN_DIV:
				case TOKEN_POWER:
				case TOKEN_GREATER:
				case TOKEN_LOWER:
				case TOKEN_PERIOD:
				case TOKEN_PIPE:
				case TOKEN_AMPERSAND:
				case TOKEN_COLON:
				case TOKEN_EQUAL_SIGN:
					parsingType = true;
					break;
				case TOKEN_ARROW:
					isFunction = true;
					break;
				case TOKEN_IDENTIFIER:
					if (parenLevel <= 0 && ! isFunction && ! parsingType)
					{
						member = newToken ();
						copyToken (member, token, false);
						member->scope = scope;
						emitTag (member, varKind);
						deleteToken (member);
					}
					expectingVariable = false;
					parsingType = false;
					break;
				case TOKEN_KEYWORD:
					switch (token->keyword)
					{
						case KEYWORD_enum:
							parseEnum (scope, token);
							break;
						case KEYWORD_as:
						case KEYWORD_of:
						case KEYWORD_in:
						case KEYWORD_await:
						case KEYWORD_new:
						case KEYWORD_typeof:
							parsingType = true;
							break;
					}
					break;
				default:
					if (nestLevel <= 0)
						parsingType = false;
					if (token->type != TOKEN_NL)
						expectingVariable = false;
					break;
			}

			if (isType (token, TOKEN_EQUAL_SIGN)
				|| isKeyword (token, KEYWORD_function))
				mayBeFun = true;
			else if (! isType(token, TOKEN_COMMENT_BLOCK) && nestLevel <= 0)
				mayBeFun = false;
		}
	} while (parsed &&
			! ((token->type == TOKEN_SEMICOLON
					|| (token->type == TOKEN_CLOSE_PAREN && ! isFunction)
					|| (token->type == TOKEN_NL && ! expectingVariable))
				&& ! parsingType && nestLevel <= 0));

	clearPoolToken (token);

	TRACE_LEAVE();
}

MULTI_CHAR_PARSER_DEF (FunctionArgsChars, "\n(", TOKEN_NL, TOKEN_OPEN_PAREN)
MULTI_CHAR_PARSER_DEF (FunctionArgsAfterParenChars, "|&=?[]{})\n:,.@",
		TOKEN_PIPE, TOKEN_AMPERSAND, TOKEN_EQUAL_SIGN, TOKEN_QUESTION_MARK,
		TOKEN_OPEN_SQUARE, TOKEN_CLOSE_SQUARE, TOKEN_OPEN_CURLY, TOKEN_CLOSE_CURLY,
		TOKEN_CLOSE_PAREN, TOKEN_NL, TOKEN_COLON, TOKEN_COMMA, TOKEN_PERIOD, TOKEN_AT)
static void parseFunctionArgs (const int scope, tokenInfo *const token)
{
	TRACE_ENTER();

	bool parsed = false;
	bool parsingType = false;
	int nestLevel = 0;
	tokenInfo *member = NULL;

	do
	{
		clearPoolToken (token);
		parsed = tryInSequence (token, false,
								parseGeneric,
								parseComment,
								parseFunctionArgsChars,
								NULL);
	} while (parsed && token->type != TOKEN_OPEN_PAREN);

	if (! parsed)
	{
		TRACE_LEAVE_IN_THE_MIDDLE();
		return;
	}

	do
	{
		clearPoolToken (token);
		parsed = tryInSequence (token, false,
								parseGeneric,
								parseComment,
								parseStringSQuote,
								parseStringDQuote,
								parseStringTemplate,
								parseStringRegex,
								parseParens,
								parseNumber,
								parseFunctionArgsAfterParenChars,
								parseArrow,
								parseIdentifier,
								NULL);

		if (parsed)
		{
			switch (token->type)
			{
				case TOKEN_AT:
					uwiUngetC ('@');
					parseDecorator (token);
					break;
				case TOKEN_OPEN_SQUARE:
				case TOKEN_OPEN_CURLY:
					if (parsingType)
						nestLevel += 1;
					break;
				case TOKEN_CLOSE_SQUARE:
				case TOKEN_CLOSE_CURLY:
					if (parsingType)
						nestLevel -= 1;
					break;
				case TOKEN_COMMA:
					if (nestLevel <= 0)
					{
						parsingType = false;
						nestLevel = 0;
					}
					break;
				case TOKEN_COLON:
				case TOKEN_EQUAL_SIGN:
					parsingType = true;
					break;
				case TOKEN_IDENTIFIER:
					if (! parsingType)
					{
						member = newToken ();
						copyToken (member, token, false);
						member->scope = scope;
						emitTag (member, TSTAG_PARAMETER);
						deleteToken (member);
					}
					break;
				default:
					break;
			}
		}
	} while (parsed && token->type != TOKEN_CLOSE_PAREN);

	TRACE_LEAVE();
}

MULTI_CHAR_PARSER_DEF (FunctionBodyChars, "{}", TOKEN_OPEN_CURLY, TOKEN_CLOSE_CURLY)
static void parseFunctionBody (const int scope, tokenInfo *const token)
{
	TRACE_ENTER();

	bool parsed = false;
	int nestLevel = 1;

	do
	{
		clearPoolToken (token);

		parsed = tryInSequence (token, true,
								parseOpenCurly,
								parseComment,
								parseStringSQuote,
								parseStringDQuote,
								parseStringTemplate,
								parseStringRegex,
								parseGeneric,
								NULL);

	} while (parsed && ! isType (token, TOKEN_OPEN_CURLY));

	if (! parsed)
	{
		TRACE_LEAVE_IN_THE_MIDDLE();
		return;
	}

	do
	{
		clearPoolToken (token);

		parsed = tryInSequence (token, true,
								parseFunctionBodyChars,
								parseComment,
								parseStringSQuote,
								parseStringDQuote,
								parseStringTemplate,
								parseStringRegex,
								parseVarKeyword,
								parseLetKeyword,
								parseConstKeyword,
								NULL);

		if (parsed)
		{
			switch (token->type)
			{
				case TOKEN_OPEN_CURLY:
					nestLevel += 1;
					break;
				case TOKEN_CLOSE_CURLY:
					nestLevel -= 1;
					break;
				case TOKEN_KEYWORD:
					switch (token->keyword)
					{
						case KEYWORD_var:
						case KEYWORD_let:
							parseVariable (false, true, scope, token);
							break;
						case KEYWORD_const:
							parseVariable (true, true, scope, token);
							break;
					}
					break;
				default:
					break;
			}
		}
	} while (parsed && ! (isType (token, TOKEN_CLOSE_CURLY)
						  && nestLevel <= 0));

	clearPoolToken (token);

	TRACE_LEAVE();
}

static void parseFunction (const int scope, tokenInfo *const token)
{
	TRACE_ENTER();

	bool isGenerator = false;
	bool parsed;

	do
	{
		clearPoolToken (token);
		parsed = tryInSequence (token, false,
								parseComment,
								parseStar,
								parseIdentifier,
								NULL);

		if (parsed && isType (token, TOKEN_STAR))
			isGenerator = true;
	} while (parsed && token->type != TOKEN_IDENTIFIER);

	if (! parsed)
	{
		TRACE_LEAVE_IN_THE_MIDDLE();
		return;
	}

	token->scope = scope;

	const int nscope = emitTag (token,
								isGenerator ? TSTAG_GENERATOR : TSTAG_FUNCTION);

	parseFunctionArgs (nscope, token);
	parseFunctionBody (nscope, token);

	TRACE_LEAVE();
}

MULTI_CHAR_PARSER_DEF (PropertyTypeChars, "\n;|&,)",
		TOKEN_NL, TOKEN_SEMICOLON, TOKEN_PIPE, TOKEN_AMPERSAND,
		TOKEN_COMMA, TOKEN_CLOSE_PAREN)
static void parsePropertyType (tokenInfo *const token)
{
	TRACE_ENTER();

	bool parsed = tryParser ((Parser) parseColon, token, true);
	bool parsedIdentifier = false;
	bool parseReturnValue = false;

	if (! parsed)
	{
		TRACE_LEAVE_IN_THE_STAGE(0);
		return;
	}

	do
	{
		clearPoolToken (token);

		if (parsedIdentifier)
		{
			parsed = tryInSequence (token, false,
									parsePropertyTypeChars,
									parseArrow,
									parseGeneric,
									parseParens,
									parseComment,
									parseStringSQuote,
									parseStringDQuote,
									parseStringTemplate,
									parseStringRegex,
									parseSquares,
									parseCurlies,
									NULL);

			if (isType (token, TOKEN_PIPE) || isType (token, TOKEN_AMPERSAND))
				parsedIdentifier = false;
		}
		else
		{
			parsed = tryInSequence (token, false,
									parsePropertyTypeChars,
									parseArrow,
									parseGeneric,
									parseParens,
									parseComment,
									parseStringSQuote,
									parseStringDQuote,
									parseStringTemplate,
									parseStringRegex,
									parseSquares,
									parseCurlies,
									parseIdentifier,
									NULL);

			if (isType (token, TOKEN_IDENTIFIER))
				parsedIdentifier = true;
		}


		if (isType (token, TOKEN_ARROW))
			parseReturnValue = true;
	} while (parsed
			&& ! isType (token, TOKEN_CLOSE_PAREN)
			&& ! isType (token, TOKEN_SEMICOLON)
			&& ! isType (token, TOKEN_COMMA)
			&& ! (parseReturnValue && (
					isType (token, TOKEN_PARENS)
					|| isType (token, TOKEN_CURLIES)
					|| isType (token, TOKEN_SQUARES))));

	if (! parsed)
	{
		TRACE_LEAVE_IN_THE_STAGE(1);
		return;
	}

	if (isType (token, TOKEN_CLOSE_PAREN))
		uwiUngetC (')');

	clearPoolToken (token);

	TRACE_LEAVE();
}

MULTI_CHAR_PARSER_DEF (ConstructorParamsChars, "\n(", TOKEN_NL, TOKEN_OPEN_PAREN)
MULTI_CHAR_PARSER_DEF (ConstructorParamsAfterParenChars, "\n:,)@",
		TOKEN_NL, TOKEN_COLON, TOKEN_COMMA, TOKEN_CLOSE_PAREN, TOKEN_AT)
static void parseConstructorParams (const int classScope, const int constrScope,
									tokenInfo *const token)
{
	TRACE_ENTER();

	bool parsed = false;

	do
	{
		clearPoolToken (token);

		parsed = tryInSequence (token, false,
								parseConstructorParamsChars,
								parseComment,
								NULL);
	} while (parsed && ! isType (token, TOKEN_OPEN_PAREN));

	if (! parsed)
	{
		TRACE_LEAVE();
		return;
	}

	tokenInfo *member = NULL;
	int visibility = 0;

	do
	{
		clearPoolToken (token);

		parsed = tryInSequence (token, false,
								parseConstructorParamsAfterParenChars,
								parseComment,
								parsePrivateKeyword,
								parseProtectedKeyword,
								parsePublicKeyword,
								parseReadonlyKeyword,
								parseStaticKeyword,
								parseIdentifier,
								NULL);

		if (parsed)
		{
			switch (token->type)
			{
				case TOKEN_AT:
					uwiUngetC ('@');
					parseDecorator (token);
					break;
				case TOKEN_KEYWORD:
					switch (token->keyword)
					{
						case KEYWORD_private:
						case KEYWORD_public:
						case KEYWORD_protected:
							visibility = token->keyword;
							break;
					}
					break;
				case TOKEN_COLON:
					uwiUngetC (':');
					parsePropertyType (token);
					break;
				case TOKEN_IDENTIFIER:
					member = newToken ();
					copyToken (member, token, false);
					if (visibility)
					{
						member->accessKeyword = visibility;
						member->scope = classScope;
						emitTag (member, TSTAG_PROPERTY);
					}
					else
					{
						member->scope = constrScope;
						emitTag (member, TSTAG_PARAMETER);
					}
					deleteToken (member);
					member = NULL;
					visibility = 0;
					break;
				default:
					break;
			}
		}
	} while (parsed && ! isType (token, TOKEN_CLOSE_PAREN));

	TRACE_LEAVE();
}

MULTI_CHAR_PARSER_DEF (ClassBodyChars, "\n,{", TOKEN_NL, TOKEN_COMMA, TOKEN_OPEN_CURLY)
MULTI_CHAR_PARSER_DEF (ClassBodyAfterCurlyChars, "\n}*@(?!:;=-+/^<>.,|&",
		TOKEN_NL, TOKEN_CLOSE_CURLY, TOKEN_STAR, TOKEN_AT, TOKEN_OPEN_PAREN,
		TOKEN_QUESTION_MARK, TOKEN_BANG, TOKEN_COLON, TOKEN_SEMICOLON, TOKEN_EQUAL_SIGN,
		TOKEN_MINUS, TOKEN_PLUS, TOKEN_DIV, TOKEN_POWER,
		TOKEN_LOWER, TOKEN_GREATER, TOKEN_PERIOD, TOKEN_COMMA,
		TOKEN_PIPE, TOKEN_AMPERSAND)
static void parseClassBody (const int scope, tokenInfo *const token)
{
	TRACE_ENTER();

	bool parsed = false;
	vString *inheritance = NULL;

	//parse until {
	do
	{
		clearPoolToken (token);

		parsed = tryInSequence (token, false,
								parseClassBodyChars,
								parseGeneric,
								parseComment,
								parseExtendsKeyword,
								parseImplementsKeyword,
								parseIdentifier,
								NULL);

		if (token->type == TOKEN_KEYWORD
			&& (token->keyword == KEYWORD_extends
				|| token->keyword == KEYWORD_implements)
			&& inheritance == NULL)
			inheritance = vStringNew ();
		else if (inheritance && token->type == TOKEN_IDENTIFIER)
			vStringJoin (inheritance, ',', token->string);
	} while (parsed && token->type != TOKEN_OPEN_CURLY);

	if (! parsed)
	{
		vStringDelete (inheritance); /* NULL is acceptable. */
		TRACE_LEAVE_IN_THE_MIDDLE();
		return;
	}

	if (inheritance)
	{
		tagEntryInfo *klass = getEntryInCorkQueue (scope);
		if (klass)
		{
			klass->extensionFields.inheritance = vStringDeleteUnwrap (inheritance);
			inheritance = NULL;
		}
		vStringDelete (inheritance);
	}

	tokenInfo *member = NULL;
	bool newlineAfterMember = false;
	bool isGenerator = false;
	bool parsingValue = false;
	int visibility = 0;
	bool isStatic = false;

	do
	{
		clearPoolToken (token);

		parsed = tryInSequence (token, false,
								parseComment,
								parseStringSQuote,
								parseStringDQuote,
								parseStringTemplate,
								parseStringRegex,
								parseAsyncKeyword,
								parseConstructorKeyword,
								parseNewKeyword,
								parsePrivateKeyword,
								parseProtectedKeyword,
								parsePublicKeyword,
								parseReadonlyKeyword,
								parseStaticKeyword,
								parseNumber,
								parseGeneric,
								parseTypeofKeyword,
								parseClassBodyAfterCurlyChars,
								parseSquares,
								parseCurlies,
								parseIdentifier,
								NULL);

		if (parsed)
		{
			switch (token->type)
			{
				case TOKEN_AT:
					uwiUngetC ('@');
					parseDecorator (token);
					break;
				case TOKEN_KEYWORD:
					switch (token->keyword)
					{
						case KEYWORD_constructor:
							if (member)
							{
								emitTag (member, TSTAG_PROPERTY);
								deleteToken (member);
								member = NULL;
								isGenerator = false;
							}
							member = newToken ();
							copyToken (member, token, false);
							member->scope = scope;

							if (visibility)
								member->accessKeyword = visibility;
							else
								member->accessKeyword = KEYWORD_public;

							const int nscope = emitTag (member, TSTAG_METHOD);
							deleteToken (member);
							member = NULL;
							visibility = 0;

							parseConstructorParams (scope, nscope, token);

							parseFunctionBody (nscope, token);
							parsingValue = false;
							break;
						case KEYWORD_private:
						case KEYWORD_public:
						case KEYWORD_protected:
							if (member)
							{
								emitTag (member, TSTAG_PROPERTY);
								deleteToken (member);
								member = NULL;
							}
							visibility = token->keyword;
							parsingValue = false;
							break;
						case KEYWORD_static:
							if (member)
							{
								emitTag (member, TSTAG_PROPERTY);
								deleteToken (member);
								member = NULL;
							}
							isStatic = true;
							parsingValue = false;
							break;
						case KEYWORD_new:
						case KEYWORD_typeof:
							parsingValue = true;
							break;
					}
					isGenerator = false;
					break;
				case TOKEN_EQUAL_SIGN:
					if (member)
					{
						emitTag (member, TSTAG_PROPERTY);
						deleteToken (member);
						member = NULL;
						isGenerator = false;
					}
					parsingValue = true;
					break;
				case TOKEN_BANG:
				case TOKEN_QUESTION_MARK:
					break;		/* Just consuming the token */
				case TOKEN_COLON:
					uwiUngetC (':');
					parsePropertyType (token);
				case TOKEN_SEMICOLON:
					if (member)
					{
						emitTag (member, TSTAG_PROPERTY);
						deleteToken (member);
						member = NULL;
						isGenerator = false;
						visibility = 0;
						isStatic = false;
					}
					parsingValue = false;
					break;
				case TOKEN_STAR:
					if (!parsingValue)
					{
						isGenerator = true;
						break;
					}
					/* FALLTHROUGH */
				case TOKEN_MINUS:
				case TOKEN_PLUS:
				case TOKEN_DIV:
				case TOKEN_POWER:
				case TOKEN_GREATER:
				case TOKEN_LOWER:
				case TOKEN_PERIOD:
				case TOKEN_PIPE:
				case TOKEN_AMPERSAND:
					parsingValue = true;
					break;
				case TOKEN_STRING:
				case TOKEN_COMMA:
				case TOKEN_NUMBER:
				case TOKEN_SQUARES:
				case TOKEN_CURLIES:
					parsingValue = false;
					break;
				case TOKEN_OPEN_PAREN:
					uwiUngetC ('(');
					if (! member) {
						parsed = tryParser (parseParens, token, false);
						break;
					}

					const int nscope = emitTag (member,
												isGenerator
												? TSTAG_GENERATOR
												: TSTAG_METHOD);

					deleteToken (member);
					member = NULL;

					parseFunctionArgs (nscope, token);
					parseFunctionBody (nscope, token);

					isGenerator = false;
					visibility = 0;
					isStatic = false;
					parsingValue = false;
					break;
				case TOKEN_IDENTIFIER:
					if (parsingValue)
						isGenerator = false;
					else {
						if (member)
						{
							if (newlineAfterMember)
								emitTag (member, TSTAG_PROPERTY);
							deleteToken (member);
						}
						newlineAfterMember = false;
						member = newToken ();
						copyToken (member, token, false);
						member->scope = scope;
						member->isStatic = isStatic;
						if (visibility)
							member->accessKeyword = visibility;
						else
							member->accessKeyword = KEYWORD_public;
					}

					parsingValue = false;
					break;
				case TOKEN_NL:
					/* A method's opening parenthesis can follow on the next line. */
					newlineAfterMember = (member != NULL);
					/* FALLTHROUGH */
				default:
					isGenerator = false;
					visibility = 0;
					isStatic = false;
					break;
			}
		}
	} while (parsed && token->type != TOKEN_CLOSE_CURLY);

	if (parsed && member)
	{
		emitTag (member, TSTAG_PROPERTY);
		deleteToken (member);
	}
	else if (member)
		deleteToken (member);

	TRACE_LEAVE();
}

static void parseClass (const int scope, tokenInfo *const token)
{
	TRACE_ENTER();

	bool parsed = false;

	do
	{
		clearPoolToken (token);

		parsed = tryInSequence (token, false,
								parseNewLine,
								parseComment,
								parseIdentifier,
								NULL);
	} while (parsed && token->type != TOKEN_IDENTIFIER);

	if (! parsed)
	{
		TRACE_LEAVE_IN_THE_MIDDLE();
		return;
	}

	token->scope = scope;
	const int nscope = emitTag (token, TSTAG_CLASS);

	parseClassBody (nscope, token);

	TRACE_LEAVE();
}

MULTI_CHAR_PARSER_DEF (NamespaceBodyChars, "\n{", TOKEN_NL, TOKEN_OPEN_CURLY)
MULTI_CHAR_PARSER_DEF (NamespaceBodyAfterCurlyChars, "@{}()[]",
		TOKEN_AT, TOKEN_OPEN_CURLY, TOKEN_CLOSE_CURLY, TOKEN_OPEN_PAREN,
		TOKEN_CLOSE_PAREN, TOKEN_OPEN_SQUARE, TOKEN_CLOSE_SQUARE)
static void parseNamespaceBody (const int scope, tokenInfo *const token)
{
	TRACE_ENTER();

	bool parsed = false;

	//parse until {
	do
	{
		parsed = tryInSequence (token, false,
								parseNamespaceBodyChars,
								parseComment,
								NULL);
	} while (parsed && token->type != TOKEN_OPEN_CURLY);

	if (! parsed)
	{
		TRACE_LEAVE_IN_THE_MIDDLE();
		return;
	}

	int parenLvl = 0;
	int squareLvl = 0;
	int curlyLvl = 1;

	do
	{
		clearPoolToken (token);

		parsed = tryInSequence (token, true,
								parseComment,
								parseGeneric,
								parseStringSQuote,
								parseStringDQuote,
								parseStringTemplate,
								parseStringRegex,
								parseInterfaceKeyword,
								parseTypeKeyword,
								parseEnumKeyword,
								parseFunctionKeyword,
								parseClassKeyword,
								parseVarKeyword,
								parseLetKeyword,
								parseConstKeyword,
								parseNamespaceBodyAfterCurlyChars,
								NULL);

		switch (token->type)
		{
			case TOKEN_KEYWORD:
				switch (token->keyword)
				{
					case KEYWORD_interface:
						parseInterface (scope, token);
						break;
					case KEYWORD_type:
						parseType (scope, token);
						break;
					case KEYWORD_enum:
						parseEnum (scope, token);
						break;
					case KEYWORD_function:
						parseFunction (scope, token);
						break;
					case KEYWORD_class:
						parseClass (scope, token);
						break;
					case KEYWORD_var:
					case KEYWORD_let:
						parseVariable (false, false, scope, token);
						break;
					case KEYWORD_const:
						parseVariable (true, false, scope, token);
						break;
				}
				break;
			case TOKEN_AT:
				uwiUngetC ('@');
				parseDecorator (token);
				break;
			case TOKEN_OPEN_CURLY:
				curlyLvl += 1;
				break;
			case TOKEN_OPEN_SQUARE:
				squareLvl += 1;
				break;
			case TOKEN_OPEN_PAREN:
				parenLvl += 1;
				break;
			case TOKEN_CLOSE_CURLY:
				curlyLvl -= 1;
				break;
			case TOKEN_CLOSE_SQUARE:
				squareLvl -= 1;
				break;
			case TOKEN_CLOSE_PAREN:
				parenLvl -= 1;
				break;
			default:
				break;
		}
	} while (parsed
			 && ! (isType (token, TOKEN_CLOSE_CURLY)
				   && parenLvl <= 0 && squareLvl <= 0 && curlyLvl <= 0));

	TRACE_LEAVE();
}

static void parseNamespace (tokenInfo *const token)
{
	TRACE_ENTER();

	bool parsed = false;

	do
	{
		clearPoolToken (token);

		parsed = tryInSequence (token, false,
								parseNewLine,
								parseComment,
								parseFQIdentifier,
								NULL);
	} while (parsed && token->type != TOKEN_IDENTIFIER);

	if (! parsed)
	{
		TRACE_LEAVE_IN_THE_MIDDLE();
		return;
	}

	const int scope = emitTag (token, TSTAG_NAMESPACE);

	parseNamespaceBody (scope, token);

	TRACE_LEAVE();
}

static void parseTsFile (tokenInfo *const token)
{
	bool parsed;

	TRACE_ENTER();

	do
	{
		clearPoolToken (token);

		parsed = tryInSequence (token, true,
								parseComment,
								parseGeneric,
								parseStringSQuote,
								parseStringDQuote,
								parseStringTemplate,
								parseStringRegex,
								parseInterfaceKeyword,
								parseTypeKeyword,
								parseEnumKeyword,
								parseFunctionKeyword,
								parseClassKeyword,
								parseNamespaceKeyword,
								parseVarKeyword,
								parseLetKeyword,
								parseConstKeyword,
								parseAt,
								NULL);

		switch (token->type)
		{
			case TOKEN_KEYWORD:
				switch (token->keyword)
				{
					case KEYWORD_interface:
						parseInterface (CORK_NIL, token);
						break;
					case KEYWORD_type:
						parseType (CORK_NIL, token);
						break;
					case KEYWORD_enum:
						parseEnum (CORK_NIL, token);
						break;
					case KEYWORD_function:
						parseFunction (CORK_NIL, token);
						break;
					case KEYWORD_class:
						parseClass (CORK_NIL, token);
						break;
					case KEYWORD_namespace:
						parseNamespace (token);
						break;
					case KEYWORD_var:
					case KEYWORD_let:
						parseVariable (false, false, CORK_NIL, token);
						break;
					case KEYWORD_const:
						parseVariable (true, false, CORK_NIL, token);
						break;
				}
				break;
			case TOKEN_AT:
				uwiUngetC ('@');
				parseDecorator (token);
				break;
			default:
				break;
		}
	} while (parsed);

	TRACE_LEAVE();
}

static void findTsTags (void)
{
	TRACE_ENTER();

	uwiActivate (256);

	tokenInfo *const token = newToken ();

	regexAllowed = true;
	parseTsFile (token);

	deleteToken (token);

	uwiDeactivate (&tsUwiStats);

	TRACE_LEAVE();
}

static void initialize (const langType language)
{
	Lang_ts = language;

	TokenPool = objPoolNew (16, newPoolToken, deletePoolToken, clearPoolToken,
							NULL);
}

static void finalize (langType language CTAGS_ATTR_UNUSED, bool initialized)
{
	if (! initialized)
		return;

	objPoolDelete (TokenPool);
}

static void initStats (langType language CTAGS_ATTR_UNUSED)
{
	uwiStatsInit (&tsUwiStats);
}
static void printStats (langType language CTAGS_ATTR_UNUSED)
{
	uwiStatsPrint (&tsUwiStats);
}

/* Create parser definition structure */
extern parserDefinition *TypeScriptParser (void)
{
	static const char *const extensions [] = { "ts", NULL };
	parserDefinition *const def = parserNew ("TypeScript");
	def->extensions = extensions;
	def->kindTable  = TsKinds;
	def->kindCount  = ARRAY_SIZE (TsKinds);
	def->fieldTable = TsFields;
	def->fieldCount = ARRAY_SIZE (TsFields);
	def->parser     = findTsTags;
	def->initialize = initialize;
	def->finalize   = finalize;
	def->keywordTable = TsKeywordTable;
	def->keywordCount = ARRAY_SIZE (TsKeywordTable);
	def->useCork = CORK_QUEUE;
	def->requestAutomaticFQTag = true;

	def->initStats = initStats;
	def->printStats = printStats;

	def->versionCurrent = 1;
	def->versionAge = 1;

	return def;
}
