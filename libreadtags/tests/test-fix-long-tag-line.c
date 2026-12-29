/*
*   Copyright (c) 2026, Masatake YAMATO
*
*   This source code is released into the public domain.
*
*   Testing binary search with long tag lines and edge cases (issue #59).
*/

#include "readtags.h"

#include <locale.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <unistd.h>

#define TMP_TAGS "./remove-me-long-tag-line.tags"

static int
compare_search (const char *path, const char *key, int opts, tagSortType sort_type)
{
	tagFileInfo info_bin, info_seq;
	tagFile *f_bin = tagsOpen (path, &info_bin);
	tagFile *f_seq = tagsOpen (path, &info_seq);

	if (f_bin == NULL || !info_bin.status.opened ||
		f_seq == NULL || !info_seq.status.opened)
	{
		fprintf (stderr, "failed to open %s\n", path);
		if (f_bin) tagsClose (f_bin);
		if (f_seq) tagsClose (f_seq);
		return 1;
	}

	tagsSetSortType (f_bin, sort_type);
	tagsSetSortType (f_seq, TAG_UNSORTED);

	tagEntry e_bin, e_seq;
	tagResult r_bin = tagsFind (f_bin, &e_bin, key, opts);
	tagResult r_seq = tagsFind (f_seq, &e_seq, key, opts);

	int step = 0;
	int failed = 0;
	while (1)
	{
		if (r_bin != r_seq || tagsGetErrno (f_bin) != tagsGetErrno (f_seq))
		{
			fprintf (stderr,
					 "mismatch on %s key=<%s> opts=%d sort=%d step=%d: "
					 "bin=%d(err=%d) seq=%d(err=%d)\n",
					 path, key, opts, (int) sort_type, step,
					 (int) r_bin, tagsGetErrno (f_bin),
					 (int) r_seq, tagsGetErrno (f_seq));
			failed = 1;
			break;
		}
		if (r_bin != TagSuccess)
		{
			/* Verify behavior of one extra tagsFindNext() after failure. */
			r_bin = tagsFindNext (f_bin, &e_bin);
			r_seq = tagsFindNext (f_seq, &e_seq);
			if (r_bin != r_seq || tagsGetErrno (f_bin) != tagsGetErrno (f_seq))
			{
				fprintf (stderr,
						 "post-failure mismatch on %s key=<%s> opts=%d sort=%d: "
						 "bin=%d(err=%d) seq=%d(err=%d)\n",
						 path, key, opts, (int) sort_type,
						 (int) r_bin, tagsGetErrno (f_bin),
						 (int) r_seq, tagsGetErrno (f_seq));
				failed = 1;
			}
			break;
		}
		if (strcmp (e_bin.name, e_seq.name) != 0 ||
			strcmp (e_bin.file, e_seq.file) != 0 ||
			e_bin.address.lineNumber != e_seq.address.lineNumber)
		{
			fprintf (stderr,
					 "entry mismatch on %s key=<%s> opts=%d sort=%d step=%d: "
					 "bin=(%s,%s,%lu) seq=(%s,%s,%lu)\n",
					 path, key, opts, (int) sort_type, step,
					 e_bin.name, e_bin.file, e_bin.address.lineNumber,
					 e_seq.name, e_seq.file, e_seq.address.lineNumber);
			failed = 1;
			break;
		}
		step++;
		r_bin = tagsFindNext (f_bin, &e_bin);
		r_seq = tagsFindNext (f_seq, &e_seq);
	}

	tagsClose (f_bin);
	tagsClose (f_seq);
	return failed;
}

static int
check_keys (const char *path, tagSortType sort_type,
			const char **keys, size_t n_keys)
{
	int base_opt = (sort_type == TAG_FOLDSORTED) ? TAG_IGNORECASE : TAG_OBSERVECASE;
	int match_opts[] = { TAG_FULLMATCH, TAG_PARTIALMATCH };

	for (size_t m = 0; m < sizeof (match_opts) / sizeof (match_opts[0]); m++)
	{
		for (size_t i = 0; i < n_keys; i++)
		{
			if (compare_search (path, keys[i], base_opt | match_opts[m], sort_type) != 0)
				return 1;
		}
	}
	return 0;
}

static int
write_repeated (FILE *fp, int ch, size_t count)
{
	for (size_t i = 0; i < count; i++)
	{
		if (fputc (ch, fp) == EOF)
			return 1;
	}
	return 0;
}

static int
write_tag_line (FILE *fp, const char *name, const char *file,
				unsigned long lineno, size_t pad_len, const char *eol)
{
	if (fprintf (fp, "%s\t%s\t%lu;\"\tf", name, file, lineno) < 0)
		return 1;
	if (pad_len > 0)
	{
		if (fputs ("\tk:", fp) == EOF || write_repeated (fp, 'x', pad_len) != 0)
			return 1;
	}
	if (fputs (eol, fp) == EOF)
		return 1;
	return 0;
}

static int
test_issue59_reproducer (const char *path)
{
	const char *keys[] = {
		"!_TAG_FILE_FORMAT",
		"A",
		"Available value types",
		"B",
		"Bas",
		"Base",
		"Bash",
		"Bash completion",
		"Z",
		""
	};

	return check_keys (path, TAG_SORTED,
					   keys, sizeof (keys) / sizeof (keys[0]));
}

static int
test_long_last_line (void)
{
	FILE *fp = fopen (TMP_TAGS, "wb");
	if (!fp)
		return 1;

	int err = 0;
	err |= write_tag_line (fp, "a", "f.c", 1, 0, "\n");
	err |= write_tag_line (fp, "b", "f.c", 2, 1024, "\n");
	if (fclose (fp) != 0 || err)
		return 1;

	const char *keys[] = { "a", "b", "c", "0", "" };
	int r = check_keys (TMP_TAGS, TAG_SORTED, keys, sizeof (keys) / sizeof (keys[0]));
	remove (TMP_TAGS);
	return r;
}

static int
test_huge_flanking_lines (void)
{
	FILE *fp = fopen (TMP_TAGS, "wb");
	if (!fp)
		return 1;

	int err = 0;
	err |= write_tag_line (fp, "a", "f.c", 1, 100000, "\n");
	err |= write_tag_line (fp, "b", "f.c", 2, 0, "\n");
	err |= write_tag_line (fp, "c", "f.c", 3, 100000, "");
	if (fclose (fp) != 0 || err)
		return 1;

	const char *keys[] = { "a", "b", "c", "d", "0", "" };
	int r = check_keys (TMP_TAGS, TAG_SORTED, keys, sizeof (keys) / sizeof (keys[0]));
	remove (TMP_TAGS);
	return r;
}

static int
test_duplicates_at_start (void)
{
	FILE *fp = fopen (TMP_TAGS, "wb");
	if (!fp)
		return 1;

	int err = 0;
	err |= write_tag_line (fp, "a", "f.c", 1, 0, "\n");
	err |= write_tag_line (fp, "a", "f.c", 2, 0, "\n");
	err |= write_tag_line (fp, "a", "f.c", 3, 800, "\n");
	err |= write_tag_line (fp, "b", "f.c", 4, 0, "\n");
	if (fclose (fp) != 0 || err)
		return 1;

	const char *keys[] = { "a", "b", "c", "0", "" };
	int r = check_keys (TMP_TAGS, TAG_SORTED, keys, sizeof (keys) / sizeof (keys[0]));
	remove (TMP_TAGS);
	return r;
}

static int
test_crlf_and_empty_lines (void)
{
	FILE *fp = fopen (TMP_TAGS, "wb");
	if (!fp)
		return 1;

	int err = 0;
	err |= (fputs ("\r\n", fp) == EOF);
	err |= write_tag_line (fp, "Alpha", "f1.c", 1, 100, "\r\n");
	err |= (fputs ("\temptyname\t0\r\n", fp) == EOF);
	err |= write_tag_line (fp, "alpha", "f2.c", 2, 600, "\r\n");
	err |= write_tag_line (fp, "Beta", "f3.c", 3, 50, "\r\n");
	err |= (fputs ("\r\n", fp) == EOF);
	err |= write_tag_line (fp, "gamma", "f4.c", 4, 900, "");
	if (fclose (fp) != 0 || err)
		return 1;

	const char *keys[] = { "a", "alpha", "al", "b", "beta", "g", "gamma", "z", "" };
	int r = check_keys (TMP_TAGS, TAG_FOLDSORTED, keys, sizeof (keys) / sizeof (keys[0]));
	remove (TMP_TAGS);
	return r;
}

static int
test_short_escaped_order (void)
{
	FILE *fp = fopen (TMP_TAGS, "wb");
	if (!fp)
		return 1;

	/* Exact 48-byte reproducer: Heading (0x48) sorts before \x21test (0x5C). */
	const char *content =
		"!_TAG_FILE_SORTED\t1\t//\n"
		"Heading\tf\t1\n"
		"\\x21test\tf\t2\n";
	int err = (fputs (content, fp) == EOF);
	if (fclose (fp) != 0 || err)
		return 1;

	const char *keys[] = {
		"!_TAG_FILE_SORTED",
		"!_",
		"!",
		"!t",
		"!test",
		"A",
		"Head",
		"Heading",
		"Z",
		"\\",
		"\\x21test",
		""
	};
	int r = check_keys (TMP_TAGS, TAG_SORTED, keys, sizeof (keys) / sizeof (keys[0]));

	/* Explicitly verify pseudo-tag is excluded from tagsFind() and found by tagsFindPseudoTag(). */
	if (r == 0)
	{
		tagFileInfo info;
		tagEntry e;
		tagFile *f = tagsOpen (TMP_TAGS, &info);
		if (!f)
			r = 1;
		else
		{
			if (tagsFind (f, &e, "!_TAG_FILE_SORTED", TAG_FULLMATCH | TAG_OBSERVECASE) != TagFailure
				|| tagsGetErrno (f) != 0)
				r = 1;
			else if (tagsFindPseudoTag (f, &e, "!_TAG_FILE_SORTED", TAG_FULLMATCH) != TagSuccess
					 || strcmp (e.name, "!_TAG_FILE_SORTED") != 0)
				r = 1;
			tagsClose (f);
		}
	}

	remove (TMP_TAGS);
	return r;
}

static int
test_canonical_escaped_names (void)
{
	const char *sorted_lines[] = {
		"!_TAG_DUMMY_A\tf1.c\t1;\"\tf\n",
		"!_TAG_DUMMY_B\tf2.c\t2;\"\tf\n",
		"A\tf3.c\t3;\"\tf\n",
		"Heading\tf4.c\t4;\"\tf\n",
		"NS1\\\\Cls\tf5.c\t5;\"\tf\n",
		"NS1\\\\foo\tf6.c\t6;\"\tf\n",
		"\\\\\\\\two\tf7.c\t7;\"\tf\n",
		"\\\\leadbs\tf8.c\t8;\"\tf\n",
		"\\taa\tf9.c\t9;\"\tf\n",
		"\\x01ctrl\tf10.c\t10;\"\tf\n",
		"\\x1Besc\tf11.c\t11;\"\tf\n",
		"\\x20Leading\tf12.c\t12;\"\tf\n",
		"\\x20leading\tf13.c\t13;\"\tf\n",
		"\\x21Beta\tf14.c\t14;\"\tf\n",
		"\\x21_regular\tf15.c\t15;\"\tf\n",
		"\\x21alpha\tf16.c\t16;\"\tf\n",
		"\\x21test\tf17.c\t17;\"\tf\n",
		"a\\nb\tf18.c\t18;\"\tf\n",
		"a\\tb\tf19.c\t19;\"\tf\n",
		"z\tf20.c\t20;\"\tf\n",
	};

	const char *foldsorted_lines[] = {
		"!_TAG_DUMMY_A\tf1.c\t1;\"\tf\n",
		"!_TAG_DUMMY_B\tf2.c\t2;\"\tf\n",
		"A\tf3.c\t3;\"\tf\n",
		"a\\nb\tf18.c\t18;\"\tf\n",
		"a\\tb\tf19.c\t19;\"\tf\n",
		"Heading\tf4.c\t4;\"\tf\n",
		"NS1\\\\Cls\tf5.c\t5;\"\tf\n",
		"NS1\\\\foo\tf6.c\t6;\"\tf\n",
		"z\tf20.c\t20;\"\tf\n",
		"\\taa\tf9.c\t9;\"\tf\n",
		"\\x01ctrl\tf10.c\t10;\"\tf\n",
		"\\x1Besc\tf11.c\t11;\"\tf\n",
		"\\x20Leading\tf12.c\t12;\"\tf\n",
		"\\x20leading\tf13.c\t13;\"\tf\n",
		"\\x21alpha\tf16.c\t16;\"\tf\n",
		"\\x21Beta\tf14.c\t14;\"\tf\n",
		"\\x21test\tf17.c\t17;\"\tf\n",
		"\\x21_regular\tf15.c\t15;\"\tf\n",
		"\\\\leadbs\tf8.c\t8;\"\tf\n",
		"\\\\\\\\two\tf7.c\t7;\"\tf\n",
	};

	const char *keys[] = {
		"!_TAG_DUMMY_A",
		"!_TAG_DUMMY_B",
		"!_",
		"!",
		"!alpha",
		"!Beta",
		"!beta",
		"!_regular",
		"!test",
		" ",
		" leading",
		" Leading",
		"A",
		"a",
		"a\n",
		"a\nb",
		"a\t",
		"a\tb",
		"Head",
		"Heading",
		"heading",
		"NS1\\",
		"NS1\\Cls",
		"NS1\\foo",
		"\\leadbs",
		"\\\\two",
		"\\",
		"\taa",
		"\x01" "ctrl",
		"\x1B" "esc",
		"z",
		"Z",
		""
	};

	FILE *fp = fopen (TMP_TAGS, "wb");
	if (!fp)
		return 1;
	for (size_t i = 0; i < sizeof (sorted_lines) / sizeof (sorted_lines[0]); i++)
		if (fputs (sorted_lines[i], fp) == EOF)
			{ fclose (fp); remove (TMP_TAGS); return 1; }
	if (fclose (fp) != 0)
		{ remove (TMP_TAGS); return 1; }

	if (check_keys (TMP_TAGS, TAG_SORTED, keys, sizeof (keys) / sizeof (keys[0])) != 0)
		{ remove (TMP_TAGS); return 1; }

	fp = fopen (TMP_TAGS, "wb");
	if (!fp)
		{ remove (TMP_TAGS); return 1; }
	for (size_t i = 0; i < sizeof (foldsorted_lines) / sizeof (foldsorted_lines[0]); i++)
		if (fputs (foldsorted_lines[i], fp) == EOF)
			{ fclose (fp); remove (TMP_TAGS); return 1; }
	if (fclose (fp) != 0)
		{ remove (TMP_TAGS); return 1; }

	int r = check_keys (TMP_TAGS, TAG_FOLDSORTED, keys, sizeof (keys) / sizeof (keys[0]));
	remove (TMP_TAGS);
	return r;
}

static int
test_sort_type_change_mid_search (void)
{
	FILE *fp = fopen (TMP_TAGS, "wb");
	if (!fp)
		return 1;

	const char *content =
		"a\tfile1\t1\n"
		"a\tfile2\t2\n";
	int err = (fputs (content, fp) == EOF);
	if (fclose (fp) != 0 || err)
		return 1;

	tagFileInfo info;
	tagFile *f = tagsOpen (TMP_TAGS, &info);
	if (!f)
		{ remove (TMP_TAGS); return 1; }

	int failed = 0;
	tagEntry e;

	/* Start sequential, switch to sorted before tagsFindNext(). */
	tagsSetSortType (f, TAG_UNSORTED);
	if (tagsFind (f, &e, "a", TAG_FULLMATCH | TAG_OBSERVECASE) != TagSuccess
		|| strcmp (e.file, "file1") != 0)
		failed = 1;
	tagsSetSortType (f, TAG_SORTED);
	if (!failed && (tagsFindNext (f, &e) != TagSuccess
					|| strcmp (e.file, "file2") != 0))
		failed = 1;

	/* Start binary, switch to unsorted before tagsFindNext(). */
	if (!failed)
	{
		tagsSetSortType (f, TAG_SORTED);
		if (tagsFind (f, &e, "a", TAG_FULLMATCH | TAG_OBSERVECASE) != TagSuccess
			|| strcmp (e.file, "file1") != 0)
			failed = 1;
		tagsSetSortType (f, TAG_UNSORTED);
		if (!failed && (tagsFindNext (f, &e) != TagSuccess
						|| strcmp (e.file, "file2") != 0))
			failed = 1;
	}

	tagsClose (f);
	remove (TMP_TAGS);
	return failed;
}

static int
test_many_leading_empty_lines (void)
{
	FILE *fp = fopen (TMP_TAGS, "wb");
	if (!fp)
		return 1;

	int err = write_repeated (fp, '\n', 4096);
	err |= (fputs ("b\tf\t2\n", fp) == EOF);
	if (fclose (fp) != 0 || err)
		return 1;

	const char *keys[] = { "a", "b", "c", "" };
	int r = check_keys (TMP_TAGS, TAG_SORTED, keys, sizeof (keys) / sizeof (keys[0]));
	remove (TMP_TAGS);
	return r;
}

static int
test_foldsorted_non_ascii_locale (void)
{
	FILE *fp = fopen (TMP_TAGS, "wb");
	if (!fp)
		return 1;

	const char content[] =
		"!_TAG_FILE_SORTED\t2\t//\n"
		"\xC0\tf1\t1\n"
		"\xD0\tf2\t2\n"
		"\xE0\tf3\t3\n";
	size_t n = sizeof (content) - 1;
	int err = (fwrite (content, 1, n, fp) != n);
	if (fclose (fp) != 0 || err)
		return 1;

	const char *locales[] = { "C", "en_US.iso885915", "en_US.iso88591" };
	const char *keys[] = { "\xC0", "\xD0", "\xE0" };
	const char *expected_files[] = { "f1", "f2", "f3" };
	int failed = 0;

	for (size_t li = 0; li < sizeof (locales) / sizeof (locales[0]) && !failed; li++)
	{
		if (setlocale (LC_CTYPE, locales[li]) == NULL)
			continue;

		if (check_keys (TMP_TAGS, TAG_FOLDSORTED, keys, sizeof (keys) / sizeof (keys[0])) != 0)
			failed = 1;

		tagFileInfo info;
		tagFile *f = tagsOpen (TMP_TAGS, &info);
		if (!f)
			failed = 1;
		else
		{
			for (size_t i = 0; i < sizeof (keys) / sizeof (keys[0]) && !failed; i++)
			{
				tagEntry e;
				if (tagsFind (f, &e, keys[i], TAG_FULLMATCH | TAG_IGNORECASE) != TagSuccess
					|| strcmp (e.file, expected_files[i]) != 0)
					failed = 1;
			}
			tagsClose (f);
		}
	}

	setlocale (LC_CTYPE, "C");
	remove (TMP_TAGS);
	return failed;
}

static int
test_unsorted_midfile_pseudo_tag (void)
{
	FILE *fp = fopen (TMP_TAGS, "wb");
	if (!fp)
		return 1;

	const char *content =
		"!_TAG_FILE_SORTED\t0\t//\n"
		"a\tf1\t1\n"
		"!_TAG_DUMMY\tmetadata\t//\n"
		"\\x21_TAG_DUMMY\tf2\t2\n";
	int err = (fputs (content, fp) == EOF);
	if (fclose (fp) != 0 || err)
		return 1;

	tagFileInfo info;
	tagFile *f = tagsOpen (TMP_TAGS, &info);
	if (!f)
		{ remove (TMP_TAGS); return 1; }

	int failed = 0;
	tagEntry e;
	if (tagsFind (f, &e, "!_TAG_DUMMY", TAG_FULLMATCH | TAG_OBSERVECASE) != TagSuccess
		|| strcmp (e.file, "f2") != 0
		|| tagsFindNext (f, &e) != TagFailure
		|| tagsGetErrno (f) != 0)
		failed = 1;

	if (!failed && (tagsFindPseudoTag (f, &e, "!_TAG_DUMMY", TAG_FULLMATCH) != TagSuccess
					|| strcmp (e.file, "metadata") != 0))
		failed = 1;

	tagsClose (f);
	remove (TMP_TAGS);
	return failed;
}

int
main (void)
{
	const char *srcdir = getenv ("srcdir");
	char *reproducer = NULL;
	const char *reproducer_path = "./long-tag-line.tags";

	if (srcdir)
	{
		size_t len = strlen (srcdir) + sizeof ("/long-tag-line.tags");
		reproducer = (char *) malloc (len);
		if (!reproducer)
			return 99;
		snprintf (reproducer, len, "%s/long-tag-line.tags", srcdir);
		reproducer_path = reproducer;
	}

	int failed = 0;
	if (test_issue59_reproducer (reproducer_path) != 0)
		failed = 1;
	else if (test_long_last_line () != 0)
		failed = 1;
	else if (test_huge_flanking_lines () != 0)
		failed = 1;
	else if (test_duplicates_at_start () != 0)
		failed = 1;
	else if (test_crlf_and_empty_lines () != 0)
		failed = 1;
	else if (test_short_escaped_order () != 0)
		failed = 1;
	else if (test_canonical_escaped_names () != 0)
		failed = 1;
	else if (test_sort_type_change_mid_search () != 0)
		failed = 1;
	else if (test_many_leading_empty_lines () != 0)
		failed = 1;
	else if (test_foldsorted_non_ascii_locale () != 0)
		failed = 1;
	else if (test_unsorted_midfile_pseudo_tag () != 0)
		failed = 1;

	free (reproducer);
	return failed;
}
