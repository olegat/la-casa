/* Reading the command file. One command per line:
 *
 *     rebase BRANCH BASE   # comment
 *
 * Fields are separated by spaces or tabs. '#' starts a comment at the start
 * of a line or after whitespace, so "fix#12" is a branch name, not a comment.
 * Blank lines are ignored. */
#include "belt.h"

#include <errno.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#define MAX_FIELDS 8

static const char *const commands[] = { "rebase", NULL };

static char *read_all(const char *path, size_t *len)
{
	FILE *f = fopen(path, "rb");
	char *buf = NULL;
	size_t cap = 0, n = 0, r;

	if (!f)
		fatal("cannot open '%s': %s", path, strerror(errno));
	do {
		if (cap - n < 4096) {
			cap = cap ? cap * 2 : 8192;
			buf = xrealloc(buf, cap);
		}
		r = fread(buf + n, 1, cap - n - 1, f);
		n += r;
	} while (r > 0);
	if (ferror(f))
		fatal("cannot read '%s': %s", path, strerror(errno));
	fclose(f);
	buf[n] = '\0';
	*len = n;
	return buf;
}

static int is_blank(char c)
{
	return c == ' ' || c == '\t' || c == '\v' || c == '\f' || c == '\r';
}

static void parse_line(struct belt *b, char *s, int line)
{
	char *field[MAX_FIELDS];
	int nf = 0, i;
	char *p;

	/* Strip the comment. */
	for (p = s; *p; p++) {
		if (*p == '#' && (p == s || is_blank(p[-1]))) {
			*p = '\0';
			break;
		}
	}

	p = s;
	for (;;) {
		while (is_blank(*p))
			p++;
		if (!*p)
			break;
		if (nf < MAX_FIELDS)
			field[nf] = p;
		nf++;
		while (*p && !is_blank(*p))
			p++;
		if (*p)
			*p++ = '\0';
	}
	if (nf == 0)
		return;

	if (strcmp(field[0], "rebase") == 0) {
		struct entry *e;

		if (nf != 3) {
			error_at(b, line, "'rebase' takes 2 arguments, BRANCH and BASE; got %d", nf - 1);
			return;
		}
		b->e = xrealloc(b->e, (b->n + 1) * sizeof *b->e);
		e = &b->e[b->n++];
		memset(e, 0, sizeof *e);
		e->line = line;
		e->branch = xstrdup(field[1]);
		e->base = xstrdup(field[2]);
		e->dep = -1;
		e->ok = 1;
		return;
	}

	for (i = 0; commands[i]; i++) {
		if (edit_distance(field[0], commands[i]) <= 2) {
			error_at(b, line, "unknown command '%s'; did you mean '%s'?", field[0], commands[i]);
			return;
		}
	}
	error_at(b, line, "unknown command '%s'", field[0]);
}

void parse_file(struct belt *b)
{
	size_t len, i;
	char *buf = read_all(b->file, &len), *s;
	int line = 1;

	b->hash = fnv1a(buf, len);
	if (memchr(buf, '\0', len))
		fatal("'%s' is not a text file", b->file_arg);

	s = buf;
	for (i = 0; i <= len; i++) {
		if (i == len || buf[i] == '\n') {
			buf[i] = '\0';
			parse_line(b, s, line++);
			s = buf + i + 1;
		}
	}
	free(buf);
}
