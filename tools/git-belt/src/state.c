/* The state file, <file>.belt-state, remembers an unfinished run so that
 * "git-belt --continue" can pick it up. It records each branch's tip from
 * before the run, which the rebases of stacked branches need. */
#include "belt.h"

#include <errno.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

static const char *const names[] = { "pending", "stopped", "done", "failed", "skipped" };

const char *status_name(enum status s)
{
	return names[s];
}

static int parse_status(const char *s, enum status *out)
{
	size_t i;
	for (i = 0; i < sizeof names / sizeof names[0]; i++) {
		if (strcmp(s, names[i]) == 0) {
			*out = (enum status)i;
			return 1;
		}
	}
	return 0;
}

static void corrupt(const struct belt *b, int line, const char *why)
{
	fatal("%s:%d: %s; delete the file to start over", b->state_path, line, why);
}

int state_load(struct belt *b)
{
	FILE *f = fopen(b->state_path, "r");
	char *line = NULL;
	size_t cap = 0;
	ssize_t len;
	int lineno = 0, have_version = 0;
	size_t i;

	if (!f) {
		if (errno == ENOENT)
			return 0;
		fatal("cannot open '%s': %s", b->state_path, strerror(errno));
	}
	while ((len = getline(&line, &cap, f)) >= 0) {
		char *f1, *f2, *f3, *save = NULL;

		lineno++;
		if (len > 0 && line[len - 1] == '\n')
			line[--len] = '\0';
		if (!*line || *line == '#')
			continue;
		if (starts_with(line, "version\t")) {
			if (strcmp(line + 8, "1") != 0)
				corrupt(b, lineno, "unsupported state version");
			have_version = 1;
		} else if (starts_with(line, "repo\t")) {
			b->repo = xstrdup(line + 5);
		} else if (starts_with(line, "hash\t")) {
			char *end;
			unsigned long long h = strtoull(line + 5, &end, 16);
			if (*end)
				corrupt(b, lineno, "bad hash");
			if ((uint64_t)h != b->hash)
				fatal("'%s' has changed since the run began; restore it, or delete '%s' to start over",
				      b->file_arg, b->state_path);
		} else if (starts_with(line, "entry\t")) {
			enum status st;
			(void)strtok_r(line, "\t", &save);
			f1 = strtok_r(NULL, "\t", &save);
			f2 = strtok_r(NULL, "\t", &save);
			f3 = strtok_r(NULL, "\t", &save);
			if (!f1 || !f2 || !f3 || !parse_status(f3, &st))
				corrupt(b, lineno, "malformed entry");
			for (i = 0; i < b->n; i++) {
				if (strcmp(b->e[i].branch, f1) == 0 && !b->e[i].old_tip) {
					b->e[i].old_tip = xstrdup(f2);
					b->e[i].status = st;
					break;
				}
			}
		} else {
			corrupt(b, lineno, "unknown line");
		}
	}
	free(line);
	fclose(f);
	if (!have_version || !b->repo)
		corrupt(b, lineno, "incomplete state file");
	return 1;
}

void state_save(const struct belt *b)
{
	char *tmp = xasprintf("%s.tmp", b->state_path);
	FILE *f = fopen(tmp, "w");
	size_t i;

	if (!f)
		fatal("cannot write '%s': %s", tmp, strerror(errno));
	fprintf(f, "# git-belt state for %s\n", b->file);
	fprintf(f, "# Run 'git-belt --continue -F FILE' to resume, or delete this file to forget the run.\n");
	fprintf(f, "version\t1\nrepo\t%s\nhash\t%016llx\n", b->repo, (unsigned long long)b->hash);
	for (i = 0; i < b->n; i++) {
		const struct entry *e = &b->e[i];
		if (e->old_tip)
			fprintf(f, "entry\t%s\t%s\t%s\n", e->branch, e->old_tip, status_name(e->status));
	}
	if (fflush(f) != 0 || ferror(f) || fclose(f) != 0)
		fatal("cannot write '%s': %s", tmp, strerror(errno));
	if (rename(tmp, b->state_path) != 0)
		fatal("cannot write '%s': %s", b->state_path, strerror(errno));
	free(tmp);
}
