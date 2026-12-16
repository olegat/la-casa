/* git-belt: run a queue of rebases across worktrees after one confirmation.
 * See git-belt(1). */
#include "belt.h"

#include <errno.h>
#include <limits.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <unistd.h>

#ifndef GIT_BELT_VERSION
#define GIT_BELT_VERSION "unknown"
#endif

static const char usage[] =
	"usage: git-belt [-C DIR] [-n] [--continue] -F FILE\n"
	"\n"
	"  -F FILE       read the commands from FILE\n"
	"  -C DIR        run as if started in DIR (before -F is opened)\n"
	"  -n, --dry-run check FILE and show the queue; run nothing\n"
	"  --continue    resume a run that stopped on conflicts\n"
	"  -h, --help    show this help\n"
	"  --version     show the version\n"
	"\n"
	"FILE has one command per line:  rebase BRANCH BASE  # comment\n"
	"See git-belt(1) for details.\n";

static const char help_text[] =
	"  y        run the commands now, one at a time, in the order shown\n"
	"  n, esc   stop here; nothing is run\n"
	"  ?, h     show this help\n"
	"\n"
	"Each git command's output is shown as it runs. If a rebase stops on a\n"
	"conflict, git-belt leaves it stopped, skips the branches stacked on it and\n"
	"carries on with the others. Resolve and stage the conflicts, then run\n"
	"git-belt --continue -F FILE to finish.\n";

static char *absolute(const char *path)
{
	char buf[PATH_MAX];
	char *dir, *slash, *base, *res;

	if (realpath(path, buf))
		return xstrdup(buf);
	/* The file itself must exist; this is only for a clear message. */
	dir = xstrdup(path);
	slash = strrchr(dir, '/');
	base = slash ? slash + 1 : dir;
	if (slash)
		*slash = '\0';
	if (!realpath(slash ? (*dir ? dir : "/") : ".", buf))
		fatal("cannot find '%s': %s", path, strerror(errno));
	res = xasprintf("%s/%s", buf, base);
	free(dir);
	return res;
}

static int run(struct belt *b)
{
	size_t k;
	int n_done = 0, n_left = 0;

	state_save(b);
	for (k = 0; k < b->n; k++) {
		struct entry *e = &b->e[b->order[k]];
		char **argv;
		char *shown;
		int rc;

		if (e->action == ACT_NONE)
			continue;
		if (e->dep >= 0 && b->e[e->dep].status != ST_DONE) {
			e->status = ST_SKIPPED;
			state_save(b);
			continue;
		}
		argv = command_for(b, e);
		shown = command_display(e, argv);
		printf("==> %s\n", shown);
		/* Saved before running: if git-belt is interrupted here,
		 * --continue inspects the worktree to see what happened. */
		e->status = ST_STOPPED;
		state_save(b);
		rc = git_tty(e->wt, argv, e->action == ACT_CONTINUE);
		{
			char *tip = NULL;
			git_q(&tip, NULL, "rev-parse", "--verify", "-q", e->ref, NULL);
			free(e->tip);
			e->tip = tip;
		}
		if (rebase_in_progress(e))
			e->status = ST_STOPPED;
		else if (rc == 0)
			e->status = ST_DONE;
		else
			e->status = ST_FAILED;
		state_save(b);
		printf("\n");
		free(shown);
		free(argv);
	}

	printf("Summary:\n\n");
	for (k = 0; k < b->n; k++) {
		struct entry *e = &b->e[b->order[k]];
		char *wt = home_abbrev(e->wt);
		switch (e->status) {
		case ST_DONE:
			printf("  done     %s\n", e->branch);
			n_done++;
			break;
		case ST_STOPPED:
			printf("  stopped  %s: resolve the conflicts in %s and stage them\n", e->branch, wt);
			n_left++;
			break;
		case ST_FAILED:
			printf("  failed   %s: see git's message above\n", e->branch);
			n_left++;
			break;
		case ST_SKIPPED:
			printf("  waiting  %s: needs %s first\n", e->branch, b->e[e->dep].branch);
			n_left++;
			break;
		case ST_PENDING:
			printf("  pending  %s\n", e->branch);
			n_left++;
			break;
		}
		free(wt);
	}
	printf("\n");
	if (n_left == 0) {
		if (remove(b->state_path) != 0 && errno != ENOENT)
			fprintf(stderr, "git-belt: warning: cannot remove '%s': %s\n",
				b->state_path, strerror(errno));
		printf("All %d finished.\n", n_done);
		return EXIT_OK;
	}
	{
		char *f = home_abbrev(b->file);
		printf("%d finished, %d not. Progress is saved in %s.belt-state.\n"
		       "When the conflicts are resolved and staged, run:\n\n"
		       "  git-belt --continue -F %s\n",
		       n_done, n_left, f, f);
		free(f);
	}
	return EXIT_INCOMPLETE;
}

int main(int argc, char **argv)
{
	struct belt b;
	const char *file = NULL;
	int dry_run = 0, cont = 0, i, have_state;
	char *out, cwd[PATH_MAX];

	memset(&b, 0, sizeof b);
	for (i = 1; i < argc; i++) {
		const char *a = argv[i];
		if (strcmp(a, "-F") == 0 || strcmp(a, "-C") == 0) {
			if (i + 1 >= argc) {
				fprintf(stderr, "git-belt: %s needs an argument\n\n%s", a, usage);
				return EXIT_ERRORS;
			}
			if (a[1] == 'F') {
				file = argv[++i];
			} else if (chdir(argv[++i]) != 0) {
				fatal("cannot change to '%s': %s", argv[i], strerror(errno));
			}
		} else if (starts_with(a, "-F") && a[2]) {
			file = a + 2;
		} else if (starts_with(a, "-C") && a[2]) {
			if (chdir(a + 2) != 0)
				fatal("cannot change to '%s': %s", a + 2, strerror(errno));
		} else if (strcmp(a, "-n") == 0 || strcmp(a, "--dry-run") == 0) {
			dry_run = 1;
		} else if (strcmp(a, "--continue") == 0) {
			cont = 1;
		} else if (strcmp(a, "-h") == 0 || strcmp(a, "--help") == 0) {
			fputs(usage, stdout);
			return EXIT_OK;
		} else if (strcmp(a, "--version") == 0) {
			printf("git-belt %s\n", GIT_BELT_VERSION);
			return EXIT_OK;
		} else {
			fprintf(stderr, "git-belt: unknown option '%s'\n\n%s", a, usage);
			return EXIT_ERRORS;
		}
	}
	if (!file) {
		fprintf(stderr, "git-belt: -F FILE is required\n\n%s", usage);
		return EXIT_ERRORS;
	}

	b.file_arg = file;
	b.file = absolute(file);
	b.state_path = xasprintf("%s.belt-state", b.file);
	parse_file(&b);

	have_state = state_load(&b);
	if (cont && !have_state)
		fatal("there is no unfinished run to continue (no '%s')", b.state_path);
	if (!cont && have_state)
		fatal("'%s' holds an unfinished run: finish it with 'git-belt --continue -F %s', "
		      "or delete it to start over", b.state_path, file);
	if (have_state) {
		if (chdir(b.repo) != 0)
			fatal("cannot change to the run's repository '%s': %s", b.repo, strerror(errno));
	} else {
		if (!getcwd(cwd, sizeof cwd))
			fatal("cannot read the current directory: %s", strerror(errno));
		b.repo = xstrdup(cwd);
	}
	if (git_q(&out, NULL, "rev-parse", "--git-common-dir", NULL) != 0) {
		if (git_q(NULL, NULL, "--version", NULL) == 127)
			fatal("cannot run git; is it installed and on PATH?");
		fatal("not a git repository: %s", b.repo);
	}
	free(out);

	resolve(&b);
	plan(&b);
	if (n_errors) {
		fprintf(stderr, "git-belt: %d error%s; nothing was run.\n", n_errors, n_errors == 1 ? "" : "s");
		return EXIT_ERRORS;
	}

	print_queue(&b);
	{
		size_t k;
		int any = 0;
		for (k = 0; k < b.n; k++)
			any |= b.e[k].action != ACT_NONE;
		if (!any) {
			if (have_state && !dry_run)
				remove(b.state_path);
			printf("Nothing to do.\n");
			return EXIT_OK;
		}
	}
	if (dry_run)
		return EXIT_OK;
	if (!isatty(STDIN_FILENO))
		fatal("the confirmation needs a terminal; use -n to check the queue without one");
	if (!confirm(help_text)) {
		printf("Nothing was run.\n");
		return EXIT_DECLINED;
	}
	return run(&b);
}
