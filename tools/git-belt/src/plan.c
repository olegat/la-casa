/* Resolving the command file against the repository, checking it, and
 * working out the git command for each line. */
#include "belt.h"

#include <errno.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <unistd.h>

struct worktree {
	char *path;
	char *branch_ref; /* NULL when detached or bare */
	int prunable;
};

static struct worktree *wts;
static size_t n_wts;

static void load_worktrees(void)
{
	char *out, *line, *save = NULL;
	struct worktree *cur = NULL;
	size_t i;

	if (git_q(&out, NULL, "worktree", "list", "--porcelain", NULL) != 0)
		fatal("'git worktree list' failed");
	for (line = strtok_r(out, "\n", &save); line; line = strtok_r(NULL, "\n", &save)) {
		if (starts_with(line, "worktree ")) {
			wts = xrealloc(wts, (n_wts + 1) * sizeof *wts);
			cur = &wts[n_wts++];
			memset(cur, 0, sizeof *cur);
			cur->path = xstrdup(line + 9);
		} else if (cur && starts_with(line, "branch ")) {
			cur->branch_ref = xstrdup(line + 7);
		} else if (cur && starts_with(line, "prunable")) {
			cur->prunable = 1;
		}
	}
	free(out);

	/* A worktree in the middle of a rebase has a detached HEAD; the branch
	 * being rebased is recorded in the rebase's own state. */
	for (i = 0; i < n_wts; i++) {
		static const char *const dirs[] = { "rebase-merge", "rebase-apply" };
		char *gitdir;
		size_t d;

		if (wts[i].branch_ref || wts[i].prunable || !dir_exists(wts[i].path))
			continue;
		if (git_q(&gitdir, wts[i].path, "rev-parse", "--absolute-git-dir", NULL) != 0) {
			free(gitdir);
			continue;
		}
		for (d = 0; d < 2 && !wts[i].branch_ref; d++) {
			char *p = xasprintf("%s/%s/head-name", gitdir, dirs[d]);
			FILE *f = fopen(p, "r");
			char buf[1024];
			if (f && fgets(buf, sizeof buf, f)) {
				buf[strcspn(buf, "\r\n")] = '\0';
				if (starts_with(buf, "refs/heads/"))
					wts[i].branch_ref = xstrdup(buf);
			}
			if (f)
				fclose(f);
			free(p);
		}
		free(gitdir);
	}
}

static const struct worktree *worktree_of(const char *ref)
{
	size_t i;
	for (i = 0; i < n_wts; i++)
		if (wts[i].branch_ref && strcmp(wts[i].branch_ref, ref) == 0)
			return &wts[i];
	return NULL;
}

/* Local branches that are symbolic refs, e.g. latest -> origin/latest. */
struct alias { char *name; char *target; };
static struct alias *aliases;
static size_t n_aliases;

static void load_aliases(void)
{
	char *out, *line, *save = NULL;

	if (git_q(&out, NULL, "for-each-ref", "--format=%(refname:short)%09%(symref)",
		  "refs/heads", NULL) != 0)
		return;
	for (line = strtok_r(out, "\n", &save); line; line = strtok_r(NULL, "\n", &save)) {
		char *tab = strchr(line, '\t');
		if (!tab || !tab[1])
			continue;
		*tab = '\0';
		aliases = xrealloc(aliases, (n_aliases + 1) * sizeof *aliases);
		aliases[n_aliases].name = xstrdup(line);
		aliases[n_aliases].target = xstrdup(tab + 1);
		n_aliases++;
	}
	free(out);
}

static int ends_with_branch(const char *full, const char *branch)
{
	size_t lf = strlen(full), lb = strlen(branch);
	return lf > lb && full[lf - lb - 1] == '/' && strcmp(full + lf - lb, branch) == 0;
}

static void resolve_entry(struct belt *b, struct entry *e)
{
	const struct worktree *w;
	char *out;

	if (git_q(&out, NULL, "symbolic-ref", "-q", e->ref, NULL) == 0) {
		error_at(b, e->line, "'%s' is a symbolic ref to '%s', not a branch that can be rebased",
			 e->branch, out);
		e->ok = 0;
	} else if (git_q(&e->tip, NULL, "rev-parse", "--verify", "-q", e->ref, NULL) != 0) {
		error_at(b, e->line, "no local branch '%s'", e->branch);
		e->ok = 0;
	} else if (!(w = worktree_of(e->ref))) {
		error_at(b, e->line, "branch '%s' is not checked out in any worktree", e->branch);
		e->ok = 0;
	} else {
		char *shown = home_abbrev(w->path);
		e->wt = w->path;
		if (w->prunable || !dir_exists(w->path)) {
			error_at(b, e->line, "the worktree of '%s' is missing: %s", e->branch, shown);
			e->ok = 0;
		} else if (access(w->path, R_OK | W_OK | X_OK) != 0) {
			error_at(b, e->line, "cannot use the worktree of '%s', %s: %s",
				 e->branch, shown, strerror(errno));
			e->ok = 0;
		} else if (git_q(&e->gitdir, e->wt, "rev-parse", "--absolute-git-dir", NULL) != 0) {
			error_at(b, e->line, "git cannot open the worktree of '%s': %s", e->branch, shown);
			e->ok = 0;
		}
		free(shown);
	}

	{
		char *spec = xasprintf("%s^{commit}", e->base);
		if (git_q(&out, NULL, "rev-parse", "--verify", "-q", spec, NULL) != 0) {
			error_at(b, e->line, "base '%s' is not a branch or commit", e->base);
			e->ok = 0;
		}
		free(spec);
	}
	if (git_q(&e->base_full, NULL, "rev-parse", "--symbolic-full-name", e->base, NULL) != 0
	    || strchr(e->base_full, '\n')) {
		free(e->base_full);
		e->base_full = xstrdup("");
	}
}

/* Report each dependency cycle once, from its first line in the file. */
static void check_cycles(struct belt *b, int *in_cycle)
{
	size_t i, k;

	for (i = 0; i < b->n; i++) {
		int j = b->e[i].dep;
		for (k = 0; j >= 0 && k < b->n && (size_t)j != i; k++)
			j = b->e[j].dep;
		if ((size_t)j != i)
			continue;
		in_cycle[i] = 1;
		/* Report only from the member that comes first in the file. */
		for (j = b->e[i].dep; (size_t)j != i; j = b->e[j].dep)
			if ((size_t)j < i)
				break;
		if ((size_t)j != i)
			continue;
		{
			char *msg = xstrdup(b->e[i].branch), *t;
			for (j = b->e[i].dep;; j = b->e[j].dep) {
				t = xasprintf("%s -> %s", msg, b->e[j].branch);
				free(msg);
				msg = t;
				if ((size_t)j == i)
					break;
			}
			error_at(b, b->e[i].line, "dependency cycle (X -> Y: X is rebased onto Y): %s", msg);
			for (j = b->e[i].dep; (size_t)j != i; j = b->e[j].dep)
				note_at(b, b->e[j].line, "'%s' is part of the cycle", b->e[j].branch);
			free(msg);
		}
	}
}

/* Execution order: file order, with each branch's base moved before it. */
static void place(struct belt *b, size_t i, int *state, size_t *k)
{
	if (state[i])
		return;
	state[i] = 1;
	if (b->e[i].dep >= 0)
		place(b, (size_t)b->e[i].dep, state, k);
	b->order[(*k)++] = i;
}

void resolve(struct belt *b)
{
	size_t i, j;
	int *in_cycle, *placed;

	load_worktrees();
	load_aliases();

	for (i = 0; i < b->n; i++) {
		struct entry *e = &b->e[i];
		e->ref = xasprintf("refs/heads/%s", e->branch);
		for (j = 0; j < i; j++) {
			if (strcmp(b->e[j].branch, e->branch) == 0) {
				error_at(b, e->line, "branch '%s' is listed twice", e->branch);
				note_at(b, b->e[j].line, "first listed here");
				e->ok = 0;
				break;
			}
		}
		if (e->ok)
			resolve_entry(b, e);
	}

	for (i = 0; i < b->n; i++) {
		struct entry *e = &b->e[i];
		if (!e->base_full)
			continue;
		e->base_name = e->base;
		if (strcmp(e->base_full, e->ref) == 0) {
			error_at(b, e->line, "branch '%s' cannot be rebased onto itself", e->branch);
			e->ok = 0;
			continue;
		}
		for (j = 0; j < b->n; j++) {
			if (j != i && b->e[j].ref && b->e[j].base_full
			    && strcmp(e->base_full, b->e[j].ref) == 0)
				e->dep = (int)j;
		}
		if (!starts_with(e->base_full, "refs/remotes/"))
			continue;
		for (j = 0; j < b->n; j++) {
			if (j != i && ends_with_branch(e->base_full, b->e[j].branch)) {
				warning_at(b, e->line,
					   "'%s' is a remote-tracking branch, so this rebase does not wait for "
					   "or use the rebase of local '%s' on line %d",
					   e->base, b->e[j].branch, b->e[j].line);
			}
		}
		for (j = 0; j < n_aliases; j++) {
			if (strcmp(aliases[j].target, e->base_full) == 0) {
				e->base_name = aliases[j].name;
				break;
			}
		}
	}

	in_cycle = calloc(b->n ? b->n : 1, sizeof *in_cycle);
	placed = calloc(b->n ? b->n : 1, sizeof *placed);
	if (!in_cycle || !placed)
		fatal("out of memory");
	check_cycles(b, in_cycle);
	b->order = xmalloc((b->n ? b->n : 1) * sizeof *b->order);
	j = 0;
	for (i = 0; i < b->n; i++) {
		if (in_cycle[i]) {
			b->e[i].ok = 0;
			placed[i] = 1;
			b->order[j++] = i;
		}
	}
	for (i = 0; i < b->n; i++)
		place(b, i, placed, &j);
	free(in_cycle);
	free(placed);
}

int rebase_in_progress(const struct entry *e)
{
	char *a = xasprintf("%s/rebase-merge", e->gitdir);
	char *m = xasprintf("%s/rebase-apply", e->gitdir);
	int r = dir_exists(a) || dir_exists(m);
	free(a);
	free(m);
	return r;
}

static const char *op_in_progress(const struct entry *e)
{
	static const char *const files[][2] = {
		{ "MERGE_HEAD", "merge" },
		{ "CHERRY_PICK_HEAD", "cherry-pick" },
		{ "REVERT_HEAD", "revert" },
	};
	size_t i;

	if (rebase_in_progress(e))
		return "rebase";
	for (i = 0; i < sizeof files / sizeof files[0]; i++) {
		char *p = xasprintf("%s/%s", e->gitdir, files[i][0]);
		int r = path_exists(p);
		free(p);
		if (r)
			return files[i][1];
	}
	return NULL;
}

static int is_ancestor(const char *a, const char *b)
{
	return git_q(NULL, NULL, "merge-base", "--is-ancestor", a, b, NULL) == 0;
}

static char *join_lines(char *s)
{
	char *p;
	for (p = s; *p; p++)
		if (*p == '\n')
			*p = ' ';
	return s;
}

static void plan_entry(struct belt *b, struct entry *e)
{
	const char *op;
	char *out;

	if (e->status == ST_DONE) {
		e->action = ACT_NONE;
		e->note = "done earlier";
		return;
	}
	if (e->status == ST_STOPPED) {
		if (rebase_in_progress(e)) {
			git_q(&out, e->wt, "diff", "--name-only", "--diff-filter=U", NULL);
			if (*out) {
				char *shown = home_abbrev(e->wt);
				error_at(b, e->line, "'%s' still has unresolved conflicts in %s: %s",
					 e->branch, shown, join_lines(out));
				free(shown);
			}
			free(out);
			e->action = ACT_CONTINUE;
			e->note = xasprintf("%s: continue after the conflicts", e->branch);
			return;
		}
		if (strcmp(e->tip, e->old_tip) != 0) {
			e->status = ST_DONE;
			e->action = ACT_NONE;
			e->note = "finished outside git-belt";
			return;
		}
		/* Aborted: start it again. */
	}

	if ((op = op_in_progress(e)) != NULL) {
		char *shown = home_abbrev(e->wt);
		error_at(b, e->line, "a %s is already in progress in %s (branch '%s')", op, shown, e->branch);
		free(shown);
		return;
	}
	if (git_q(&out, e->wt, "--no-optional-locks", "status", "--porcelain",
		  "--untracked-files=no", NULL) != 0 || *out) {
		char *shown = home_abbrev(e->wt);
		error_at(b, e->line, "%s has uncommitted changes (branch '%s')", shown, e->branch);
		free(shown);
	}
	free(out);

	if (e->dep >= 0) {
		const struct entry *d = &b->e[e->dep];
		int moving = !d->ok || d->action != ACT_NONE;

		if (!d->ok || !d->old_tip) {
			e->action = ACT_REBASE;
			e->note = "";
			return;
		}
		if (!moving && is_ancestor(d->tip, e->tip)) {
			e->status = ST_DONE;
			e->action = ACT_NONE;
			e->note = "already up to date";
		} else if (is_ancestor(d->old_tip, e->tip)) {
			e->action = ACT_ONTO;
			e->note = xasprintf("%s, stacked on %s", e->branch, d->branch);
		} else {
			e->action = ACT_REBASE;
			e->note = xasprintf("%s onto %s (not stacked on its current tip)",
					    e->branch, d->branch);
		}
		return;
	}

	{
		char *spec = xasprintf("%s^{commit}", e->base), *base;
		int r = git_q(&base, NULL, "rev-parse", "--verify", "-q", spec, NULL);
		free(spec);
		if (r == 0 && is_ancestor(base, e->tip)) {
			e->status = ST_DONE;
			e->action = ACT_NONE;
			e->note = "already up to date";
		} else {
			const char *remote = starts_with(e->base_full, "refs/remotes/")
				? e->base_full + 13 : NULL;
			e->action = ACT_REBASE;
			if (remote && strcmp(remote, e->base_name) != 0)
				e->note = xasprintf("%s onto %s (-> %s)", e->branch, e->base_name, remote);
			else
				e->note = xasprintf("%s onto %s", e->branch, e->base_name);
		}
		free(base);
	}
}

void plan(struct belt *b)
{
	size_t k;

	for (k = 0; k < b->n; k++) {
		struct entry *e = &b->e[b->order[k]];
		if (!e->ok)
			continue;
		if (!e->old_tip) {
			e->old_tip = xstrdup(e->tip);
			e->status = ST_PENDING;
		}
		plan_entry(b, e);
	}
}

char **command_for(const struct belt *b, const struct entry *e)
{
	char **argv = xmalloc(6 * sizeof *argv);
	int n = 0;

	argv[n++] = "rebase";
	switch (e->action) {
	case ACT_REBASE:
		argv[n++] = e->dep >= 0 ? b->e[e->dep].branch : e->base_name;
		break;
	case ACT_ONTO:
		argv[n++] = "--onto";
		argv[n++] = b->e[e->dep].branch;
		argv[n++] = b->e[e->dep].old_tip;
		break;
	case ACT_CONTINUE:
		argv[n++] = "--continue";
		break;
	case ACT_NONE:
		break;
	}
	argv[n] = NULL;
	return argv;
}

static int is_object_id(const char *s)
{
	size_t n = strspn(s, "0123456789abcdef");
	return s[n] == '\0' && (n == 40 || n == 64);
}

/* "git -C ~/worktrees/wt3 rebase --onto myfeature 1a2b3c4d5e" */
char *command_display(const struct entry *e, char **argv)
{
	char *shown = home_abbrev(e->wt), *s, *t;
	int i;

	s = xasprintf("git -C %s", shown);
	for (i = 0; argv[i]; i++) {
		if (is_object_id(argv[i]))
			t = xasprintf("%s %.10s", s, argv[i]);
		else
			t = xasprintf("%s %s", s, argv[i]);
		free(s);
		s = t;
	}
	free(shown);
	return s;
}

void print_queue(const struct belt *b)
{
	size_t k, width = 0, n_run = 0, n_idle = 0;
	char **lines = xmalloc((b->n ? b->n : 1) * sizeof *lines);
	char *repo = home_abbrev(b->repo);

	for (k = 0; k < b->n; k++) {
		const struct entry *e = &b->e[b->order[k]];
		lines[k] = NULL;
		if (e->action == ACT_NONE) {
			n_idle++;
			continue;
		}
		lines[k] = command_display(e, command_for(b, e));
		if (strlen(lines[k]) > width)
			width = strlen(lines[k]);
		n_run++;
	}

	printf("Command queue for %s:\n\n", repo);
	if (!n_run)
		printf("  (nothing to run)\n");
	for (k = 0; k < b->n; k++) {
		if (lines[k])
			printf("  %-*s   # %s\n", (int)width, lines[k], b->e[b->order[k]].note);
	}
	if (n_idle) {
		printf("\nNothing to run for:\n\n");
		for (k = 0; k < b->n; k++) {
			const struct entry *e = &b->e[b->order[k]];
			if (e->action == ACT_NONE)
				printf("  %s (%s)\n", e->branch, e->note);
		}
	}
	printf("\n");
	free(repo);
	for (k = 0; k < b->n; k++)
		free(lines[k]);
	free(lines);
}
