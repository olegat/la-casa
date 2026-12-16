/* git-belt: run a queue of rebases across worktrees after one confirmation. */
#ifndef GIT_BELT_H
#define GIT_BELT_H

#include <stddef.h>
#include <stdint.h>

/* Exit codes, documented in git-belt(1). */
enum {
	EXIT_OK = 0,         /* everything finished (or nothing to do) */
	EXIT_ERRORS = 1,     /* usage, file or check errors: nothing was run */
	EXIT_INCOMPLETE = 2, /* some commands ran, some stopped or were skipped */
	EXIT_DECLINED = 3    /* the user answered no at the prompt */
};

enum status { ST_PENDING, ST_STOPPED, ST_DONE, ST_FAILED, ST_SKIPPED };

enum action {
	ACT_NONE,     /* nothing to run: done earlier, or already up to date */
	ACT_REBASE,   /* git rebase <base> */
	ACT_ONTO,     /* git rebase --onto <dep branch> <dep old tip> */
	ACT_CONTINUE  /* git rebase --continue */
};

struct entry {
	int line;
	char *branch;      /* as written: a local branch name */
	char *base;        /* as written */
	int ok;            /* parsed and resolved without errors */

	char *ref;         /* refs/heads/<branch> */
	char *tip;         /* current tip of the branch */
	char *wt;          /* worktree path the branch is checked out in */
	char *gitdir;      /* that worktree's own git dir */
	char *base_full;   /* symbolic full name of base, "" for a bare commit */
	char *base_name;   /* name used in the command (may be a symref alias) */
	int dep;           /* index of the entry that rebases the base, or -1 */

	char *old_tip;     /* tip before the belt started (from the state file) */
	enum status status;
	enum action action;
	const char *note;  /* shown beside the command in the queue */
};

struct belt {
	const char *file_arg; /* -F as given */
	char *file;           /* absolute path */
	char *state_path;     /* <file>.belt-state */
	char *repo;           /* absolute path of the repository directory */
	uint64_t hash;        /* of the command file */
	struct entry *e;
	size_t n;
	size_t *order;        /* execution order (indices into e) */
};

/* util.c */
void *xmalloc(size_t n);
void *xrealloc(void *p, size_t n);
char *xstrdup(const char *s);
char *xasprintf(const char *fmt, ...);
char *home_abbrev(const char *path);
uint64_t fnv1a(const void *data, size_t len);
int edit_distance(const char *a, const char *b);
int starts_with(const char *s, const char *prefix);
int dir_exists(const char *path);
int path_exists(const char *path);

/* diag.c */
extern int n_errors, n_warnings;
void error_at(const struct belt *b, int line, const char *fmt, ...);
void warning_at(const struct belt *b, int line, const char *fmt, ...);
void note_at(const struct belt *b, int line, const char *fmt, ...);
void fatal(const char *fmt, ...);

/* git.c */
/* Run git with a NULL-terminated argument list, in dir (NULL: current dir).
 * Standard output goes to *out (trailing newlines trimmed) when out is not
 * NULL; standard error is discarded. Returns git's exit status. */
int git_q(char **out, const char *dir, ...);
/* Run git with the terminal attached. Returns git's exit status. */
int git_tty(const char *dir, char *const args[], int no_editor);

/* parse.c */
void parse_file(struct belt *b);

/* plan.c */
void resolve(struct belt *b);
void plan(struct belt *b);
void print_queue(const struct belt *b);
char **command_for(const struct belt *b, const struct entry *e);
char *command_display(const struct entry *e, char **argv);
int rebase_in_progress(const struct entry *e);

/* state.c */
int state_load(struct belt *b);
void state_save(const struct belt *b);
const char *status_name(enum status s);

/* prompt.c */
int confirm(const char *help);

#endif
