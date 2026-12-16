/* Running git as a child process. git-belt never touches the repository
 * itself: every read and every rebase goes through the user's own git, so
 * their configuration (signing, hooks, editors) applies unchanged. */
#include "belt.h"

#include <errno.h>
#include <fcntl.h>
#include <stdarg.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/types.h>
#include <sys/wait.h>
#include <unistd.h>

#define MAX_ARGS 32

static int wait_child(pid_t pid)
{
	int st;

	while (waitpid(pid, &st, 0) < 0) {
		if (errno != EINTR)
			fatal("waitpid: %s", strerror(errno));
	}
	if (WIFEXITED(st))
		return WEXITSTATUS(st);
	if (WIFSIGNALED(st))
		return 128 + WTERMSIG(st);
	return 255;
}

/* argv[0] is "git"; optional "-C dir" follows. */
static void build_argv(const char **argv, const char *dir, va_list ap)
{
	int n = 0;
	const char *a;

	argv[n++] = "git";
	if (dir) {
		argv[n++] = "-C";
		argv[n++] = dir;
	}
	while ((a = va_arg(ap, const char *)) != NULL) {
		if (n >= MAX_ARGS - 1)
			fatal("internal: too many git arguments");
		argv[n++] = a;
	}
	argv[n] = NULL;
}

int git_q(char **out, const char *dir, ...)
{
	const char *argv[MAX_ARGS];
	va_list ap;
	int fds[2] = { -1, -1 };
	pid_t pid;
	char *buf = NULL;
	size_t len = 0, cap = 0;

	va_start(ap, dir);
	build_argv(argv, dir, ap);
	va_end(ap);

	if (out && pipe(fds) < 0)
		fatal("pipe: %s", strerror(errno));
	pid = fork();
	if (pid < 0)
		fatal("fork: %s", strerror(errno));
	if (pid == 0) {
		int null = open("/dev/null", O_RDWR);
		if (null >= 0) {
			dup2(null, STDIN_FILENO);
			dup2(null, STDERR_FILENO);
			if (!out)
				dup2(null, STDOUT_FILENO);
		}
		if (out) {
			dup2(fds[1], STDOUT_FILENO);
			close(fds[0]);
			close(fds[1]);
		}
		execvp("git", (char *const *)argv);
		_exit(127);
	}
	if (out) {
		close(fds[1]);
		for (;;) {
			ssize_t r;
			if (cap - len < 4096) {
				cap = cap ? cap * 2 : 8192;
				buf = xrealloc(buf, cap);
			}
			r = read(fds[0], buf + len, cap - len - 1);
			if (r < 0 && errno == EINTR)
				continue;
			if (r <= 0)
				break;
			len += (size_t)r;
		}
		close(fds[0]);
		if (!buf)
			buf = xmalloc(1);
		while (len > 0 && (buf[len - 1] == '\n' || buf[len - 1] == '\r'))
			len--;
		buf[len] = '\0';
		*out = buf;
	}
	return wait_child(pid);
}

int git_tty(const char *dir, char *const args[], int no_editor)
{
	const char *argv[MAX_ARGS];
	int n = 0, i;
	pid_t pid;

	argv[n++] = "git";
	argv[n++] = "-C";
	argv[n++] = dir;
	for (i = 0; args[i]; i++) {
		if (n >= MAX_ARGS - 1)
			fatal("internal: too many git arguments");
		argv[n++] = args[i];
	}
	argv[n] = NULL;

	fflush(stdout);
	fflush(stderr);
	pid = fork();
	if (pid < 0)
		fatal("fork: %s", strerror(errno));
	if (pid == 0) {
		/* "rebase --continue" would otherwise open an editor for the
		 * commit message; the original message is kept instead. */
		if (no_editor)
			setenv("GIT_EDITOR", "true", 1);
		execvp("git", (char *const *)argv);
		fprintf(stderr, "git-belt: cannot run git: %s\n", strerror(errno));
		_exit(127);
	}
	return wait_child(pid);
}
