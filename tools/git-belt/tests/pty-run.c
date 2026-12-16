/* Test helper: run a command on a pseudo-terminal and answer its prompts.
 *
 *     pty-run KEYS COMMAND [ARGS...]
 *
 * Each time the output shows "Proceed?", the next character of KEYS is typed.
 * The command's output is copied to standard output, and pty-run exits with
 * the command's exit status. Gives up after 60 seconds. */
#include <errno.h>
#include <fcntl.h>
#include <signal.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/wait.h>
#include <unistd.h>

static const char trigger[] = "Proceed?";

int main(int argc, char **argv)
{
	const char *keys;
	char *slave_name;
	int master, st;
	size_t sent = 0, seen = 0, tail_len = 0;
	char tail[sizeof trigger * 2 + 4096];
	pid_t pid;

	if (argc < 3) {
		fprintf(stderr, "usage: pty-run KEYS COMMAND [ARGS...]\n");
		return 2;
	}
	keys = argv[1];
	master = posix_openpt(O_RDWR | O_NOCTTY);
	if (master < 0 || grantpt(master) != 0 || unlockpt(master) != 0
	    || !(slave_name = ptsname(master))) {
		perror("pty-run: pseudo-terminal");
		return 2;
	}
	pid = fork();
	if (pid < 0) {
		perror("pty-run: fork");
		return 2;
	}
	if (pid == 0) {
		int slave;
		setsid();
		slave = open(slave_name, O_RDWR);
		if (slave < 0) {
			perror("pty-run: open slave");
			_exit(2);
		}
		dup2(slave, 0);
		dup2(slave, 1);
		dup2(slave, 2);
		if (slave > 2)
			close(slave);
		close(master);
		execvp(argv[2], argv + 2);
		perror("pty-run: exec");
		_exit(127);
	}
	alarm(60);
	for (;;) {
		char buf[4096];
		ssize_t r = read(master, buf, sizeof buf);
		char *p;

		if (r < 0 && errno == EINTR)
			continue;
		if (r <= 0)
			break; /* EIO once the child has closed the terminal */
		fwrite(buf, 1, (size_t)r, stdout);
		fflush(stdout);

		/* Count prompts, including one split across reads. */
		memcpy(tail + tail_len, buf, (size_t)r);
		tail_len += (size_t)r;
		tail[tail_len] = '\0';
		for (p = tail; (p = strstr(p, trigger)) != NULL && (size_t)(p - tail) < tail_len; p++)
			seen++;
		if (tail_len >= sizeof trigger - 1) {
			size_t keep = sizeof trigger - 2;
			memmove(tail, tail + tail_len - keep, keep);
			tail_len = keep;
		}
		tail[tail_len] = '\0';
		while (sent < seen && keys[sent]) {
			if (write(master, &keys[sent], 1) != 1) {
				perror("pty-run: write");
				return 2;
			}
			sent++;
		}
	}
	if (waitpid(pid, &st, 0) < 0) {
		perror("pty-run: waitpid");
		return 2;
	}
	return WIFEXITED(st) ? WEXITSTATUS(st) : 128 + WTERMSIG(st);
}
