/* The single-key confirmation prompt. */
#include "belt.h"

#include <stdio.h>
#include <string.h>
#include <termios.h>
#include <unistd.h>

#define KEY_ESC 0x1b
#define KEY_CTRL_C 0x03
#define KEY_CTRL_D 0x04

/* Returns 1 for yes, 0 for no. Standard input must be a terminal. */
int confirm(const char *help)
{
	struct termios saved, raw;
	int answer = -1;

	if (tcgetattr(STDIN_FILENO, &saved) != 0)
		fatal("cannot read the terminal settings");
	raw = saved;
	/* No line buffering, no echo, and Ctrl-C arrives as a key (meaning
	 * "no") rather than a signal, so the terminal is always restored. */
	raw.c_lflag &= ~(tcflag_t)(ICANON | ECHO | ISIG);
	raw.c_cc[VMIN] = 1;
	raw.c_cc[VTIME] = 0;
	if (tcsetattr(STDIN_FILENO, TCSANOW, &raw) != 0)
		fatal("cannot set the terminal to read a key");

	while (answer < 0) {
		unsigned char c;
		ssize_t r;

		printf("Proceed?\n[y] Yes  [n,esc] No  [?,h] Help ");
		fflush(stdout);
		r = read(STDIN_FILENO, &c, 1);
		if (r <= 0) {
			answer = 0;
			break;
		}
		printf("\n");
		switch (c) {
		case 'y': case 'Y':
			answer = 1;
			break;
		case 'n': case 'N': case 'q': case KEY_ESC: case KEY_CTRL_C: case KEY_CTRL_D:
			answer = 0;
			break;
		case '?': case 'h': case 'H':
			printf("\n%s\n", help);
			break;
		default:
			printf("Press y, n or ?.\n");
			break;
		}
	}
	/* Drop the rest of an escape sequence (an arrow key, say) so it does
	 * not reach the commands that run next. */
	tcflush(STDIN_FILENO, TCIFLUSH);
	tcsetattr(STDIN_FILENO, TCSANOW, &saved);
	printf("\n");
	return answer;
}
