/* Compiler-style diagnostics: "FILE:LINE: error: message". */
#include "belt.h"

#include <stdarg.h>
#include <stdio.h>
#include <stdlib.h>

int n_errors, n_warnings;

static void vdiag(const struct belt *b, int line, const char *level,
		  const char *fmt, va_list ap)
{
	fflush(stdout);
	if (b && line > 0)
		fprintf(stderr, "%s:%d: %s: ", b->file_arg, line, level);
	else
		fprintf(stderr, "git-belt: %s: ", level);
	vfprintf(stderr, fmt, ap);
	fputc('\n', stderr);
}

void error_at(const struct belt *b, int line, const char *fmt, ...)
{
	va_list ap;
	va_start(ap, fmt);
	vdiag(b, line, "error", fmt, ap);
	va_end(ap);
	n_errors++;
}

void warning_at(const struct belt *b, int line, const char *fmt, ...)
{
	va_list ap;
	va_start(ap, fmt);
	vdiag(b, line, "warning", fmt, ap);
	va_end(ap);
	n_warnings++;
}

void note_at(const struct belt *b, int line, const char *fmt, ...)
{
	va_list ap;
	va_start(ap, fmt);
	vdiag(b, line, "note", fmt, ap);
	va_end(ap);
}

void fatal(const char *fmt, ...)
{
	va_list ap;
	va_start(ap, fmt);
	vdiag(NULL, 0, "fatal", fmt, ap);
	va_end(ap);
	exit(EXIT_ERRORS);
}
