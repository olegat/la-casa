#!/bin/sh
# Tests for git-belt. Each case builds throwaway repositories in WORKDIR.
#
#     run-tests.sh GIT_BELT PTY_RUN WORKDIR CASE
#
# The tests run with an empty git configuration, so the user's signing keys,
# hooks and aliases are never used.
set -eu

BELT=$1
PTY=$2
W=$3
CASE=$4

rm -rf "$W"
mkdir -p "$W"
W=$(cd "$W" && pwd -P)

export HOME="$W"
# The build folder may itself be inside a repository; never look above $W.
export GIT_CEILING_DIRECTORIES="$(dirname "$W")"
export GIT_CONFIG_GLOBAL=/dev/null GIT_CONFIG_NOSYSTEM=1
export GIT_AUTHOR_NAME=Test GIT_AUTHOR_EMAIL=test@example.invalid
export GIT_COMMITTER_NAME=Test GIT_COMMITTER_EMAIL=test@example.invalid
# Fails loudly if git-belt lets "rebase --continue" open an editor.
export GIT_EDITOR=false
unset GIT_DIR GIT_WORK_TREE GIT_INDEX_FILE 2>/dev/null || true

R="$W/repo"

fail() {
	echo "FAIL ($CASE): $*" >&2
	exit 1
}

# expect_exit STATUS COMMAND...: run, keep the output in $W/out, check status.
expect_exit() {
	want=$1
	shift
	set +e
	"$@" >"$W/out" 2>&1
	got=$?
	set -e
	echo "\$ $*"
	cat "$W/out"
	[ "$got" = "$want" ] || fail "exit status $got, wanted $want: $*"
}

expect_out() {
	grep -F -e "$1" "$W/out" >/dev/null || fail "output lacks: $1"
}

expect_no_out() {
	if grep -F -e "$1" "$W/out" >/dev/null; then fail "output has: $1"; fi
}

# Line number of the first output line containing a string.
line_of() {
	grep -n -F -e "$1" "$W/out" | head -n 1 | cut -d: -f1
}

same() {
	[ "$(git -C "$R" rev-parse "$1")" = "$(git -C "$R" rev-parse "$2")" ] || fail "$1 is not $2"
}

refs() {
	git -C "$R" for-each-ref --format='%(refname) %(objectname)'
}

commit() { # commit DIR FILE CONTENT
	printf '%s\n' "$3" >"$1/$2"
	git -C "$1" add "$2"
	git -C "$1" commit -q -m "$2: $3"
}

# An upstream repository, and a clone whose 'latest' is a symbolic ref to
# origin/latest, as in the author's own clones.
setup() {
	git init -q -b latest "$W/up"
	commit "$W/up" base.txt base
	git clone -q "$W/up" "$R"
	git -C "$R" checkout -q --detach
	git -C "$R" branch -q -D latest
	git -C "$R" symbolic-ref refs/heads/latest refs/remotes/origin/latest
	mkdir "$W/worktrees"
}

feature() { # feature NAME BASE: a worktree on a new branch
	git -C "$R" worktree add -q -b "$1" "$W/worktrees/$1" "$2"
}

upstream() { # upstream FILE CONTENT: move origin/latest
	commit "$W/up" "$1" "$2"
	git -C "$R" fetch -q
}

short() {
	git -C "$R" rev-parse "$1" | cut -c1-10
}

case_usage() {
	expect_exit 0 "$BELT" --help
	expect_out "usage: git-belt"
	expect_exit 0 "$BELT" --version
	expect_out "git-belt 0.1.0"
	expect_exit 1 "$BELT"
	expect_out "-F FILE is required"
	expect_exit 1 "$BELT" --bogus
	expect_out "unknown option '--bogus'"
	expect_exit 1 "$BELT" -F
	expect_out "-F needs an argument"
	expect_exit 1 "$BELT" -F "$W/missing.txt"
	expect_out "cannot open"
	printf 'rebase a b\n' >"$W/cmds"
	cd "$W"
	expect_exit 1 "$BELT" -F cmds
	expect_out "not a git repository"
}

case_comments() {
	setup
	feature 'fix#1' latest
	feature other latest
	upstream c.txt up
	{
		printf '# a whole-line comment\n\n'
		printf '\trebase   fix#1\tlatest   # wt: tabs and spaces mixed\n'
		printf 'rebase other latest#not-a-comment-start\r\n'
		printf '   # indented comment\n'
	} >"$W/cmds"
	cd "$R"
	# "latest#not-a-comment-start" is one field: the '#' follows no space.
	expect_exit 1 "$BELT" -n -F "$W/cmds"
	expect_out "cmds:4: error: base 'latest#not-a-comment-start' is not a branch or commit"
	{
		printf '\trebase   fix#1\tlatest   # wt: tabs and spaces mixed\n'
		printf 'rebase other latest\r\n'
	} >"$W/cmds"
	expect_exit 0 "$BELT" -n -F "$W/cmds"
	expect_out "git -C ~/worktrees/fix#1 rebase latest"
	expect_out "# fix#1 onto latest (-> origin/latest)"
	expect_out "git -C ~/worktrees/other rebase latest"
}

case_errors() {
	setup
	for b in badbase dirty cyc1 cyc2 self dup busy gone; do feature $b latest; done
	git -C "$R" branch notcheckedout latest
	echo changed >"$W/worktrees/dirty/base.txt"
	mkdir "$(git -C "$W/worktrees/busy" rev-parse --absolute-git-dir)/rebase-merge"
	rm -rf "$W/worktrees/gone"
	upstream c.txt up
	cat >"$W/cmds" <<-'EOF'
	rebase nosuch latest
	rebase badbase nosuchbase
	rebasee badbase latest
	rebase dirty
	rebase notcheckedout latest
	rebase latest dirty
	rebase cyc1 cyc2
	rebase cyc2 cyc1
	rebase self self
	rebase dup latest
	rebase dup latest
	rebase busy latest
	rebase gone latest
	rebase dirty latest
	frobnicate a b
	EOF
	refs >"$W/before"
	cd "$R"
	expect_exit 1 "$BELT" -F "$W/cmds"
	expect_out "cmds:1: error: no local branch 'nosuch'"
	expect_out "cmds:2: error: base 'nosuchbase' is not a branch or commit"
	expect_out "cmds:3: error: unknown command 'rebasee'; did you mean 'rebase'?"
	expect_out "cmds:4: error: 'rebase' takes 2 arguments, BRANCH and BASE; got 1"
	expect_out "cmds:5: error: branch 'notcheckedout' is not checked out in any worktree"
	expect_out "cmds:6: error: 'latest' is a symbolic ref to 'refs/remotes/origin/latest'"
	expect_out "cmds:7: error: dependency cycle (X -> Y: X is rebased onto Y): cyc1 -> cyc2 -> cyc1"
	expect_out "cmds:8: note: 'cyc2' is part of the cycle"
	expect_out "cmds:9: error: branch 'self' cannot be rebased onto itself"
	expect_out "cmds:11: error: branch 'dup' is listed twice"
	expect_out "cmds:10: note: first listed here"
	expect_out "cmds:12: error: a rebase is already in progress in ~/worktrees/busy (branch 'busy')"
	expect_out "cmds:13: error: the worktree of 'gone' is missing: ~/worktrees/gone"
	expect_out "cmds:14: error: ~/worktrees/dirty has uncommitted changes (branch 'dirty')"
	expect_out "cmds:15: error: unknown command 'frobnicate'"
	expect_no_out "'frobnicate'; did you mean"
	expect_out "git-belt: 13 errors; nothing was run."
	expect_no_out "Command queue"
	refs >"$W/after"
	cmp -s "$W/before" "$W/after" || fail "refs changed"
	[ ! -e "$W/cmds.belt-state" ] || fail "state file written"
}

stack_setup() {
	setup
	feature myfeature latest
	commit "$W/worktrees/myfeature" a.txt a
	feature mynext myfeature
	commit "$W/worktrees/mynext" b.txt b
	upstream c.txt up
	# Listed child first: git-belt must order the parent first.
	cat >"$W/cmds" <<-'EOF'
	rebase mynext    myfeature  # wt mynext
	rebase myfeature latest     # wt myfeature
	EOF
	cd "$R"
}

case_dry_run_stack() {
	stack_setup
	refs >"$W/before"
	expect_exit 0 "$BELT" -n -F "$W/cmds"
	parent=$(line_of "git -C ~/worktrees/myfeature rebase latest")
	child=$(line_of "git -C ~/worktrees/mynext rebase --onto myfeature $(short myfeature)")
	[ -n "$parent" ] && [ -n "$child" ] || fail "commands missing"
	[ "$parent" -lt "$child" ] || fail "stacked branch queued before its base"
	expect_out "# mynext, stacked on myfeature"
	expect_no_out "Proceed?"
	refs >"$W/after"
	cmp -s "$W/before" "$W/after" || fail "refs changed"
	[ ! -e "$W/cmds.belt-state" ] || fail "state file written"
}

case_symref_alias() {
	setup
	feature myfeature latest
	upstream c.txt up
	printf 'rebase myfeature origin/latest\n' >"$W/cmds"
	cd "$R"
	expect_exit 0 "$BELT" -n -F "$W/cmds"
	expect_out "git -C ~/worktrees/myfeature rebase latest"
	expect_out "# myfeature onto latest (-> origin/latest)"
}

case_remote_warning() {
	setup
	feature myfeature latest
	commit "$W/worktrees/myfeature" a.txt a
	git -C "$R" push -q origin myfeature
	feature mynext myfeature
	upstream c.txt up
	printf 'rebase myfeature latest\nrebase mynext origin/myfeature\n' >"$W/cmds"
	cd "$R"
	expect_exit 0 "$BELT" -n -F "$W/cmds"
	expect_out "cmds:2: warning: 'origin/myfeature' is a remote-tracking branch, so this rebase does not wait for or use the rebase of local 'myfeature' on line 1"
}

case_run_stack() {
	stack_setup
	expect_exit 0 "$PTY" y "$BELT" -F "$W/cmds"
	expect_out "==> git -C ~/worktrees/myfeature rebase latest"
	expect_out "All 2 finished."
	same myfeature~1 origin/latest
	same mynext~1 myfeature
	[ "$(git -C "$R" rev-list --count origin/latest..mynext)" = 2 ] || fail "mynext has stray commits"
	[ ! -e "$W/cmds.belt-state" ] || fail "state file left behind"
}

case_decline() {
	stack_setup
	refs >"$W/before"
	expect_exit 3 "$PTY" n "$BELT" -F "$W/cmds"
	expect_out "Nothing was run."
	expect_exit 3 "$PTY" "?x$(printf '\033')" "$BELT" -F "$W/cmds"
	expect_out "run the commands now, one at a time"
	expect_out "Press y, n or ?."
	refs >"$W/after"
	cmp -s "$W/before" "$W/after" || fail "refs changed"
	[ ! -e "$W/cmds.belt-state" ] || fail "state file written"
}

case_needs_terminal() {
	stack_setup
	expect_exit 1 "$BELT" -F "$W/cmds" </dev/null
	expect_out "the confirmation needs a terminal"
}

case_up_to_date() {
	setup
	feature myfeature latest
	commit "$W/worktrees/myfeature" a.txt a
	feature mynext myfeature
	printf 'rebase mynext myfeature\nrebase myfeature latest\n' >"$W/cmds"
	cd "$R"
	expect_exit 0 "$BELT" -F "$W/cmds" </dev/null
	expect_out "(nothing to run)"
	expect_out "myfeature (already up to date)"
	expect_out "mynext (already up to date)"
	expect_out "Nothing to do."
}

conflict_setup() {
	setup
	feature myfeature latest
	commit "$W/worktrees/myfeature" a.txt a
	feature clash latest
	commit "$W/worktrees/clash" c.txt mine
	feature onclash clash
	commit "$W/worktrees/onclash" d.txt d
	feature other latest
	commit "$W/worktrees/other" e.txt e
	upstream c.txt theirs
	cat >"$W/cmds" <<-'EOF'
	rebase myfeature latest
	rebase onclash   clash
	rebase clash     latest
	rebase other     latest
	EOF
	cd "$R"
}

case_conflict_continue() {
	conflict_setup
	old_clash=$(git -C "$R" rev-parse clash)
	old_onclash=$(git -C "$R" rev-parse onclash)
	expect_exit 2 "$PTY" y "$BELT" -F "$W/cmds"
	expect_out "stopped  clash: resolve the conflicts in ~/worktrees/clash and stage them"
	expect_out "waiting  onclash: needs clash first"
	expect_out "git-belt --continue -F ~/cmds"
	same myfeature~1 origin/latest
	same other~1 origin/latest
	same onclash "$old_onclash"
	grep -F "entry	clash	$old_clash	stopped" "$W/cmds.belt-state" >/dev/null || fail "state lacks clash"
	grep -F "entry	onclash	$old_onclash	skipped" "$W/cmds.belt-state" >/dev/null || fail "state lacks onclash"

	expect_exit 1 "$BELT" -F "$W/cmds"
	expect_out "holds an unfinished run"
	expect_exit 1 "$BELT" --continue -n -F "$W/cmds"
	expect_out "cmds:3: error: 'clash' still has unresolved conflicts in ~/worktrees/clash: c.txt"

	echo merged >"$W/worktrees/clash/c.txt"
	git -C "$W/worktrees/clash" add c.txt
	expect_exit 0 "$BELT" --continue -n -F "$W/cmds"
	expect_out "git -C ~/worktrees/clash rebase --continue"
	expect_out "git -C ~/worktrees/onclash rebase --onto clash $(echo "$old_clash" | cut -c1-10)"
	expect_out "myfeature (done earlier)"
	expect_no_out "worktrees/other rebase"

	expect_exit 0 "$PTY" y "$BELT" --continue -F "$W/cmds"
	expect_out "All 4 finished."
	same clash~1 origin/latest
	same onclash~1 clash
	[ "$(git -C "$R" show clash:c.txt)" = merged ] || fail "resolution lost"
	[ ! -e "$W/cmds.belt-state" ] || fail "state file left behind"
}

case_state_guards() {
	conflict_setup
	expect_exit 1 "$BELT" --continue -F "$W/cmds"
	expect_out "there is no unfinished run to continue"
	expect_exit 2 "$PTY" y "$BELT" -F "$W/cmds"

	# Aborting the stopped rebase by hand: --continue starts it again.
	git -C "$W/worktrees/clash" rebase --abort
	expect_exit 0 "$BELT" --continue -n -F "$W/cmds"
	expect_out "git -C ~/worktrees/clash rebase latest"

	# The command file must not change under a run.
	cp "$W/cmds" "$W/cmds.orig"
	echo "# edited" >>"$W/cmds"
	expect_exit 1 "$BELT" --continue -n -F "$W/cmds"
	expect_out "has changed since the run began"
	cp "$W/cmds.orig" "$W/cmds"

	echo "garbage" >>"$W/cmds.belt-state"
	expect_exit 1 "$BELT" --continue -n -F "$W/cmds"
	expect_out "unknown line; delete the file to start over"
}

case_option_C() {
	stack_setup
	cd "$W"
	expect_exit 0 "$BELT" -C repo -F ../cmds -n
	expect_out "Command queue for ~/repo:"
	expect_exit 1 "$BELT" -C nowhere -F cmds -n
	expect_out "cannot change to 'nowhere'"
}

"case_$CASE"
echo "PASS ($CASE)"
