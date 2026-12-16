# git-belt

Rebase many worktree branches after one confirmation. Branches stacked on other
branches in the same file are rebased after their base, with `--onto`.

```
# cmds.txt
rebase mynext    myfeature  # wt3
rebase myfeature latest     # wt4
```

```
git-belt -n -F cmds.txt   # check the file and show the queue
git-belt -F cmds.txt      # show the queue, press y to run it
```

Build, test and install (to `~/.local` unless a prefix is given):

```
cmake -S . -B build
cmake --build build
(cd build && ctest)
cmake --install build                    # or: --prefix /usr/local
```

POSIX only (macOS, Linux, BSD); needs git 2.15 or later at run time. Full
documentation: `man git-belt` (or `man ./man/git-belt.1`).
