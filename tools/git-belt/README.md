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

Build, test and install (to `~/.local` unless a prefix is given). The
recommended generator is Ninja Multi-Config, which builds every configuration
from one build directory:

```
cmake -S . -B build -G "Ninja Multi-Config"
cmake --build build --config Release
ctest --test-dir build -C Release
cmake --install build --config Release   # or add: --prefix /usr/local
```

Any other generator works too; with a single-config one such as the default
Makefiles, drop the `--config` and `-C` arguments.

POSIX only (macOS, Linux, BSD); needs git 2.15 or later at run time. Full
documentation: `man git-belt` (or `man ./man/git-belt.1`).
