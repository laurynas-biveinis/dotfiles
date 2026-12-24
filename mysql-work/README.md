# My MySQL Development Tools

## Tool configuration

- [clangd](https://github.com/laurynas-biveinis/dotfiles/blob/master/mysql-work/vilniusdb/.clangd):
  I am so glad C++ finally got universal IDE tooling and
  [clangd](https://clangd.llvm.org) is very useful for MySQL development.
- [Emacs](https://github.com/laurynas-biveinis/dotfiles/blob/master/mysql-work/vilniusdb/.dir-locals.el):
  my primary Emacs config is
  [elsewhere](https://github.com/laurynas-biveinis/dotfiles/tree/master/emacs/.emacs.d),
  while this is a directory-local config that takes effect in the source trees.
  It prevents creating spurious `.ispell.dict` files, sets the C++ style to
  Google, and makes [Magit](https://magit.vc)
  ([magit-todos](https://github.com/alphapapa/magit-todos) actually) exclude 3rd
  party todo comments.
- [cpplint](https://github.com/laurynas-biveinis/dotfiles/blob/master/mysql-work/vilniusdb/CPPLINT.cfg):
  [cpplint](https://github.com/cpplint/cpplint) is still marginally useful with
  MySQL sources.

I symlink these into the parent directory of all the source trees.

## Could be useful to you

- [patch2testlist](https://github.com/laurynas-biveinis/dotfiles/blob/master/mysql-work/usr/bin/patch2testlist):
  for a given patch, print a list of MTR tests to run to cover the test changes
  in the patch. Introduced in its [own blog
  post](https://of-code.blogspot.com/2024/01/introducing-patch2testlist-for-mysql.html).
  Unlike the scripts below, `patch2testlist` is standalone and works without the
  Zsh utility functions.

## Useful to me

- [mysql-work.sh](https://github.com/laurynas-biveinis/dotfiles/blob/master/mysql-work/.zsh.d/rc/mysql-work.sh):
  a Zsh initialization script that defines option presets and helper functions
  to configure, build, and test various MySQL versions on macOS and Linux.
  For example, from a build directory, `cmake .. "${MY8037D[@]}"` passes the
  options for a debug build of MySQL 8.0.37. The `mysql_build` function will
  configure and build a given tree, and `rmtr` will incrementally build and run
  MTR tests with libeatmydata. This script adds various warning disable flags so
  that older unpatched trees can be built with newer compilers within reason. It
  also absorbs bug workarounds and complications related to build environments.
  For example, different MySQL versions need both OpenSSL 1.1 and 3 installed,
  which in turn results in build issues if both versions are present
  simultaneously. On macOS, MySQL 8.0.18–8.0.32 builds need an installed
  `openssl@1.1` keg under the Homebrew prefix: the 8.0.18–8.0.28 presets pin it,
  and 8.0.29–8.0.32 builds hint it themselves.
  This script is not usable without its [Zsh utility
  functions](https://github.com/laurynas-biveinis/dotfiles/tree/master/mysql-work/.zsh.d/functions).
  From the source root, `mysql_build [type]` enters `_build-<type>` (default
  `_build-debug`), creating it if needed. For example,
  `mysql_build debug-san-llvm-21` selects a debug build with sanitizers and
  LLVM 21.
  `mysql_cmake` matches substrings anywhere in the directory name. The name
  must contain `debug`, `release`, or `benchmark`, in that order of precedence.
  A flavor/version without base options for the selected type fails before
  invoking CMake. Compiler, sanitizer, Valgrind, and macOS core-dump options
  apply to every supported build type. The `san` and `valgrind` modifiers are
  mutually exclusive. Explicit arguments to `mysql_cmake` come last and can
  override the selected options.
  Numbered `llvm-N` and `gcc-N` modifiers select the corresponding `MYCLANGN`
  and `MYGCCN` presets. An undefined preset fails before invoking CMake. If one
  compiler is numbered twice, only the last number counts. A numbered `llvm-N`
  takes precedence over a numbered `gcc-N` wherever either appears. An
  unnumbered `llvm` modifier uses the unversioned compiler unless a numbered
  modifier is also present. There is no unnumbered `gcc` preset.
  MySQL configurations always set `CMAKE_C_FLAGS`, including an empty value
  when no workaround applies, so reconfiguration clears obsolete C flags.
- [fetchworksrc](https://github.com/laurynas-biveinis/dotfiles/blob/master/mysql-work/usr/bin/fetchworksrc):
  fetch all remotes for each Git repository in `WORK_REPOS_TO_PULL`, then pull
  and incrementally build each worktree in `WORK_TREES_TO_UPDATE`.
  In `~/.zshenv` or a file it sources, set `WORK_SRC_ROOT` to the parent
  directory and define both lists as Zsh arrays of directory names under it.
  Use `(repo1 repo2)` for two entries or `()` for an empty list.
  If a repository update or the googletest unlink fails, builds still run
  against the sources on disk. A failed MySQL version check, OpenSSL lock
  or OpenSSL unlink skips only the affected worktree's builds. When a build
  fails, the script logs its directory to stderr and runs the remaining builds.
  It restores the working directory after each build, relinks OpenSSL after each
  worktree that needed it, and returns nonzero after the last worktree if any
  step failed. The nightly runner still attempts all its scripts and returns
  nonzero if any script fails. This script runs at midnight on my work machine.
  Pulls temporarily disable the clang-format Git config include and restore it
  only if it was removed, including after a failed pull or submodule update.
  Clones without the include stay opted out. Interruption by a signal can still
  leave the include disabled.
  There are some quality-of-life embellishments such as skipping the build if
  the machine is a laptop on battery and managing Homebrew OpenSSL version
  incompatibilities in builds. Again, this script is not usable without its
  [Zsh utility
  functions](https://github.com/laurynas-biveinis/dotfiles/tree/master/mysql-work/.zsh.d/functions).

## Zsh function library

[Zsh autoloads each function from its own file](https://github.com/laurynas-biveinis/dotfiles/tree/master/mysql-work/.zsh.d/functions).
Both `mysql-work.sh` and `fetchworksrc` call `mysql_export_build_defaults` so
the nightly job rebuilds directories with the same `MY_BUILD_DIR_PREFIX`
(`_build-`) that `mysql_build` uses to create them. Run `stow mysql-work`
from the dotfiles root to link new functions into an existing installation.

The other functions query the source tree for version information and
manage Homebrew links that break builds, including
[OpenSSL for MySQL <= 8.0.32 builds](https://github.com/laurynas-biveinis/dotfiles/blob/master/mysql-work/.zsh.d/functions/mysql_need_openssl_unlink_workaround)
and [googletest](https://github.com/laurynas-biveinis/dotfiles/blob/master/mysql-work/.zsh.d/functions/mysql_unlink_googletest).
On macOS, `mysql_rebuild` and `fetchworksrc` share
`~/.mysql-openssl-workaround.lock` for MySQL 8.0.32 and older. A second such
build waits until the first finishes relinking OpenSSL. Newer builds can run
concurrently. A suspended build keeps the lock: an interactive build waits
until it is resumed or killed, and `fetchworksrc` skips that worktree after
waiting three hours.

## No longer maintained (patches welcome)

- [gca](https://github.com/laurynas-biveinis/dotfiles/blob/master/mysql-work/usr/bin/gca),
  the workhorse script from my time at Percona. Used when the same patch has to
  be developed for more than one major MySQL series (e.g. 8.0, 8.4, & 9.0 at the
  time of writing). There is a constraint that the lower-series version of the
  patch has to be `git merge`d to the next higher series, but the latest commits
  of these series are not fully merged to each other due to how Oracle pushes
  their source trees. So, a lower-series feature branch has to be created not
  from the tip but from some older commit which had been fully merged. This
  script manages finding such commits and creating the worktrees. Luckily I only
  deal with single-series patches these days.
- [reupmerge](https://github.com/laurynas-biveinis/dotfiles/blob/master/mysql-work/usr/bin/reupmerge),
  used in that same multiple-series workflow. It handles the scenario where, for
  example, a code review change needs to be applied to a lower-series commit in
  a feature branch. Changing that commit requires re-merging it to the higher
  series. For the case where the higher-series commit does not need to change,
  this script automates saving its diff and re-merging the lower series with
  that exact saved diff.
- [mysql-work.el](https://github.com/laurynas-biveinis/dotfiles/blob/master/mysql-work/.emacs.d/dotfiles/mysql-work.el):
  Emacs configuration bits. The up-to-date part configures
  [Projectile](https://projectile.mx) for more efficient MTR test navigation.
  There are also outdated bits, mostly copied from former colleagues at Percona.
  They set up MySQL (and InnoDB) indentation styles that were used up to 5.7,
  and provide some syntax support for MTR `.test` files.
