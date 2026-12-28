# Release Procedure

This document describes the steps for releasing a new version of
`libreadtags`.

## 1. Pre-release Checks

1. Ensure all pull requests intended for the release are merged into
   `master`.
2. Confirm that CI is green on `master` (CircleCI `build_and_test`,
   MSYS2 workflow, and coverage workflow).
3. (Recommended) Verify integration with `universal-ctags/ctags` in a
   temporary worktree by pulling in `libreadtags` via
   `misc/pull-libreadtags.sh`, building `ctags` and `readtags`, and
   running `make tmain` and `make roundtrip`.

## 2. Bump Version and Update `NEWS.md`

Create a branch and update the following files:

1. `configure.ac`:
   - Update `AC_INIT(libreadtags, X.Y.Z)`.
   - Update `LT_VERSION` (`CURRENT:REVISION:AGE`) according to the
     rules documented in `configure.ac` (derived from section
     "7 Library interface versions" of the libtool info document):

     | Change since last release | `CURRENT` | `REVISION` | `AGE` |
     | --- | --- | --- | --- |
     | Documentation/CI/tests only (library source unchanged) | unchanged | unchanged | unchanged |
     | Library source changed, public interface unchanged (bug fix, optimization) | unchanged | `+1` | unchanged |
     | Public interface extended (new symbol/enum value added, backwards compatible) | `+1` | `0` | `+1` |
     | Public interface broken (symbol removed or signature/behavior incompatibly changed) | `+1` | `0` | `0` |

     Apply these rules cumulatively if multiple kinds of changes are
     included in the release (for example, if both a bug fix and a new
     public function were added, the interface rule wins: increment
     `CURRENT`, reset `REVISION` to `0`, and increment `AGE`).
   - Record the new `LT_VERSION` entry in the revision history comment
     in `configure.ac`.

2. `CMakeLists.txt`:
   - Synchronize `VERSION X.Y.Z` with `AC_INIT` in `configure.ac`.
   - Synchronize `BUILD_VERSION` with `LT_VERSION` (using the version
     appended to `libreadtags.so.<BUILD_VERSION>` on Autotools builds).
     `BUILD_VERSION` is always derived as `(CURRENT-AGE).AGE.REVISION`
     (so whenever `LT_VERSION` changes, `BUILD_VERSION` must also be
     updated to match). For example:
     - `LT_VERSION 2:2:1` -> `BUILD_VERSION 1.1.2`
     - `LT_VERSION 2:3:1` -> `BUILD_VERSION 1.1.3` (source changed, no API change)
     - `LT_VERSION 3:0:2` -> `BUILD_VERSION 1.2.0` (compatible API addition)
     - `LT_VERSION 3:0:0` -> `BUILD_VERSION 3.0.0` (incompatible API change)

3. `NEWS.md`:
   - Add a `# Version X.Y.Z` section at the top summarizing noteworthy
     changes since the previous release.
   - Note any `LT_VERSION` change if applicable.

## 3. Open and Merge the Release PR

1. Commit the changes with a message such as `Version X.Y.Z`.
2. Open a pull request against `master`.
3. Wait for all CI checks (including `fedora45_distcheck`,
   `fedora45_cmake`, `fedora45_autotools`, `fedora45_asan_ubsan`, and
   MSYS2) to pass.
4. Merge the pull request into `master`.

## 4. Tag and Publish

From an up-to-date `master` checkout:

```shell
git checkout master
git pull upstream master
git tag -a vX.Y.Z -m "Version X.Y.Z"
git push upstream vX.Y.Z
```

Optionally, create a GitHub Release for `vX.Y.Z` using the notes from
`NEWS.md`.

## 5. Update `universal-ctags/ctags`

In a topic branch of `universal-ctags/ctags`, run:

```shell
./misc/pull-libreadtags.sh
```

Run `make tmain` and `make roundtrip` (and any relevant checks), then
open a pull request against `universal-ctags/ctags`.
