## Submission

This is a new release.

## R CMD check results

0 errors | 0 warnings | 1 note

* This is a new release.

Checked on macOS (release), Windows (release) and Linux (R-devel) with GitHub
Actions.

## Writing files

The package exports plots and tables. It has no default folder: files are only
written after the user has chosen a folder with `paperready_setup()`, and the
user names every file. Without a folder, the export functions stop with an
error. All examples and tests write to `tempdir()` only.
