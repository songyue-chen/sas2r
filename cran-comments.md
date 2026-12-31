## sas2r 0.7.0

This update follows the published 0.6.2 release. The package implementation
and complete development tests come from
`c33c387c0d94b1cabc344a34d4ad4c4b3de178f0`.

## Earlier review feedback

- Routine progress can be silenced with `suppressMessages()`. Execution
  failures keep their diagnostics.
- Runtime state stays local. Package functions do not write to the global
  workspace. Each `<<-` updates a variable initialized in an enclosing
  local scope.
- Examples use temporary or explicit output directories. All 41 help
  topics with examples document exported functions.
- The archive ships representative offline tests. The full development
  suite runs separately against the installed archive. The earlier review
  requested overall checks under ten minutes on Windows and Linux.

## Submission archive and checks

The submission file is `sas2r_0.7.0.tar.gz` (1,345,922 bytes). It was built with
R 4.6.2 on Linux from release commit
`776dd1dcc9945fd522d714aecf8032b6dde30fb5`. Its SHA-256 is
`e88caf13595e89b9a3e26131d33b79e247b70298a6b788d56932f40e52a8e687`.
This submission record is excluded from the archive.

All six platforms checked the same file with `R CMD check --as-cran` and
reported zero errors, warnings and NOTEs. Windows and Linux R-devel included
CRAN incoming checks. Linux R release and R-devel checked both the PDF and
HTML manuals.

| Platform | haven | Overall check | Tests |
| --- | --- | ---: | ---: |
| Windows R-devel (r91195) | 2.6.1 | 311 s | 173 s |
| Windows R release (4.6.2) | 2.6.1 | 339 s | 212 s |
| Linux R-devel (r91195) | 2.6.1 | 153 s | 79 s |
| Linux R release (4.6.2) | 2.6.1 | 193 s | 108 s |
| Linux R 4.1.3 | 2.5.5 | 184 s | 103 s |
| macOS R release (4.6.2) | 2.6.1 | 228 s | 128 s |

Times are elapsed seconds rounded to the nearest second and exclude runner
and dependency setup. The archive contains 120 representative test files.
Each platform passed 6,081 assertions with 12 source-checkout skips.

The complete development suite ran against the installed archive with
haven 2.6.1 and passed 15,716 assertions with two environment-dependent
skips and no failures or test warnings. The offline documentation examples
and synthetic migration acceptance checks passed.

With the global workspace locked on macOS (R 4.4.0, haven 2.5.5), both the
shipped and complete development suites passed against the installed archive.
All 41 sets of help examples passed. These checks left no files in the
temporary home, working directories or installed package.

CRAN listed no reverse dependencies on December 31, 2026 (UTC).

[Platform checks and source archive](https://github.com/songyue-chen/sas2r/actions/runs/52905710112)
