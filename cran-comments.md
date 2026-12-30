## sas2r 0.6.6

This update follows the published 0.6.2 release. The package implementation
and complete development tests come from
`9900745480ae0eeab497352d08de581647ef6f79`.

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

The submission file is `sas2r_0.6.6.tar.gz` (1,336,242 bytes). It was built with
R 4.6.2 on Linux from release commit
`2f40b8f49ac2bbc2b2783078d0d6f37a02263cc8`. Its SHA-256 is
`59041ffe98db00b7a905b7857049298e378032e074f6872640eb820aeaedb2d7`.
This submission record is excluded from the archive.

All six platforms checked the same file with `R CMD check --as-cran` and
reported zero errors, warnings and NOTEs. Windows and Linux R-devel included
CRAN incoming checks. Linux R release and R-devel checked both the PDF and
HTML manuals.

| Platform | haven | Overall check | Tests |
| --- | --- | ---: | ---: |
| Windows R-devel (r91183) | 2.6.1 | 201 s | 112 s |
| Windows R release (4.6.2) | 2.6.1 | 209 s | 124 s |
| Linux R-devel (r91183) | 2.6.1 | 227 s | 117 s |
| Linux R release (4.6.2) | 2.6.1 | 226 s | 126 s |
| Linux R 4.1.3 | 2.5.5 | 240 s | 132 s |
| macOS R release (4.6.2) | 2.6.1 | 212 s | 123 s |

Times are elapsed seconds rounded to the nearest second and exclude runner
and dependency setup. The archive contains 118 representative test files.
Each platform passed 5,914 assertions with 12 source-checkout skips.

The complete development suite ran against the installed archive with
haven 2.6.1 and passed 15,512 assertions with two environment-dependent
skips and no failures or test warnings. The offline documentation examples
and synthetic migration acceptance checks passed.

With the global workspace locked on macOS (R 4.4.0, haven 2.5.5), both the
shipped and complete development suites passed against the installed archive.
All 41 sets of help examples passed. These checks left no files in the
temporary home, working directories or installed package.

CRAN listed no reverse dependencies on December 30, 2026 (UTC).

[Platform checks and source archive](https://github.com/songyue-chen/sas2r/actions/runs/52642993447)
