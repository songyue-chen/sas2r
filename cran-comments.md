## sas2r 0.6.2

This update follows the published 0.5.8 release. The candidate uses the reviewed
package implementation and complete development tests at
`286cbcb38c2faee947cde4bdcfc4a4da6642c580`.

The update includes the changes needed for haven 2.6.0, published on CRAN on
2026-12-02: the package reads SAS formats from haven's new metadata attribute.
The checks run with haven 2.6.0 on every platform except R 4.1.3, where haven
2.6.0 cannot be installed and haven 2.5.5 is used.

## Earlier review feedback

- Routine progress can be silenced. The one new note, for a variable that no
  input supplies, is a `message()`. No function added since 0.5.8 writes to the
  console with `cat()` or `print()` outside a print method. Execution failures
  keep their diagnostics.
- Runtime state stays local. No function writes to the global workspace.
  `sas_output_path()` compares the calling environment with `globalenv()` only
  to stop its search for the output root; it assigns nothing. Each `<<-`
  updates a variable already initialized in an enclosing local scope, as
  described in the CRAN Cookbook.
- Examples use explicit or temporary output directories, and internal helpers
  have no runnable help examples. All 39 help topics with examples document
  exported functions.
- The archive ships a representative offline test suite. Full development
  tests run separately against the installed package. The previous review
  requested an overall check time under ten minutes on Windows and Linux.

## Submission archive and checks

The submission file is `sas2r_0.6.2.tar.gz` (869,177 bytes). It was built with
R 4.6.2 on Linux from release commit
`0384cf7cda52d1df7c65ae5a5d55880569196aa8`. Its SHA-256 is
`af8ca6394d3c3307c54c44ade705e8cac3c11519c50cb247551d0964857ff83c`.
The package code, namespace, help and installed files match the development
commit above, apart from three documentation links (one vignette, two installed
example files) that point to the release branch instead of the development
branch. This submission record is excluded from the archive.

Each platform checked the same file with `R CMD check --as-cran` and reported
zero errors, warnings and NOTEs. Windows and Linux R-devel included incoming
checks. The Linux release and R-devel jobs checked both PDF and HTML manuals.

| Platform | haven | Overall check | Tests |
| --- | --- | ---: | ---: |
| Windows R-devel (r90926) | 2.6.0 | 205 s | 113 s |
| Windows R release (4.6.2) | 2.6.0 | 306 s | 178 s |
| Linux R-devel (r91021) | 2.6.0 | 234 s | 123 s |
| Linux R release (4.6.2) | 2.6.0 | 167 s | 94 s |
| Linux R 4.1.3 | 2.5.5 | 121 s | 69 s |
| macOS R release (4.6.2) | 2.6.0 | 192 s | 103 s |

Times are elapsed seconds and exclude runner and dependency setup. The archive
contains 103 representative test files. Each platform passed 5,823 assertions
with 12 source-checkout skips.

The complete development suite, pinned to the development commit, ran against
the installed submission file with haven 2.6.0 and passed 13,496 assertions
with two environment-dependent skips and no failures or test warnings. The
offline documentation examples and the synthetic migration acceptance run
passed against the same installed file. The shipped tests also pass against it
with the global workspace locked (`lockEnvironment(globalenv())`), with haven
2.5.5 and with haven 2.6.0.

CRAN listed no reverse dependencies, including Suggests and Enhances, on
December 4, 2026.

[Platform checks and source archive](https://github.com/songyue-chen/sas2r/actions/runs/47240893389)
