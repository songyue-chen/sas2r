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

Not yet recorded. The README, the help pages and the vignettes changed after the
archive checked earlier, so that archive is no longer the candidate. This
section will state the new archive's size and SHA-256, each platform's overall
and test times, the assertion totals, the complete development suite against
the installed archive, the locked-workspace run and the reverse-dependency
check, once the checks on this commit have finished.

The package code, namespace, help and installed files match the development
commit above, apart from three documentation links (one vignette, two installed
example files) that point to the release branch instead of the development
branch.
