## sas2r 0.6.6

This update follows the published 0.6.2 release. The package implementation
and complete development tests come from
`98c183ccb871a4b912655ee3cd41919f331be3f3`.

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

Archive identity and check results have not yet been recorded.
