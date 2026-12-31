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

Archive checks are pending.
