# Migration Evidence & Verification Guide

`sas2r` provides a deterministic, evidence-grounded migration framework for translating SAS statistical programming assets into validated R bundles. This document describes the component evidence ladder, bundle verification statuses, reviewer verdicts, attempt contracts, and data residency boundary.

## Component Evidence Ladder

Newly translated components start without an evidence level. A successful smoke
attempt is recorded separately; it does not substitute for a completed review.
The four evidence levels are:

1. **`reviewed_only`**: An independent reviewer evaluated the candidate R code and contract against the source SAS, with no material findings.
2. **`runtime_verified`**: The reviewed revision has execution coverage from an isolated subprocess run or smoke attempt with its upstream dependency chain.
3. **`output_verified`**: The component's output requirements passed the migration gate.
4. **`reference_validated`**: The output lineage has passing reference-comparison evidence within the configured tolerances. Reference provenance must be established separately.

Evidence is strictly immutable per revision binding: any source, code, or helper modification resets evidence for the new revision.

## Authoritative Bundle Statuses

When `sas_translate()` processes a project or SAS file, the final bundle is assigned one of four canonical states:

- **`blocked`**: Bundle execution failed, or a required output is missing, unreadable, or fails its checks, including a configured reference comparison. Dependency cycles and deferred dependency branches also prevent execution.
- **`needs_review`**: Execution was deferred (`execute = FALSE`), or required review/lineage evidence is incomplete or blocked. This can occur even when smoke execution succeeds; the status reason identifies the missing evidence.
- **`migration_ready`**: Bundle execution, required output checks, and lineage requirements passed, without passing reference evidence for a required target. Existence and readability checks alone do not establish matching dataset values.
- **`validated`**: Required output checks and lineage requirements pass, and at least one required target has a passing reference comparison. Other targets can remain unreferenced. This status does not mean every output was compared.

## Reviewer Outcomes & Authority

Independent LLM review is designed to assist human engineers, not to grant unearned certification:

- **`reviewed_no_material_finding`**: The reviewer reported no material issues in the candidate code and contract. This remains an AI review outcome, not an independent SAS execution.
- **`repair_required`**: Reviewer identified material issues (e.g. inverted logic, missing condition, incorrect library mapping) that trigger immediate component repair.
- **`review_unavailable`**: No usable review was obtained, for example because no LLM is configured, a request failed, or a budget limit was reached. This also covers an answer that contradicts itself: the verdict `reviewed_no_material_finding` beside a material finding, beside a high-severity translation defect that the review supports with SAS and R evidence, or beside `static_runnability: material_issue`. Such an answer is sent back to the reviewer; if it stays contradictory, the review is recorded as unavailable and its findings are kept. Smoke verification can continue, but required lineage with unavailable review keeps the final bundle at `needs_review` unless an execution/output failure makes it `blocked`.

### Reading progress messages

`reviewer ...: ok` records successful completion of the agent call; it is not the
review verdict. `coordinator ...: reviewed` means the coordinator recorded a
review result, which can still contain `repair_required` findings. The report
and component review history contain the verdict and findings.

A completed successful bundle run supersedes earlier smoke failures or runtime
deferrals only for the unchanged component bindings it actually executed.
The earlier smoke result remains in the report and event history. Review,
mechanical, dependency, and output/reference findings remain separate gates.

Mechanical checks, reviews, smoke execution, and bundle output checks establish
different facts. A smoke pass does not clear a mechanical failure or missing
review. A later successful review resolves prior review-specific blockers while
preserving their history. Repairing code creates a new revision whose evidence
must be collected again.

## Dual Repair Loops & Attempt Isolation

`sas2r` uses two separate, bounded repair loops:

1. **Component-Level Immediate Repair**: Fast feedback loop (`max_program_repair_rounds = 1L`) fixing syntax, lint errors, and initial reviewer findings on individual components before full execution.
2. **Bundle-Level Causal Repair**: Each component receives up to `max_bundle_repairs_per_component = 2L` fixer calls across bundle attempts. `max_bundle_repair_rounds = NULL` scales the overall allowance with the component count; an explicit number caps total bundle fixer calls, and zero disables bundle repair. Failed and identical patches count as calls. Run-wide usage limits still apply.

When a smoke test fails inside a related macro, `failed_component_id` still
identifies the program that ran. `failed_callee_component_id` identifies a
unique macro from the call stack and selected code. The coordinator can
defer a caller edit to bundle review if the failing expression matches
only the macro. R can also report the caller's direct macro call when a
function inside the macro fails. In that case, deferral requires deeper
frames in the live stack. Missing or unused arguments, unresolved caller
variables and independent caller findings still allow immediate repair.
The smoke test stays failed. A clean macro review leaves the caller eligible
for repair, for example when it supplied a bad column name.

After a bundle stops at an execution failure, isolated smoke checks diagnose
unvisited independent branches. Known mechanical, execution, and output failures
are grouped by component. Independent repairs can share a batch; dependent
repairs wait for fresh evidence after upstream repairs. A shared-helper patch
also requires a fresh run before further repairs. Failed or identical fixes are
deferred without consuming another component's allowance. Diagnostic records
remain separate from authoritative bundle results. Every changed batch is
followed by a fresh complete bundle attempt before selection or acceptance.
The report records repair counts, deferrals, and isolated diagnostics.

A saved selection from an older run does not stop a new run's repair loop.
It remains selected until a new attempt meets the replacement criteria; repair
and usage limits still apply. A regression against an attempt selected within
the current pipeline stops further repair and retains that attempt.

Agents receive source code, inferred schemas, project paths and structured technical execution facts. Neither evidence policy sends dataset previews or raw runtime messages. Source code and comments are not automatically de-identified. See the [full privacy explanation](model-privacy.md).

### Source-based repair and selection

A reference mismatch alone does not authorize code changes. It can request one focused source review per unchanged component context, grouping affected outputs. The focused reviewer receives relative row/column sizes, column/type differences and categorical mismatch patterns, but no exact counts, record values or offset targets. Its findings must identify conflicting SAS/R operations. An unavailable investigation consumes its opportunity for that context. Resume or a reference-path change alone does not reset it; changed approved patterns or actual source, input, dependency or reviewer context may justify a new investigation within finite budgets. Fixers and candidate acceptance remain reference-blind.

An inconclusive extra review is recorded separately and retains any completed review of the unchanged code. Only an actionable material source finding updates its active review evidence. An unexplained upstream reference mismatch does not establish that downstream differences are inherited: independent source review remains available within the same per-component cap. Known upstream repair findings take precedence.

Mechanical failures, attributable runtime errors, malformed/missing artifacts and source-grounded findings still enter bounded repair. Candidates are reviewed before subsequent repairs use them. Shared-helper changes are checked with their consumers using candidate files; rejected code, helpers and review records remain local diagnostics while earlier active code is retained. Fresh execution then protects established execution and source-check coverage before selection.

Selection compares individual components and required non-reference checks. Better reference agreement cannot compensate for a source regression, and losing an inconsistent reference match does not veto a source-supported correction. Required reference failures still produce `blocked`; the output assessment separately records `reference_issue` and `source_evidence`. Unverified source checks remain unverified, and a clean static review is not a proof of semantic equivalence.

Across runs, source-review and population comparisons apply to components still present with unchanged source. Required output checks are compared within unchanged source lineage. Removing or editing SAS programs changes that comparison scope; it does not make an older source task permanently selected. A missing external input remains an input problem. A missing intermediate with a uniquely identified, completed upstream writer is routed to that writer for repair, retaining the reader's actual execution error.

### Repair reasons and evidence records

| Reason, event or field | Meaning |
|---|---|
| `no_source_grounded_repair` | Differences remain, but no source-supported defect authorizes another repair. The code and comparison results are retained. |
| `repair_review_regressed` | A candidate's review or mechanical checks regressed, or candidate review raised an error; the retained revision stays active. |
| `source_input_unavailable: <dataset>` | SAS reads a missing dataset that no bundle component is declared to produce. Supply or configure the input; the missing file alone does not authorize a rewrite. |
| `execution_timeout; no translation defect established` | Execution timed out; that observation alone does not establish a code defect. |
| `bundle_repair_rejected` | Progress event identifying the rejected component, attempt and reason. |
| `bundle_source_review_completed` | Progress event reporting the focused review's outcome, including an unavailable review. |
| `source_mismatch_review` | Component-history event storing the attempted context, target identities, review basis and outcome. Inconclusive results do not replace an existing completed verdict. |
| `diagnostics.rejected_repairs` | Rejected fixer revision and paths; `revisions` maps each affected component's artifact revision ID, evidence revision ID and code path. History events link both revision IDs. |
| `diagnostics.selection_rejections` | Per-attempt replacement-rejection details; the retained-selection progress message also includes the reason and previous attempt location. |
| `reference_issue` | An unresolved reference mismatch, separate from code correctness. |
| `source_evidence` | Existing component review verdicts, evidence identifiers and supported source-check counts for an output's lineage. |

### Copy-on-Write Attempt Isolation

Each run has a timestamp-first folder directly in the output directory. Attempts are isolated beneath `<run_id>/diagnostics/bundle_attempts/`; revisions, smoke executions, and logs have separate diagnostics folders. Open `START_HERE.html` for navigation. The selected editable code lives in `bundle/`, saved contract-declared deliverables in `outputs/`, and reports in `report/`. Missing code and partial results remain explicit. Manual runs write beneath `bundle/output/` without changing automated evidence. The shared `.sas2r/` folder retains resume state and a copy of the latest report.
In `manifest.json`, every component's `dependencies` field is a JSON array,
including `[]` for no dependencies and `["provider_id"]` for a single dependency.

- Library writes are redirected to attempt directories, unless the generated R passes a `write_path` of its own to `sas2r_libname_assign()`. Such a write goes to the folder the code names, which can be an input folder. Input hashes are checked after execution; changes fail the run. A write of this kind is therefore noticed only where it changes a tracked input file: another file in that folder, such as an older copy of a dataset the study writes, can be replaced without notice. Generated R still runs with local filesystem and network access. Use operating-system isolation for untrusted code.
- Every file in a configured library is tracked for changes. For a library that only a `LIBNAME` statement in the SAS source binds, the members the source names are tracked, also when the name is an argument of a macro call or the value of a macro variable. A name in a quoted string counts only where SAS takes the string as a dataset name or as code: the dataset of a hash object, `OPEN()`, `EXIST()`, `CALL SYMPUT`, `CALL SYMPUTX` and `CALL EXECUTE`. A member the source names is tracked as it appears and as it goes. A member that is a symbolic link is tracked as a member of its own, by its name and the content it points to: a link that appears, goes or is pointed at a file with other content is a change, also where the files are tracked elsewhere and stay as they were. Pointing a link at another file with the same bytes is no change. A member is tracked under its own name also where a link in a configured library points to its file or to its folder, so one file can stand in the record under two keys with the same hash. Where the source binds one libref to several folders, a member is tracked in the folder that holds it, so a member that moves from one of these folders to another is a change. In the record of an attempt the key of such a member is `libname:<libref>/<file>`, followed by ` #2`, ` #3` and so on for the second and each further folder the source binds the libref to; a moved member shows there as the same hash under another key. Where the path in a `LIBNAME` statement passes through a symbolic link, the record also holds the folder the path leads to, under the key `libname:<libref> folder`, and pointing the link at another folder is a change, also where the other folder holds the same files. On Windows, where R cannot read a link, the record holds this entry wherever the path leads to another folder than it names, as it does through a junction. When the programs read another file from such a library, for example under a name put together from macro variables, the run is marked `needs_review` with the reason `untracked_input`. The same holds when they test whether such a member is there or list the members of the library: the report then names the file, the place where the member was looked for, or the folder. A member the run wrote itself needs no review. Bind the library in the configuration to have every file in it tracked. A file in the output directory that the run did not write itself, such as a dataset an earlier run saved there, is reported in the same way; choose a separate output directory for that run.
- Attempt outputs, logs, and `record.json` are captured atomically.
- Deterministic selection ensures newer attempts are selected only if they improve upon or maintain previous pass criteria without regressions.

## Parallel coordination and evidence

The `sas_translate()` argument `max_parallel_translations` defaults to 1 and
limits simultaneous program or called-macro workflows. It does not count
translator, reviewer and fixer roles
separately. See the [provider guide](llm-providers.md#recommended-starting-settings)
for suggested model settings and gradual concurrency increases.

The coordinator schedules dependency-ready components and owns selected
revisions, shared request/tool/spending limits, and checkpoints. Each worker is
a separate R process with the same role settings and tools, working from
snapshots of the selected upstream revisions. Initial translation and review may overlap.
Smoke execution and complete repair transactions, including affected-consumer
checks, proceed one at a time. Concurrently completed drafts wait for that
transaction to finish before being selected. Final reviews use a fixed
code/helper selection and can overlap; findings from that pass enter the bundle
repair queue.
Whole-bundle execution and repair remain serial.

Translator, reviewer and fixer share a read-only dependency-code reader. When
the initial context omits a needed body, they can retrieve pages of its SAS
source and selected R implementation within the existing tool-call budget.
This does not provide dataset or reference-output access. Generated literal
library assignments are also checked against the paths resolved during preflight.

After an execution failure, the start page names the last failed component,
shows the actual exception and links its logs. Outstanding static reviews are
listed separately: a later stopping stub may exist without having executed.
When an upstream dataset was recorded but a reader cannot find it, repair
investigates the reader's library binding before blaming the producer.

The report's `diagnostics.parallel` records requested and effective concurrency,
the backend and any fallback reason. For a parallel run, its `observed` field
includes peak process count, sampled process memory and coordinator admission
latency. These are run
observations, not CPU allocation or provider capacity guarantees. A custom
adapter without process reconstruction support, or ellmer older than 0.5.0,
falls back to one workflow and reports why. Requesting parallel translation with
`llm.max_tries` above 1 instead stops preflight and translation before provider
calls. The error shows both effective settings and asks you to set either
`llm.max_tries` or `max_parallel_translations` to 1. Settings are not
changed automatically; function argument overrides are honored.

Each process job keeps `job.json`, `stdout.log` and `stderr.log` under
`<run_id>/diagnostics/workers/<job_id>/`. The job record identifies its component
and phase. `completed` means the process returned; `accepted` means the coordinator
merged its result. Neither means the component or bundle passed all quality
gates. Component histories, final reviews and bundle output assessments remain
the acceptance evidence. Selected revisions remain in these durable diagnostic
folders; each manifest component's `revision_id` and `revision_path` map to the
original revision file. Its `code` field points to the editable user bundle.

An ordinary component or worker failure is recorded with its log paths while
other translation work continues. Configuration, provider access, accounting
and artifact persistence failures stop new dispatch; active sibling jobs finish
and their completed work is checkpointed before the error is raised. Saved
drafts are not promoted to passed quality checks. An explicit user interruption
still cancels the run.

When a translator reports a dataset (`lib.member`) or macro (`%macro`) that
cannot be reconciled with the known dependencies, the run records a
`dependency_warning`. Available
source keeps translating, including affected downstream drafts with the finding
in their context. `diagnostics.dependency_findings` records those findings and
their affected components; `diagnostics.execution_deferred` records why the
full bundle could not execute. Such a run requires review (`needs_review`);
component or mechanical-check failures can instead make it `blocked`. Independent
components can still receive their smoke checks.
Resolve required dependencies before expecting complete execution evidence.

All processes draw from one usage ledger. An interrupted admitted request may
already have reached the provider, so it remains accounted for with unknown
outcome/cost where appropriate; it is not treated as a free cancelled call.
Increasing concurrency does not increase the configured budget or repair limits.
Size limits count the complete request, including the model's reasoning
history, and the shared size, token and spending limits apply to the whole run.
Parallel mode is off by default: sas2r has not measured whether it gives the
same translation quality as translating one program at a time.

## Data Residency & Model Boundary

`sas2r` enforces a declared, bounded boundary between local data and remote language models:

- **Default Model Evidence**: Source and generated code, input schema metadata, helper interfaces and execution diagnostics. Reference comparison summaries, digests, values and reports do not enter code-writing requests or tools; project overrides cannot restore the comparison tool.
- **Agent evidence**: Both `code_only` and the legacy `bounded` policy exclude dataset row numbers, subject identifiers, key values, cell values, previews and raw runtime messages. Focused investigation receives only approved aggregate patterns; fixers and candidate acceptance remain reference-blind. Full comparisons stay local. See [model privacy](model-privacy.md).
- **Data Residency**: Dataset reading, execution and comparison run locally; confirm your configured endpoint meets your enterprise data residency obligations.

## Regulatory Review & Validation Disclaimer

> [!WARNING]
> **THIS IS NOT PARITY**: Automated translation and reviewer checks do not replace regulated validation. Review and independent output verification are required before production use.

## Coverage, limits, and reuse

The JSON report's `coverage` separates `outputs_total`, `outputs_produced`,
`outputs_reference_compared`, `outputs_passed`, and `outputs_reference_passed`.
It also reports `components_independently_reviewed` out of `components_total`.
`validated_targets` names the required targets that supplied passing reference
evidence; `unreferenced_targets` lists targets without a completed comparison.
A completed review with a material finding counts as reviewed, not as passing.
The Markdown report and printed result expose these same counts.

`usage` includes elapsed seconds, provider calls, known/billed/estimated spend,
unknown-cost calls, and the effective limits. Unknown cost is not zero spend.
Every limit is commented out in the examples by default so translation finishes
without interruption. Uncomment `budget_usd` or a `usage_limits` ceiling such as
`usage_limits = list(max_request_bytes = 100000)` only if you want the run to
stop when it is reached; requests and tool executions per program or macro vary
by model and study, so size a ceiling from a completed run's usage summary.
`usage_limits = list(max_calls = 0)` prevents all provider requests.
The accepted names are documented in `?sas_translate`; misspellings fail.

For shipped adapters on ellmer 0.5.0+, `max_calls` counts each admitted request:
initial gathering, every tool-result continuation, and structured or JSON
finalization. For example, two tool batches followed by a gathered answer and
finalization use four calls within one agent invocation; when the gathered
answer already passes the output schema check it is used as the answer and
finalization is skipped, so the same invocation uses three. This applies with one
or several workflows. ellmer 0.4.2 uses the native serial tool loop with legacy
phase-level admission, so that example uses two admissions; parallel execution
falls back to one workflow. Review ceilings configured for the older counting
unit when upgrading. With `max_tries > 1`, connector-internal HTTP retries are
not separately admitted; parallel mode requires `max_tries: 1`. Agent-level
retries remain individually admitted. Custom adapters retain their own request
boundary.

The usage ledger records request IDs and an `invocation_id` that groups the
requests of one agent call. `llm_log.jsonl` has gathering and finalization
entries, not an entry for every tool batch.

`resume = TRUE` uses `.sas2r/resume.rds` to reuse exact selected revision records
and completed reviews when source, input data, configuration, runtime, and worker
prompts still match. Changing concurrency alone does not invalidate this reuse.
Missing or edited code files, or changed input bytes, cause regeneration.
Older runs without a checkpoint regenerate. Passing or deferred smoke results
can be reused when their complete context still matches; changed code, helpers,
input identity or callable paths require fresh checks. Full-bundle execution and
output checks use fresh attempts. The usage ledger remains cumulative across
resumed runs; elapsed time describes this invocation. A previously unavailable
review is retried within the remaining budget.

Parallel checkpoints distinguish drafts from components that have completed
immediate processing. A saved draft must finish its checks and repair before
releasing dependent work. Completed final reviews are saved individually.
Repair invocations and component revisit counts are preserved, including an
interrupted repair invocation. Incompatible checkpoints regenerate with an
explicit reason.

For a compatible checkpoint, completed reviews additionally require the same
review request context. Changed helper documentation, rulebook content,
installed dependency facts or selected dependency/consumer code can therefore
trigger a fresh review of retained translations, with additional model calls.
Reviews saved without a request identity are refreshed with an
explicit progress reason. Attempt log locations and execution IDs are not sent
to the reviewer, so a saved review is reused when only those differ; a different
observed error still leads to a fresh review. Full paths remain in local
execution records.

Shared worker prompts, skills, policy and runtime helper code also participate
in the checkpoint identity. Changes to them can regenerate translations, not
just reviews. The installed sas2r version is part of the checkpoint identity too. A
checkpoint saved by one version is not reused by another, even when no prompt
or helper changed, so resuming after a package upgrade regenerates
translations.

## Checking figure content

A valid PDF and a completed model review do not prove that every annotation is
visible. Inspect the rendered pages. For required labels or headings, configure
the existing text assertions in `_sas2r.yml`:

```yaml
outputs:
  tlfs: [outputs/summary.pdf]
  assertions:
    outputs/summary.pdf:
      required_text: [Mean, Median, "Std Dev"]
```

With `pdftools` installed, the output gate checks extracted PDF text and rejects
missing required text. This checks presence across the PDF; it does not verify
each page, layout or statistical values. Those still need review or suitable
reference evidence.

Text drawn in a PNG or JPEG image cannot be read back. A text assertion on an
image is recorded as not checked, and the output is marked `needs_review`.

A PDF output has to start with the PDF header and end with its `%%EOF` line.
A file without that last line was cut off while it was written and fails the
output gate.

## Moving a deliverable

`result$outputs_dir` contains selected contract deliverables under
`datasets/<library>/` and `tlf/`: for example `datasets/work/out.rds`,
`datasets/adam/adsl.rds`, and `tlf/table.html`. It is NULL when execution
is disabled or no selected deliverables were produced. Unrequested scratch
outputs stay in diagnostics. Report destinations retain their source subfolders.
For example, `table.html` is saved as `tlf/table.html` and `outputs/table.html`
as `tlf/outputs/table.html`. A second contract spelling the latter path as
`./outputs/table.html` retains its own assessment and points to the same saved file.
Regenerate and rerun a bundle made by an earlier sas2r version
if its two source destinations overwrote the same file. Update scripts that read
a report from the older flattened location. An exported bundle keeps its own
runtime helpers. Regenerate the bundle to pick up the updated PDF and path
handling. Use a writer for the requested format when creating RTF, DOCX or HTML.

`sas_write(result, "delivery")` writes the selected code and runtime, saved
deliverables under `saved-outputs/`, reports under `report/`, a dependency/input
guide, and a dependency-ordered `run.R` with `run-order.json`. Programs are under
`programs/`, separate from the launcher. Manual reruns write under `output/` and
do not replace the saved automated results. Input library paths remain in
`autoexec.R`.
After moving the folder, run `Rscript run.R` from it, or in R use
`source("run.R", chdir = TRUE)`. Programs run in dependency order; included modules
are invoked by their parents. The original attempt is preserved.

Input libraries are external dependencies, not copied study data. Update paths
in `autoexec.R` and any explicit source LIBNAME assignments when inputs move.
The exported report describes the selected execution, not any later manual rerun.

## Limits of sas2r's own semantic checks

sas2r checks its handling of SAS behaviors such as missing operands, stored
flags, computed predicates, WHERE timing, string literals, SQL case folding and
shared MERGE variables against expected values written from documented SAS
behavior. Those values were not produced by running SAS. The checks compare
actual R data values; they do not claim a project-wide accuracy rate or SAS
parity. Compare your own outputs with SAS references.
