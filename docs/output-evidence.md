# Output Evidence & Comparison Guide

`sas2r` provides a suite of standalone, SAS-free comparison and alignment functions to evaluate candidate R dataset outputs against reference SAS datasets and verify structural and numerical equivalence.

---

## 1. Supported Use Cases & Observable Outputs

### Use Case 1: Source Only (No LLM, No Data)
- **Inputs**: SAS source files (`.sas`). No data files, no configuration, no LLM required.
- **What sas2r does**: Scanner parses source, isolates translation units (DATA steps, PROCs, macros), extracts lineage, and applies deterministic transpiler rules. Generates baseline R scripts and helper runtimes.
- **Observable Outputs**: Staged R scripts, standalone runtime files (`autoexec.R`, `sas2r-helpers.R`, `_sas2r_formats.R`), and execution logs.

### Use Case 2: Source Plus LLM (No Data)
- **Inputs**: SAS source files plus an active LLM configuration (`_sas2r.yml`). No customer data required.
- **What sas2r does**: Translator agent generates candidate R code under strict tool budgets, while the reviewer agent audits candidate code against semantic rules and domain guidelines.
- **Observable Outputs**: Repaired R code units, audit summaries, and usage ledger logs (`<out_dir>/.sas2r/usage.jsonl`).

### Use Case 3: Saved Final Outputs
- **Inputs**: SAS source, authentic SAS outputs (`.sas7bdat` / `.xpt`) that you name as references, and candidate R output datasets (`.rds` / `.xpt`).
- **What sas2r does**: References are not discovered by scanning folders. Standalone comparison functions take data frames that you read yourself. Migration reference checks use the configured `outputs.references` paths and optional assertions for keys and tolerances.
- **Observable Outputs**: Bounded comparison reports, written by `write_comparison_report()` to the file you name, or under `<dir>/output-review/<run_id>/` when you pass `run_id` and `dir`. The separate migration summary is saved in the run folder as `report/report.json` and `report/translation.md`; `.sas2r/report.json` also tracks the latest run.

### Use Case 4: TLF (Table, Listing, Figure) Preparation Data
- **Inputs**: SAS programs producing intermediate datasets that feed report procedures (`PROC REPORT`, `PROC TABULATE`, `PROC PRINT`, `PROC SGPLOT`, `PROC SGPANEL`, `PROC SGRENDER`).
- **What sas2r does**: A preparation dataset that the program saves is compared like any other saved dataset, with the comparison functions below. Rendered artifact checks belong to the separate migration output gate.
- **Observable Outputs**: Comparison reports for the preparation data. Rendered tables, listings, and figures are assessed in the migration report.

### Use Case 5: Equal Content with SAS-Missing-First vs. R-NA-Last Ordering
- **Inputs**: Saved datasets with identical row sets but differing sort orders due to SAS placing missing values first while R sorts `NA` last.
- **What sas2r does**: Row alignment separates content matching from sort order analysis. Applies explicit SAS sort collation semantics to verify content equivalence independently of row sequence.
- **Observable Outputs**: `order_equivalent = FALSE` can accompany equal content. Without a source ordering contract the reason is `incidental_reorder`; when order is meaningful, inspect the order diagnostics as well as content differences.

### Use Case 6: Duplicate Keys Reordered Within a Group
- **Inputs**: Datasets with non-unique key values where rows within a key group appear in different relative positions.
- **What sas2r does**: Pairs identical rows first, then pairs the remaining rows in each key group by a bounded minimum-cost assignment, up to safety limits.
- **Observable Outputs**: Keeps row counts exact and reports a group whose rows can be paired equally well in more than one way as an ambiguous tie.

### Use Case 7: Evidence Missing, Ambiguous, or Resource-Limited
- **Inputs**: Partial output folders, missing candidate files, or datasets exceeding fixed evidence limits.
- **What sas2r does**: Fails closed per target. In a migration, a target with no candidate output is reported as `missing_candidate`, and a configured reference that cannot be found fails its `reference_exists` check; neither counts as verified. In a comparison, ambiguous row pairing or a resource limit is recorded in the report instead of being resolved by guessing.
- **Observable Outputs**: Translation results remain intact; the migration report and comparison reports carry explicit diagnostic statuses without halting or corrupting code generation.

---

## 2. Comparison APIs & Functions

The two comparison APIs share cell-comparison rules but differ in row alignment
and result type:

| Function | Contract |
| --- | --- |
| `compare_profile(abs = 1e-8, rel = 0)` | Constructs numeric tolerance, missing-value, padding, and attribute policy. It does not take datasets or calculate a statistical profile. |
| `compare_datasets(base, comp, profile, keys)` | Compares reference `base` with candidate `comp`. Without keys it pairs by row order; duplicate keys pair by occurrence. Returns a `sas2r_comparison`. |
| `passed(comparison)` | Returns the pass/fail result of a `sas2r_comparison`. |
| `compare_aligned_outputs(reference, candidate, target, context = NULL, profile = compare_profile())` | Infers and checks candidate row keys, then uses duplicate-key or keyless multiset alignment when needed. Returns a bounded `sas2r_comparison_report`. It does not require pre-aligned input. |
| `analyze_output_order(reference, candidate, pairs, context = NULL)` | Evaluates row order using a pairing table with reference_row and candidate_row columns and optional source ordering context. |
| `diff_digest(comparison, label = "dataset")` | Builds a redacted summary from a `sas2r_comparison`, including names, counts, and magnitudes. |
| `as_digest_json(digest)` | Serializes that digest to JSON. |
| `write_comparison_report(x, file = ...)` | Writes Markdown for a `sas2r_comparison`, or JSON for a `sas2r_comparison_report`. |
| `read_comparison_report(report_id, registry)` | Retrieves a registered report from a named list or environment. It does not read a file path. |

### Compare datasets with known unique keys

This example runs entirely offline:

<!-- sas2r-example: offline keyed-comparison -->
```r
library(sas2r)

reference <- data.frame(USUBJID = c("01", "02"), AVAL = c(10, 20))
candidate <- reference[c(2, 1), ]
comparison <- compare_datasets(
  base = reference,
  comp = candidate,
  keys = "USUBJID",
  profile = compare_profile(abs = 1e-8, rel = 0)
)
passed(comparison)
dataset_file <- tempfile(fileext = ".md")
write_comparison_report(comparison, file = dataset_file)
stopifnot(passed(comparison), file.exists(dataset_file))
```

For a saved migration, substitute
`haven::read_xpt("data/reference/adsl.xpt")` and
`readRDS(file.path(result$outputs_dir, "datasets", "adam", "adsl.rds"))`.
Named-library output files retain their library subdirectory. This reads the
saved outputs and writes a separate comparison report; it does not rerun the
bundle or change its recorded status.

### Compare repeated records or infer row keys

<!-- sas2r-example: offline aligned-comparison -->
```r
reference <- data.frame(USUBJID = c("01", "01", "02"), AVAL = c(10, 11, 20))
candidate <- reference[c(2, 3, 1), ]
target <- list(
  target_id = "adam.example",
  logical_dataset = "adam.example",
  role = "output",
  contributing_unit_ids = integer()
)
report <- compare_aligned_outputs(reference, candidate, target = target)
print(report)
report$structure
report$alignment
report$mismatches$total_mismatch_cells
report$resource_state
report$truncated_fields
alignment_file <- tempfile(fileext = ".json")
write_comparison_report(report, file = alignment_file)
stopifnot(report$mismatches$total_mismatch_cells == 0L,
          file.exists(alignment_file))
```

`passed()` does not accept this report class. Inspect missing/extra columns,
column types, unmatched rows, mismatching cells, meaningful ordering, and
comparison completeness together. Zero reported cell differences alone do not
establish a match. Ambiguous pairing, unsupported types, or resource limits leave
evidence unresolved. `truncated_fields` distinguishes capped examples from
omitted structural or other evidence. Use `jsonlite::read_json()` to inspect a
saved JSON file as a list; `read_comparison_report()` is for registered objects.

### Establish that the references are comparable

Use SAS references from the same source programs, input snapshot, formats,
macros, and parameters. An `.xpt` filename alone does not establish provenance.
Confirm population and output definitions, then choose row keys that mean the
same thing on both sides. Different analysis visit numbering, for example, can
make identically named key columns unsuitable for matching.

Start a discrepancy investigation with missing/extra variables and row counts,
then inspect value differences and the responsible SAS derivations. If a source
KEEP statement requests 18 variables but the reference has 55, determine which
specification is intended before asking a fixer to add the missing variables.
Do not drop those columns merely to obtain a passing comparison. An independent
R reconstruction can help attribute differences, but it is not a SAS execution.

### SAS dates

SAS stores a date as a number of days from 1 January 1960, with a format that
shows the number as a date. A SAS dataset read into R shows such a column as a
`Date`. Generated R keeps the number, because that is what the SAS program
computes with.

The generated program says which columns of a dataset carry a SAS format,
where it writes the dataset, as the SAS `FORMAT` statement did. A column given
a date format is stored as a `Date`. Inside the generated programs nothing
changes: `lib_read()` returns the SAS day number for such a column, so a later
program computes exactly as the SAS does.

This example runs entirely offline:

<!-- sas2r-example: offline declared-date-format -->
```r
library(sas2r)

local({
  folder <- tempfile("adam")
  dir.create(folder)
  .sas2r_registry <- list(
    adam = list(read_path = folder, write_path = folder, engine = "rds", write = "rds")
  )
  # 23435 is 29 February 2024 as a SAS day number; ADY is a count of days.
  adae <- data.frame(USUBJID = "01", ASTDT = 23435, ADY = 12)
  lib_write(adae, "adam", "adae", formats = c(astdt = "yymmdd10."))

  stored <- readRDS(file.path(folder, "adae.rds"))
  read_back <- lib_read("adam", "adae")
  stopifnot(
    inherits(stored$ASTDT, "Date"), format(stored$ASTDT) == "2024-02-29",
    identical(stored$ADY, 12), identical(read_back$ASTDT, 23435)
  )
  unlink(folder, recursive = TRUE)
})
```

Two checks stand behind a declaration, and a program that fails either is sent
back for repair:

- It is written out in the program as `c(column = "format.")` with string
  constants, so what a program declares can be read from its code and cannot
  depend on a file read while it runs.
- The format is one the SAS source gives that variable in a `FORMAT` or
  `ATTRIB` statement, or one the source uses in a statement whose variables
  cannot be read by name (a macro reference, a list such as `x1-x5`, a
  `format=` option).

A reference dataset decides nothing. The same programs write the same column
types with or without one, and the reference is compared afterwards. A
date-like name, a plausible day number, or a date in the reference types
nothing.

How a format is inherited from a dataset a step reads, and lost when a variable
is dropped, is part of translating the program. The `sas-formats-and-dates`
skill gives those rules to the translator, the reviewer and the fixer. The
checks above show that a declaration was not invented. They do not show that
the format reaches the output: a format the source gives a variable that is
later dropped and created again could still be declared by a mistaken
translation. With a reference, the comparison reports that as a type
difference.

The run report's "Date Columns" section lists each column stored as a date with
its format, each declared column left as a number with the reason, and each
column the reference stores as a date that the program does not declare. A
column left as a number against a date in the reference is still reported as a
type difference, and its values are not compared.

A date column read from an input file arrives as a `Date` and, passed on
untouched, is written as one. A dataset whose name is worked out while a
program runs is read back as day numbers within that run; a program run on its
own in another session reads it as stored.

The formats covered are the ones the installed haven package reads back as
dates from a SAS file, because a reference dataset is read with haven. With
haven 2.6.0 or later that is every SAS date format, such as `DATE`, `YYMMDD`,
`MONYY`, `YYQ` and `JULIAN`. With an earlier haven it is `DATE`, `YYMMDD`,
`MMDDYY` and `DDMMYY` with their separator variants, `E8601DA`, `B8601DA`,
`IS8601DA` and `WEEKDATE`. Datetime and time formats are not covered and stay
numbers.

haven 2.6.0 also reads more columns of a SAS file as dates, date-times and
times than earlier versions did, in input files and in references. Run a
migration again after upgrading haven, so the generated programs match the
columns they now read.

---

## 3. Source Authority & Library Discovery

1. **Point-of-Use Source Authority**: An accessible `LIBNAME` statement in SAS source code is authoritative for its scope.
2. **Configured Fallback**: `libraries:` definitions in `_sas2r.yml` supply bindings only when a source libref is absent or unresolvable.
3. **No Member Fall-Through**: A missing dataset member under an accessible source root does not fall through to a configured fallback directory.
4. **Explicit References**: Reference outputs are not found by scanning library folders. The migration gate compares only against the reference paths listed in `_sas2r.yml`, with optional per-target key/tolerance assertions.

---

## 4. Data & Model Privacy Boundary

`sas2r` processes datasets locally and controls which evidence enters model requests. Source code, comments, paths and execution diagnostics can still contain confidential information; these controls are not automatic de-identification. See the [full privacy explanation](model-privacy.md).

- **Dataset Files Are Processed Locally**: Dataset reading and comparison happen in the local R process or its subprocesses. The normal translation workflow does not attach complete dataset or TLF files to model requests. Values already embedded in source code or comments may still reach the model; records, previews and raw runtime logs are excluded.
- **Default Model Evidence**: Source and generated code, input schema metadata, helper interfaces and execution diagnostics. Reference comparison summaries, digests, values and reports do not enter code-writing requests or tools; project overrides cannot restore the comparison tool.
- **Agent evidence**: Both `code_only` and the legacy `bounded` policy exclude dataset row numbers, subject identifiers, key values, cell values, previews and raw runtime messages. Focused investigation receives only approved aggregate patterns; fixers and candidate acceptance remain reference-blind. Full comparisons stay local. See [model privacy](model-privacy.md).
- **Data Residency Compliance**: Organizations must ensure configured model endpoints comply with their enterprise data residency and privacy obligations.

---

## 5. Audit Mode & Metering

Model settings, usage and saved comparison evidence can be inspected locally; the audit logs are not complete prompt transcripts:

- **Audit Mode**: The standalone comparison functions above read data and create reports without an LLM or model calls. In `sas_translate()`, `llm = NULL` can still use the provider from configuration; use `usage_limits = list(max_calls = 0)` to prevent provider requests.
- **Caps & Truncation Flag**: Comparison reports use fixed content caps. Whenever a cap omits detail, `truncated = TRUE` is set in the serialized report. These caps do not de-identify values in the retained examples.
- **Metadata-Only Usage Ledger**: Model interactions append request records to `<out_dir>/.sas2r/usage.jsonl` recording token counts and spend without saving prompt bodies.
- **Unknown Cost**: Reported known spend excludes requests without usable pricing information. Check unknown-cost calls and effective limits alongside the dollar total.

---

## 6. Regulatory Review & Validation Disclaimer

> [!WARNING]
> **THIS IS NOT PARITY**: Output comparison reports evaluate equivalence against supplied reference files under specified tolerances. Successful comparison does not replace the double programming that your statistical programming process requires, or regulatory validation procedures.

For required metadata and structure checks in a migration, see
[clinical QC profiles and preflight](clinical-qc-preflight.md).
