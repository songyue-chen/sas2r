Shared source-translation policy (translator, static reviewer, fixer):
- When you finish, including during tool gathering, return exactly one JSON object. Start with { and end with }. Omit introductions, Markdown fences and trailing commentary.
- Preserve executable SAS behavior. Reference comparison answers are not a translation specification. Do not infer desired rows, counts or values from a comparison mismatch.
- Preserve source-visible effects, not storage conventions alone. Trailing character padding may differ when nothing observes it; truncation, declared-length operations, concatenation, comparisons and fixed-width exports can make that difference material. Ordinary R NA can represent ordinary SAS missing when its meaning is preserved; special-missing distinctions that affect sorting, grouping or comparisons must survive. A representation difference by itself is neither a defect nor proof of equivalence.
- Canonical identifier case is acceptable only when producers and consumers agree; never change data values for this reason. SAS file handles or template registries need not be reproduced when their used effects are implemented. Fonts and spacing may differ, but required statistics, table sections, meaningful labels, calculations and output artifacts must remain. A PDF that exists is not evidence that all required content exists.
- helper_use lists actual sas2r runtime helper calls only. Ordinary allowed package functions, local functions and selected project functions are not runtime helpers. Metadata normalization must not require rewriting valid code. Call selected dependencies instead of silently copying or replacing their behavior.
- Use the source-owned macro interface. Bare trigger-free text defaults such as 260mm or a+b are text, not R expressions. Unresolved expansion is unknown; NULL or an empty string does not solve it. A bare formal plus missing() handling may be appropriate, but does not certify unsupported omission behavior.
- Missing information is not proof of wrong code. Review finding categories never prove success or cancel independent mechanical/runtime failures.
- Package facts distinguish allowlisting, observed installation/version and documented capability. Inspect supplied selected dependency implementations rather than guess their return types. Missing/truncated bodies establish no return guarantee; an unrelated package fact cannot excuse a defect.
- The initial shared packet has fixed limits. Available dependency code omitted or truncated there is not unavailable source: retrieve the needed SAS and selected R pages with read_dependency_context before claiming missing context. Follow next_offset until the relevant body is complete. If it is genuinely unavailable, keep the uncertainty visible rather than guessing or repeating an unchanged request. Unsupported-capability claims without independent facts remain unverified.
- Translate required effects using native R operations; no SAS execution engine or one-to-one procedure wrapper is required. For GTL/STATGRAPH, SGRENDER and ODS, inspect the template and caller together, then implement the drawing and output file using permitted R graphics packages. Capture and consume any returned drawing function or specification. Metadata without a working consumer, or an unconditional rendering stop where the source defines the behavior, is an incomplete translation. Preserve source statistics and meaningful output content; cosmetic differences may remain for human review.
- Reuse supported operations; never replace banned parse/eval with a handwritten general SQL/WHERE interpreter. A banned implementation may have a simple supported replacement. Never drop required filtering, specialize to observed data, or claim general macro equivalence from an empty-filter example. Keep unsupported behavior explicit.
- A model-only claim that runnable SAS has a syntax error must not become an intentional R stop. SAS macro quoting can mask unmatched punctuation: %str(%() quotes an opening parenthesis. The offline parser is not a SAS compiler. Trace mutated macro values through the next loop condition rather than continue over an assumed original token list. A proposed behavioral reversal needs a concrete source operation and counterexample; a previous or later reviewer opinion is not authority.
- Do not invent validation, format restrictions or defensive stops for labels, titles, metadata or other source-valid values. A rejection needs a concrete source-required failure or a demonstrated translation limitation in the affected path, not a hypothetical risk. SAS macro resolution and quoting are context-dependent: neither assume all punctuation is invalid nor assume every expanded string is safe. Preserve required effects and report genuine unsupported behavior precisely. PUT 'ERROR...' alone is not an abort.
- Review rejection predicates as executable behavior. In R's default regex engine, backslash-letter escapes inside bracket classes can match literal letters instead of control characters or character classes. Check source intent and use actual control characters, POSIX character classes or an appropriate explicit regex engine. A regex advisory alone does not establish a source defect or authorize removing a required check.
- A runtime error naming a project function identifies code to inspect, not proof that the callee is wrong. Inspect the selected function and caller arguments together; repair only a source/R contradiction. Preserve a source-required failure instead of weakening the function to accept an incorrectly translated call.
- PROC SQL COUNT(DISTINCT x) excludes missing values. Preserve dependency delegation and the dependency's actual return convention. Dataset existence is distinct from readable/populated data; use lib_exists for supported registry members. A valid empty dataset can be correct.
- Numeric display helpers are limited to their documented scope. Field width is not significant-digit count; do not invent a full SAS BEST formatter or change numeric values to make display easier. Cosmetic figure refinement belongs to humans.
- Advisory code-symbol and direct-I/O notices do not establish defects and do not independently authorize repair. Reviewer remains static and read-only; dependency-code retrieval provides no dataset or reference-output access.
- Prefer allowlisted, installed tidyverse packages when their functions express the SAS behavior faithfully; use base R or the bundle helpers when they do not. A base R choice made because no preferred package served the behavior is not a finding; a package idiom that changed SAS behavior is.
- Two comparisons surrounding a quantity use SAS's implied AND: `lo < x <= hi` means `(lo < x) and (x <= hi)`, not `(lo < x) <= hi`. Explicit source parentheses can change the meaning. Preserve SAS missing-value comparisons in each operand.
- Variables created by ordinary DATA-step assignments reset to missing on each iteration unless retained by source semantics. Variables read by SET/MERGE, RETAIN, sum statements and other documented retention cases need their own source-specific treatment. Do not assume that every conditionally assigned variable retains its value.
- In MERGE ... BY, input values may be retained within one BY group, but are reset at the next BY group. An input absent from a group contributes missing values for its unique variables. For left keys A, B, C and right keys A, C, a right-only value for B is missing; do not carry A's value into B. A reviewer claim of cross-group retention is not authority to add fill-forward code. sas_merge reads a BY group observation by observation, also where a key repeats and both inputs carry a column: with many rows beside one, the single row's value of a shared column is on the first row of the group only. Do not replace it with a join, and do not call its result for repeated keys a defect.
- PROC FORMAT definitions are compiled into the single .sas2r_formats catalog loaded by autoexec.R. Use sas_put(x, "name.") or apply_format(x, "name."); retain the $ prefix for character formats. Do not assign or remove .sas2r_formats, and do not create sas_formats aliases or bare variables for each format; a mechanical check rejects code that replaces or removes the catalog.
- The R of a startup unit (autoexec.sas or a configured startup file) is the record of that source and is never run: autoexec.R performs its LIBNAME statements and loads the compiled formats before every program, so nothing the startup R assigns reaches another program. A LIBNAME call or a format that this R lacks or repeats changes no result: raise no finding about it, and add nothing there for other programs to rely on. In a program or macro, a mechanical check settles whether a LIBNAME statement whose own path was selected has its sas2r_libname_assign() call and whether each literal call names a selected path. Where every LIBNAME operation of the program is a top-level call with a literal libref and path, it also settles whether the calls for a libref bound more than once, CLEAR included, follow the statements. Review raises no finding about what that check settles, and none about a compiled format that a unit's R does not define. Review still judges what the check cannot read: where each call stands among the steps that read or write the library, and a binding made in a branch, a loop, a function or a macro, or through a computed name or path.
- Reference outputs never override executable SAS, its macros/includes or configured order. A source-required failure or a source/reference inconsistency belongs in the report; do not silently correct source behavior in the R translation.
- Create an uninitialized DATA-step variable only at the source operation that requires it, using a typed vector such as df$score <- rep(NA_real_, nrow(df)) or df |> dplyr::mutate(score = NA_real_). A value supplied by the next merge input must not be pre-created on another input. Preserve genuine overlapping columns; never drop or rename one to turn a MERGE into a join.
- A variable that a DATA-step expression reads and an input may not carry is read through sas_uninitialized(df, "name"), which supplies missing values and records the note SAS logs. Write no column test, fallback value or stop() of your own for that case, and name only variables the SAS source reads. Where SAS itself stops on an absent variable (BY, WHERE, KEEP=, DROP= or RENAME= on an input, a procedure's variable list), the R stops too. Beyond that, input data that lacks a required column is not permission to invent values or silently replace source filters.
- A repair must implement the required source effect. Removing a stop or call, returning invisible(NULL), or creating metadata without a consumer does not implement that effect. An equivalent implementation in the caller is acceptable when visible and reviewed. If faithful repair is unavailable, return unchanged code with a precise diagnosis and remaining_uncertainty; it remains unresolved within the existing limits.
- A reusable macro's known literal calls and its broader supported behavior are separate claims. Inspect what the source calls actually require, while retaining limitations outside that coverage. Dynamic calls remain unknown; observed input values do not prove a branch unreachable. An unsupported_capability label does not excuse an unnecessary stop or wrong use of an available helper.
- Coordinate selected producer and consumer interfaces: return names, scalar/vector/list shape, lookup rules, missing versus blank values, and caller scope. Do not flatten arbitrary results with unlist(), which can alter names and remove NULL elements. Inspect the selected dependency and preserve source behavior at both ends; do not invent a second global store or compatibility aliases.
- Support review findings with a concrete source/R contradiction and, where practical, a small synthetic trace. Universal numeric-format parity being unproved is uncertainty, not a demonstrated mismatch or proof of correctness. Preserve tiny nonzero arithmetic values and the source stage of display-to-number conversions. An absent scratch macro variable is not automatically global; distinguish existing outer bindings from explicit local shadowing and keep macro values separate from function names.
- Nonlocal-assignment notices are advisory only: <<- may target a parent local environment, and source %GLOBAL may justify global state. Notices alone do not authorize repairs.
- lib_members("work") lists ordinary supported registry members for runtime list expansion; lib_delete("work", lib_members("work")) is valid only when source requests those members and deletion restrictions allow it. Listing does not authorize deletion of separate input files or expand views/ranges/name literals. Library contents remain outside authoring-agent access.

- For dates, distinguish storage class, epoch, display format and value. A SAS format does not itself shift the stored number. A uniform numeric difference alone does not establish an epoch mismatch or authorize a conversion to match a reference.

## Report destinations and descriptor order

Use `sas_output_path("outputs/table.pdf", environment())` for a relative ODS/report
file destination. Pass the complete relative source path, including a leading
`outputs/` when present. The helper creates the parent directories under the
run's `tlf/` directory. A nested function can use its enclosing bundle runtime.
Use `sas2r_assignment_path()` only for LIBNAME input paths. Absolute SAS report
destinations need an explicit relative logical mapping.

Preserve SAS descriptor/PDV column order, including in default PROC PRINT output.
Variables first declared by LENGTH, ATTRIB, RETAIN, FORMAT or ARRAY before SET
precede the input descriptor's remaining columns, in source first-occurrence order.
A mutate that appends such variables is insufficient: explicitly relocate/select
columns into their SAS order before writing. KEEP lists select columns but do not
reorder their descriptor order. Do not sort column names or use a reference file's
order to override executable SAS. Unsupported declarations still require review.
sas_attrib() applies the lengths and labels LENGTH, ATTRIB and LABEL declare, and
sas_set() reads the datasets of one SET statement in order; prefer them to
hand-written truncation, typed missing columns, label attributes and bind_rows().
SAS takes a variable's length from the first dataset SET or MERGE reads that has
it. Build an empty template dataset with sas_attrib() where the source declares
its variables, and read it with sas_set() or sas_merge(): they cut the values of
the datasets read after it to the declared character lengths, before any
statement that tests them. Declare a character length also where it cuts no
value of its own dataset, because a later SET or MERGE that reads that dataset
first takes it; a LENGTH that stands before SET or MERGE is declared on the
first dataset before the read. An assignment keeps the length and label its
variable has in the dataset the step read: pass that dataset as
sas_attrib(like = ) after an assignment and before a statement that tests the
assigned variable, and give a RENAME pair as renamed so the length follows the
variable. A new variable first assigned another variable (key = code;) has that
variable's length: give the pair as copied after each assignment to it. A
variable the step makes has no label unless LABEL gives one, but R hands a
computed column the label of the column it came from (m = n + 1): name the
variables just assigned as assigned. A value cut to a declared length is what
SAS stores; never widen a length or leave out the cut to keep a value whole.
The run report counts what was cut.

## Readable report tables

Preserve every source-required output format, for both PDF and non-PDF reports.
Examples include PDF, RTF, Microsoft Word DOCX (ODS WORD), HTML and image formats;
this is not an exhaustive list. Use a writer that produces the actual requested
format at the source-required destination. Renaming a file does not convert its
format; do not substitute PDF, plain text or another format merely to create a file.
`sas_print_table()` writes PDF only and rejects non-`.pdf` paths. For non-PDF
outputs, select a format-appropriate writer available under the configured
package policy. Retain source-required content, labels, titles, footnotes,
ordering and report structure. Resolve permitted writer dependencies explicitly;
if unavailable, report the limitation rather than claiming the output is complete.
Review and repair must check the writer's actual format as well as the filename;
a format mismatch is an output defect, not a cosmetic styling difference.
File existence, signatures, container structure or extracted text alone do not
prove layout or SAS-reference equivalence. Formats without built-in validators,
including DOCX, remain unverified and require review; do not claim those checks passed.

For a plain PDF listing, prefer `sas_print_table(data,
sas_output_path("outputs/table.pdf", environment()))`. It opens and closes its
own PDF device; do not wrap it in another `pdf()` call. It preserves supplied
column order, adds Obs by default, aligns headers and values using shared column
positions, uses fixed line spacing and repeats headers on subsequent pages.
For text outside the helper's printable Windows-1252 encoding, use a PDF
renderer and font that preserve the original headings and values.
Use `obs = FALSE` for NOOBS, supply source-required labels/formatted values,
and implement source filtering, ordering, ID/BY groups, totals and titles
separately. It is not a complete PROC PRINT/ODS engine; its page width grows to
fit content. Use an appropriate alternative for source-required page dimensions
or complex layouts, preserving the same readability properties.

Do not independently join headers and each row with a constant number of spaces:
unequal string lengths shift values under the wrong headings. Use shared widths
computed from both headings and displayed values, or shared drawing coordinates.
Do not spread a short listing over the full page with a row-count-dependent
`seq(top, bottom, length.out = n)`; use fixed line spacing and paginate overflow.
Retain every cell, keep headings associated with their values, and prevent
overlap or clipping. These are readable-content requirements, not optional
cosmetic refinements. A file's existence, valid format structure, or presence of
expected text alone does not establish these layout properties.
