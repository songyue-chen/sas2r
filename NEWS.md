# sas2r (development version)

- Static review guidance now covers lost SAS lengths and incorrect labels
  after assignments. Macro translators are prompted to use runtime values for
  dynamic `%DO` loops and DATA step arrays built from variable lists.
- Resume checks now include the packaged macro translation prompt. A change
  to the active prompt can cause translation to run again.
- Mechanical checks reject namespace-qualified tidy-evaluation pronouns
  and nested pronouns such as `.data[[.env$col]]` in generated code and
  helper patches. Inside a data-masking verb, use `.data[[col]]` or
  `.env$var` without a package prefix. The index in `.data[[col]]` already
  uses the calling environment. Outside the mask, use `df[[col]]`.
- Execution diagnostics identify data-mask errors, unexported objects
  verified against the R code, and related macros in the call stack.
  Bundle review can inspect a macro before changing its caller, even when
  R reports the outer macro call and the stack shows a deeper failure.
  The smoke failure remains in the report.
- Report explanations and package bug triage use one transport attempt
  and default to a 120-second timeout. Explicit timeouts now apply up to
  300 seconds. Bug triage reports recognized failure codes such as `timed_out`.
- Callee review errors omit credentials and terminal styling. Format
  guidance measures the longest available label even when some labels
  are missing.

# sas2r 0.6.8

- Shared macros can use an early standalone call for a smoke test. Callers
  that still need surrounding code no longer exhaust the revisit limit
  before a usable caller arrives. If no call qualifies, the final reason
  explains that the caller's context is required.
- The run summary groups deferred macro data flow checks when all affected
  calling programs completed in the selected passing bundle. Individual
  warnings remain available in `diagnostics$readiness$warnings`. Program
  completion does not establish which macro branches ran.
- Ordinary setup reviews can reuse their result when only downstream R
  changes. Reviewers can still read the consumers' SAS source. Bundle
  reviews retain access to both languages.
- Parallel translation reports a failed mechanical check once when an
  unchanged draft proceeds to repair. Changes to the revision, its binding
  or check inputs trigger fresh checks.
- Checkpoints saved by older versions require fresh translation. Using
  `resume = TRUE` after upgrading may incur provider charges.

# sas2r 0.6.6

- Translation diagnostics retain each component's initial fallback reason,
  including when several parallel workers fall back at once. Once a selected
  repair replaces the fallback, the initial failure no longer triggers a
  baseline warning or changes a passing run to `needs_review`.

- Reports identify unavailable source mismatch reviews separately from
  translation failures. Resume retries unavailable reviews and reuses
  completed reviews when their context still matches. Stored provider
  errors omit terminal styling.

- Agent retries stop when failed calls and backoff consume the shorter of
  the HTTP timeout and five minutes. The default remains two retries for
  brief failures. Set the R option `sas2r.agent_transient_retry_limit` to
  change that count. Two consecutive provider failures or ten minutes of
  failed requests and backoff in one review stop further mismatch requests
  in that pass. The report identifies skipped components.

- Agents receive referenced compiled formats and macro call excerpts.
  The R options `sas2r.guidance_body_limit` and `sas2r.guidance_packet_limit`
  control the size of dependency excerpts and the full guidance packet.
  Small packets keep context identifiers and fact descriptions intact.
  Agents are asked to finish with a single JSON object. Prompt and helper
  reference changes may require regeneration of saved translations.

- Generated code may omit `lib_write()` formats or use `formats = NULL`
  when SAS declares none. Lint explains how to write literal declarations.

- AI bug triage now shares code space among programs and languages and
  prioritizes relevant excerpts. Its default context limit rises from 24,000
  to 96,000 characters. Set the R option `sas2r.package_bug_context_limit`
  to change it. Larger requests can cost more.

- Mismatch reviewers see which columns also differ in upstream datasets.
  Run summaries group deferred WORK input and macro data flow checks when
  all affected programs completed in the selected bundle. The readiness
  diagnostics keep the full list.

# sas2r 0.6.5

- When resuming a translation, check that each saved program has exactly
  one active evidence record and that it belongs to the selected revision.
  An inconsistent checkpoint triggers regeneration with a message. This
  may require new provider calls.

- Speed up comparisons with repeated keys by skipping groups found in
  only one dataset. The comparison still reports all missing and extra rows.

- Read a BY group in `sas_merge()` observation by observation, as `MERGE`
  does. Where a BY value repeats in one dataset and both datasets carry a
  column, the single row's value of that column is on the first row of the
  group only. Where a BY value repeats in both datasets, the rows are paired
  in order, the SAS note "MERGE statement has more than one data set with
  repeats of BY values" is signalled as a message, and the run report lists
  the merge under the SAS log notes. Before, `sas_merge()` stopped with an
  error in both cases, so a program with such a merge could not run.

- Stop `sas_merge()` on a variable that is character in one dataset and
  numeric in the other, as SAS does, and on one that R cannot give a single
  type, such as a date beside a plain number. Before, where no BY value
  repeated, the numbers were turned into text or the two kinds of value were
  mixed in one column without an error. Whole and fractional numbers are
  combined as numbers, and a column with no value yet takes the type of the
  other dataset's column.

- Keep the label and the SAS format of each column in `sas_sort()` and
  `sas_merge()`, in `sas_merge()` from the first dataset that has one. Before,
  both returned the columns without them, so a label a program had set was
  lost at the next sort or merge.

- Add `sas_set()` and `sas_attrib()` to the runtime. `sas_set(a, b)` reads the
  datasets of one `SET` statement one after the other: variables in the order
  SAS meets them, names matched in any letter case, and the label and format
  of each variable from the first dataset that has one. `sas_attrib()`
  applies the lengths and labels that `LENGTH`, `ATTRIB` and `LABEL` declare:
  a character length cuts longer values, a declared variable the data lacks
  is created missing, and a variable declared with the other type stops the
  program, as it does in SAS. A character length counts bytes of UTF-8 text,
  as SAS counts bytes, with the same result in every locale. A logical flag
  declared numeric becomes 1 and 0. `sas_set()` stops on a dataset with two
  columns that differ only by letter case.

- Apply the lengths of the first dataset in `sas_set()` and `sas_merge()`.
  SAS takes a variable's length from the first dataset that has it, which is
  how a program that reads an empty template dataset first fixes the length of
  every variable. A character length declared through `sas_attrib()` now
  stays with the column, also when the dataset is written with `lib_write()`
  to a library stored as rds and read back with `lib_read()`, and `sas_set()`
  and `sas_merge()` cut the values of the datasets read after it to that
  length. A dataset without declared lengths cuts nothing. The length is
  ignored once R code renames the column or gives it a longer value.

- Keep the length and label of a variable when a DATA step assigns to it, as
  SAS does. `sas_attrib()` takes the dataset the step read as `like` and gives
  each assigned column the label it has there, cut to the character length
  declared there; a length in `lengths` then counts only for a variable that
  dataset lacks. Its `renamed` argument moves a declared length to the name a
  `RENAME` gives the variable. Translation by rule adds the call after each
  assignment and each `RENAME`, so a value longer than its variable is cut
  before the next statement reads it, and it gives a new character variable
  the length of the first quoted literal assigned to it. A new variable first
  assigned another variable, as in `key = code;`, takes that variable's
  declared length through the `copied` argument. Before, such a step kept
  the longer value, and a comparison or a later `MERGE` saw it whole.

- Give a variable that a DATA step makes no label, as SAS does. R hands a
  computed column the label of the column it came from, so after `m = n + 1;`
  or `key = code;` the new variable was saved with the label of `n` or
  `code`. `sas_attrib()` takes the names of the variables just assigned as
  `assigned` and removes that label from one the dataset in `like` lacks; a
  label for it is given in `labels`. Translation by rule names each assigned
  variable. A length that came along with a copied column is removed as
  well, so a copy renamed to the name of its source is not taken for that
  variable by a later `SET` or `MERGE`.

- Count the values cut to a declared character length. `sas_attrib()`,
  `sas_set()` and `sas_merge()` signal a message when a value loses
  characters, and the run report lists each case under the SAS log notes: the
  kind of statement, the variable, its length, the longest value in bytes,
  how many values were cut out of how many, and how many statements the
  counts cover. No value is shown. A variable for which a dataset read later
  declares a longer length is listed as well, as SAS warns of it. The note
  does not change a run's status and starts no repair.

- Take the label and the SAS format of each variable in `sas_set()` from the
  first dataset that has one, also where a later dataset supplies a labelled
  column.

- Give no values from `sas_if_else()` where an operand has no rows. Before, a
  constant beside a column with no rows gave one value, and assigning that to
  a dataset with no rows stopped the program.

- Send back a reviewer answer whose verdict is `repair_required` while none
  of its findings is graded material or high, within the existing retry
  limit. The repair of a run takes only material or high findings, so such a
  verdict left a program blocked there with nothing to repair. Findings
  graded lower stay on the record beside a clean verdict, and the run outcome
  now lists them for a person to read. A repair verdict whose material or
  high findings all wait on a dependency, cite no SAS or R evidence, or are
  left to human judgment is listed in the run outcome with that reason, apart
  from the reviews a repair takes.

- Report a generated program that lacks the `sas2r_libname_assign()` call for
  a `LIBNAME` statement whose own path the run selected, or that replaces or
  removes the compiled format catalog `.sas2r_formats`, as a failed mechanical
  check. The program is sent back with the call to add. Before, a reviewer
  had to notice either case. Nothing is asked of the R of a startup file: it
  is never run, and the translation rules now say so and tell the reviewer to
  raise no finding about a `LIBNAME` call or a format it lacks.

- Check the order of the `LIBNAME` calls for a libref that a program binds
  more than once. A program that assigned a libref to one folder, read it,
  and assigned it to a second folder passed the check with one call, or with
  the two calls reversed, and then read both times from the same folder. The
  calls now have to follow the statements, `LIBNAME ... CLEAR` included. This
  is checked where every such call is a top-level call with a literal libref
  and path; the reviewer still judges the other cases and where each call
  stands among the steps that read the library.

- Record why an answer written before the tool phase ended was not used. The
  model log gives the reason, an answer that a role's own check rejected is
  counted apart from one that does not match the output schema, and the check's
  findings are sent with the request for the final answer. The usage summary
  shows the accepted answers for each role. An answer that leaves out a field
  the schema allows to be null is read with null for it.

- Do not accept a review whose verdict contradicts the rest of its answer. A
  reviewer answer that says no material finding was found is sent back, with
  the contradiction named and within the existing retry limit, when it lists
  a material finding, lists a high-severity translation defect supported by
  SAS and R evidence, or reports `static_runnability: material_issue`. If the
  answer stays inconsistent, the review is recorded as unavailable and the
  program needs review; the findings are kept in the record. The
  contradiction alone never starts a repair. Before, such a program could be
  reported as validated.

- Record a text assertion on a PNG or JPEG output as not checked. Text drawn
  in an image cannot be read back, so the output is marked `needs_review`.
  Before, the output passed without the text being looked for.

- Track input files read through a library that only a `LIBNAME` statement in
  the SAS source binds. A change to such a file during a run blocks the run,
  and a change between runs makes `resume = TRUE` discard the saved work, as
  for a library bound in the configuration. Only the members the source
  names are tracked, and a member the study itself writes is not. A name
  counts where a statement reads the dataset and also where it is an argument
  of a macro call, the default of a macro parameter or the value of a macro
  variable. A name in a quoted string counts only where SAS takes the string
  as a dataset name or as code: the dataset of a hash object, `OPEN()`,
  `EXIST()`, `CALL SYMPUT`, `CALL SYMPUTX` and `CALL EXECUTE`. A member the
  source names is tracked as it appears and as it goes, so a member that
  `EXIST()` tests for blocks the run when it is created or removed during
  the run. The tracking covers a folder whose name starts with a dot below a
  configured library, which the listing of that library leaves out, and a
  folder that a link in a configured library points into: the link covers
  the one file it points to. A member that is itself a symbolic link is
  tracked as a member of its own, by its name and the content it points to:
  the run is blocked when the link appears, goes or is pointed at a file
  with other content during the run, also where the files are tracked
  through a configured library and stay as they were. Pointing a link at
  another file with the same bytes is no change, as replacing a file by a
  copy of itself is none. A link to nothing, and a link in a configured
  library to a file in the output directory, are tracked as being there,
  without content. Where the source binds one libref to several folders, a
  member is tracked in the folder that holds it: a member that moves from
  one of these folders to another blocks the run and makes `resume = TRUE`
  discard the saved work, though its name and its content stay the same.
  A member is tracked under its own name also where a link in a configured
  library points to its file or to its folder: such a link keeps its name
  and its content while the member moves or appears and the link is pointed
  after it, so the link alone would not show the change. Where the path in
  a `LIBNAME` statement passes through a symbolic link, the folder the path
  leads to is tracked as well: pointing the link at another folder blocks
  the run, also where the other folder holds the same files. On Windows R
  cannot read a link. There the folder is tracked wherever the path leads to
  another folder than it names, as it does through a junction, and a link to
  nothing is not tracked as being there.
  An input file that the source names inside the output directory is
  refused with a request for a separate output directory, as a configured
  library there already was.

- Mark a run `needs_review`, with the reason `untracked_input`, when its
  programs read a file that was not tracked for changes. This happens when a
  library is bound only by a `LIBNAME` statement in the SAS source and the
  member name is put together while the program runs, for example from macro
  variables. The same holds when the programs only test whether such a
  member is there, with `lib_exists()`, or list the members of the library,
  with `lib_members()`: no file is read, but the result rests on files that
  were not tracked. The report names the file, the place where a member was
  looked for and not found, or the folder that was listed. A member that is
  a symbolic link is judged by its own place in the library, so a read of
  it or a test for it under such a name needs review even where the file it
  points to is tracked. The other way round, a file that only a link
  elsewhere points to needs review when the programs read it or test for it
  under such a name in its own folder. So does a link to nothing or to a
  file in the output directory that a configured library holds only through
  a link to its folder. A test for a member the run wrote itself, or in
  `WORK`, needs no review. Binding the library in the configuration tracks
  every file in it. A file in the output directory that the run did not
  write itself, such as a dataset an earlier run saved there, counts as
  well, and the report then asks for a separate output directory. Before,
  such a run could be reported as `migration_ready`.

- Report in `sas_preflight()` the input file the generated R reads. When a
  library folder holds one member in several formats, the configured engine's
  file comes first, as in the read itself. Before, preflight always named the
  RDS file.

- Refresh saved work on `resume = TRUE` when the model behind a `tiers` entry
  changes. Before, only the adapter's base `model` was compared, so a review
  made by one model was reused after the tier was pointed at another.

- Refuse a scanned project whose SAS source files changed after the scan.
  `sas_translate()` and `sas_preflight()` stop with a rescan instruction and
  write nothing. Before, the code came from the scan and the review read the
  edited file.

- Rule-based translation follows SAS in more cases:
  - `PROC MEANS` and a `PROC SQL` summary compute every statistic from the
    input when an output name equals the name of an input variable, as in
    `mean=x n=n_obs`. Before, a later statistic was computed from the first
    result. In a grouped `PROC SQL` query, a summary named like the grouping
    column takes that column's place in the result. A query that also
    selects or orders by the grouping column under that name, and a
    `PROC MEANS` statistic named like the class variable, are left to the AI
    translator.
  - `KEEP` keeps the variables in the order of the dataset, not in the order
    the statement lists them.
  - `PROC SQL` writes the columns of the `SELECT` list, in that order, also
    for a grouped query, and `ORDER BY` may name a column the query does not
    select.
  - A division by zero gives a missing value: `x / y` is written as
    `x / dplyr::na_if(y, 0)` unless the divisor is a nonzero constant.
    Before, the result was `Inf` or `NaN`, and a later comparison treated
    `Inf` as a number.
  - Arithmetic to the left of `IN` is done first: `a / b in (1, 2)` tests
    the quotient, as `(a / b) in (1, 2)` does. Before, the generated R tested
    `b` alone and divided `a` by the answer.
  - Special missing values (`._`, `.A` to `.Z`) compare as in SAS: each is
    equal only to itself, and they sort before every number. `x = .` no
    longer selects `.A`. The literals `.A` to `.Z` and `._` are translated
    as tagged missing values, and an `IN` list that holds a missing value
    matches that missing value only: `x in (., 1)` no longer selects `.A`.
    One limit remains: SAS gives `.` for a calculation on a special missing
    value, while R keeps the tag, so a calculated value does not compare
    equal to `.` in rule-based code. `sas_missing()` is true for both.
  - `PROC SORT NODUPKEY` is translated to `sas_sort(..., nodupkey = TRUE)`,
    a new argument. BY values are compared as SAS compares them: trailing
    blanks are ignored, a blank value equals a missing one, and special
    missing values stay distinct. The first row of each BY group is kept.
  - `sas_sort()` treats the missing values of a character, integer, logical
    or factor BY variable as one value, so a later BY variable orders the
    rows that share it. Before, such rows kept their input order whatever
    the later BY variables held.

- The header of a generated program names no translation route. Before, a
  program written by the AI translator was also labelled a deterministic
  translation.

- Require a PDF output to end with `%%EOF` on a line of its own, and find
  that line when the file holds binary data near its end. Before, a complete
  file with such data could fail the structure check, and a file that had
  lost only its last line passed it.

# sas2r 0.6.2

- Work with haven 2.6.0. That version keeps a column's SAS format in a new
  attribute and reads every SAS date format as a date. A dataset read from a
  SAS file now has the same column attributes with haven 2.6.0 as with earlier
  versions, so format checks and format comparisons give the same result, and
  nothing haven-specific is carried into a dataset a program writes. A column
  given a date format is stored as a date for every format the installed haven
  reads back as one: every SAS date format with haven 2.6.0, the earlier list
  with an earlier haven.

- Send requests to Anthropic as a stream, so the connection stays active while
  the model works. A network that closes a silent connection after a fixed
  time no longer ends every long request. Requests for native structured
  output are still sent whole. With ellmer 0.5.0 or older, the provider's
  reasoning-token count is not recorded for a streamed request; output-token
  totals are unchanged.

- Report when several model requests fail at the same elapsed time. That
  pattern points to a time limit on the network or at the provider, not to
  random failures, and the run report, the start-here page and the end-of-run
  summary now say so.

- Read a variable no input supplies as missing, and report it, as SAS does.
  A DATA step that reads such a variable does not stop in SAS; it logs
  `NOTE: Variable X is uninitialized.` Generated programs now call the new
  runtime helper `sas_uninitialized()` for that case. Before, a generated
  program either stopped or filled the missing values without saying so. The
  run report, the start-here page and the end-of-run summary list each note
  under "SAS log notes". A name written in the call must be one the SAS source
  uses. Where SAS stops on an absent variable (`BY`, `WHERE`, `KEEP=`,
  `DROP=`, `RENAME=`, procedure variable lists), the generated R still stops.

- Store a SAS date as an R `Date` in the datasets a migration writes. SAS keeps
  a date as a day number with a date format; generated programs still compute
  with that number, so date arithmetic is unchanged. The generated program
  states the format where it writes the dataset, as the SAS `FORMAT` statement
  did: `lib_write(df, "lib", "member", formats = c(visitdt = "date9."))`. A
  column given a date format is stored as a date, and a later program that
  reads the dataset with `lib_read()` receives the day number again. The
  result is the same with or without a reference dataset: a reference is
  compared afterwards and decides nothing. A declaration must be written out
  in the program and must be a format the SAS source gives that variable, or
  the program fails its checks. A new skill, `sas-formats-and-dates`, tells
  the translator, reviewer and fixer how SAS formats are inherited and lost.
  The run report lists each column stored as a date, each declared column left
  as a number with the reason, and each column a reference stores as a date
  that the program does not declare. A reference comparison of a date column
  now checks the calendar date; before, the column failed on type and its
  values were not compared. Datetime and time formats are not covered and stay
  numbers.

- Fix `lib_write()` for a library written as XPT. Every write failed with
  "A provided name contains an illegal character".

- Pair rows on the comparison keys you configure. The migration gate checked
  that configured keys (`comparison_rules$keys` or a target's `keys`
  assertion) were present and then paired rows on keys taken from the source
  or guessed from column names. Configured keys now come first. If they
  repeat, rows are paired inside each key group and are never paired across
  different key values. Inside a group, rows pair on a key from the source or
  from column names when it tells the group's rows apart on both sides, and
  the record then lists the configured keys followed by that key. Otherwise
  the rows of the group are matched by content. The comparison record now
  names the keys rows were paired on and, separately, the keys that were
  configured. A dataset compared with configured keys can get a different
  result than before. `compare_datasets()` is unchanged.

- Reduce repeated model requests during translation, review and repair, and
  keep request content stable between calls so providers can reuse cached
  prompts.

- Give the translator more context for programs that are only partly
  translated by rule. Requests for these programs can be larger, so existing
  request-size or token ceilings may need raising.

- Bring `sas_merge()` and `sas_sort()` closer to how SAS compares and orders BY
  values, including blank and missing values. Both now stop on inputs they
  cannot handle reliably instead of guessing.

- Parse model output more strictly. This raises the minimum jsonlite version.

- Give repair, triage and the run report a clearer description of execution
  failures in generated code, including row-size failures that were previously
  reported as unclassified. A failure is described the same way whether it is
  found when one program is checked or when the whole project is run.

- Remove settings and internal code that had no effect. A configuration file
  that sets `verification` is now rejected, with a message saying what to use
  instead.

- Split SAS statements more faithfully. A semicolon inside a `%str()` or
  `%nrstr()` argument no longer ends the statement, and a marked quotation mark
  such as `%'` no longer hides the code after it. Plain instream data
  (`datalines`, `cards`, `parmcards`) ends at the first line that contains a
  semicolon, as in SAS, so a block ended by `run;` no longer absorbs the rest
  of the file. `datalines4` and its relatives end only at `;;;;`. Sources with
  none of these constructs are split exactly as before. Where an argument or a
  `datalines4` block is never closed, the previous splitting is used and
  preflight lists an advisory `scanner_fallback` finding.

- Check the comparison summary a model may see against its closed format
  before every request that carries it. A summary that does not fit is
  withheld with a warning and recorded in the run diagnostics; the run
  continues.

- Give opt-in AI bug triage (`migration.bug_reports: true`) the evidence to
  judge whether a failed output is the package's doing. For each differing
  column of a failed dataset the request now says whether the SAS source and
  the generated R assign it or only pass it through, which runtime helpers
  handled it, what type sas2r told the translator it had, and whether a type
  difference holds the same values in another representation (a SAS day
  number against a date, for example). It also carries the comparison's own
  decisions (row keys and where they came from, tolerance, file types), who
  wrote each program (rules, model or repair), and difference classes that
  repeat across outputs. A finding now names the package step it suspects.
  These facts are column, program and helper names and fixed words: no data
  values, counts or paths. The compared datasets are read a second time on
  your machine for this. Triage is still one request, and runs with the
  option off are unchanged.

- Show the issue draft for a possible package bug on the start-here page, and
  build it from what the run recorded. For a finding about an output the
  draft gives the output's name, the failed check, the comparison keys you
  configured and the keys rows were paired on, the pairing method and the row
  counts. "Records paired" and "row matching ran to its end" are separate
  facts: matching can finish and still leave rows unpaired. What sas2r
  recorded and what the AI suggested are under separate headings.
  `sas_bug_report()` saves the same draft as a Markdown file. The draft is
  built on your computer from the saved report: it is sent nowhere, asks no
  model and runs no example. A finding saved by an earlier version exports
  what it has and says that the comparison details could not be linked.

- Name the key column that keeps rows unpaired, in the issue draft. When a
  reference comparison leaves rows unpaired on both sides, the comparison
  matches those rows again with one key column left out. Where the other key
  columns name one unpaired row on each side, it records the column, the
  number of pairs found and the number of unpaired rows where the column is
  missing on each side, and the draft shows them. The record holds names and
  counts only. It stays on your computer, is not part of any model request,
  and changes neither the pairing nor the result of the comparison.

- Write the sentences an issue draft takes from the run and from the model as
  literal text in the Markdown file `sas_bug_report()` saves. Each is on one
  line, inside code marks, so nothing in it is read as Markdown when the draft
  is pasted into an issue: a name such as `_TYPE_` keeps its underscores, and
  a line break, a `#` or a user mention in the model's text does not start a
  paragraph, a heading or a notification. The start-here page already showed
  these sentences as plain text.

- Show more cost detail in the run reports and the printed summary: the share
  of input tokens read from the provider's prompt cache, completed requests and
  tokens for each role, and how many answers were accepted before the tool
  phase ended. `report.json` carries the same figures under `usage`.

- Correct the guides on resuming after a package upgrade. A checkpoint is
  reused only by the sas2r version that saved it, so `resume = TRUE` after an
  upgrade regenerates translations with new model calls. The guides previously
  said a version change alone did not. The behaviour has been this way since
  0.5.5; only the documentation changes.

- Remove the unused `read_comparison_report` agent tool. No translator,
  reviewer or fixer could be given it. A project skill that lists it under
  `tools` is now rejected as naming an unknown tool; delete the entry. The
  `read_comparison_report()` function is unchanged.

# sas2r 0.6.0 beta

- Reconcile late dataset reports against source-bound libraries before deferring
  execution, including literal dataset names passed to SAS macros. When a
  project program writes the same bound member, an existing file alone cannot
  clear the dependency. Set `migration.execution_order` to distinguish a read
  of the original input from a read of the regenerated member. After a declared
  writer, uncertain macro effects are recorded as advisories and the caller
  can execute. Components reuse the source scan's order information.

- Discover providers through the installed ellmer package for translation, review,
  repair and AI diagnosis. Existing provider IDs and configuration remain valid.
  Additional connectors use their ellmer constructor name without `chat_` as
  the provider ID.

- Add opt-in AI triage of possible package bugs (`migration.bug_reports: true`).
  The configured reviewer uses the run budget to explain suspected package
  defects and propose synthetic R examples where possible. `sas_bug_report()`
  writes the saved findings to Markdown with explicit reproduction status.
  The installed sample demonstrates draft export without SAS or an API key.
  Report diagnosis includes its response schema in the prompt for fallback
  JSON providers. Bug triage reports schema failures in the saved run report
  and includes dependency deferrals with the available member evidence.
  Missing-variable failures in generated functions now retain code-confirmed
  function and column names in AI evidence and saved triage reports, even
  when the reviewer finds no grounded package-bug suspicion.

- Reject non-`.pdf` destinations in `sas_print_table()` before opening a device
  or writing a file, including in exported runtimes. Upper- and mixed-case PDF
  extensions remain accepted. In headings and cells each tab becomes one space,
  and LF, CRLF and CR each start a new line. Text outside the PDF renderer's
  printable Windows-1252 encoding raise an error before the file is opened.
  Use a renderer and font that support the source text for these listings.
  Translation, review and repair guidance preserves
  all source-required PDF and non-PDF formats, including RTF, DOCX and HTML;
  changing a filename is not format conversion. Update saved translations that
  used this PDF helper for other formats. Saved bundles retain their embedded runtime;
  regenerate affected bundles before exporting to receive the new guard.
  RTF checks reject mismatched binary formats before attempting text extraction.
- Recognize DOCX report targets in output configuration as well as ODS WORD
  statements. Reports without built-in format validators, including DOCX, now
  require review instead of passing on file existence alone. Their format,
  content and layout remain unverified; this does not add a DOCX renderer.

- Add `sas_print_table()` for plain PDF listings with shared column positions,
  fixed line spacing and repeated page headers. Generated bundles carry the
  same renderer for standalone execution. Translation and review guidance now
  distinguishes broken header/value alignment, clipping and overlap from
  cosmetic styling. Existing saved translations must be regenerated or edited
  to use the helper; arbitrary PDF layout and SAS styling equivalence still
  require review.

- Normalize Gemini Interactions token usage with ellmer 0.5.1, keeping cached
  input, visible output, and reasoning tokens distinct. Exercise both current
  and earlier Gemini protocols in the offline provider contract checks.

- Preserve full relative SAS report paths under `outputs/tlf/`. For example,
  `table.html` and `outputs/table.html` are saved separately. Equivalent paths
  such as `./outputs/table.html` and `outputs/table.html` share one saved file
  and retain their individual contract assessments. Programs that
  consume reports from an earlier 0.6.0 development build should include the
  source `outputs/` prefix in the new path. Regenerate affected bundles and
  rerun them to recover reports that previously overwrote each other.
  Translated macros can now use `sas_output_path()` from a nested function.
- Check source column order for supported literal LENGTH declarations before SET,
  and supply a source-based repair diagnostic when generated columns are appended
  incorrectly. Unsupported declaration forms remain unverified.

- A successful bundle execution now supersedes earlier smoke failures for the
  same executed component binding. Historical failures remain visible, while
  outstanding review findings and output/reference checks still gate readiness.

- Preserve printing and invalid-argument execution diagnostics in reviewer and
  fixer evidence, including `invalid printing width`. Argument values and raw
  logs remain local.

- Give bundle repairs the actual attempt's startup snapshot, execution scope,
  and revision identities, distinguishing attempted code from the current
  selection. Related caller/callee context now carries the same revision labels.
- Retain applied and rejected repair outcomes, diagnoses, and rejection reasons
  in local run diagnostics and reports; make bounded prior outcomes available to
  subsequent repair attempts without treating them as established facts.
- Expand development regression coverage for repair context, execution evidence,
  and successful bundle reconciliation. Preserve the separate CRAN and full
  development test profiles and clarify reference-blind repair documentation.

# sas2r 0.5.8

- Make progress messages suppressible while preserving execution logs, and keep runtime state out of the global workspace.
- Package calls such as top-level `sas2r::lib_read()` now error when only a
  workspace registry is available. Source the bundle's `autoexec.R` into
  `runtime <- new.env()` with `local = runtime`, then use `runtime$lib_read()`.
- Resolve named formats from the bundle catalog and clarify startup and merge behavior.
- Preserve actual execution failures when preparing independent code repairs.
- Align smoke startup with bundle execution and report conflicting format definitions and unsupported widths.
- Correct internal help examples and keep default audit logs and example outputs in temporary directories.

- Improve startup library handling across preflight, execution and exports.
  Usable SAS startup paths take precedence over configured library fallbacks.
- Speed up SAS project scanning.
- Bug fixes for dependency handling, startup warnings and macro error diagnosis.
- Clarify saved output paths, runtime behavior and provider documentation.

# sas2r 0.5.7

- Add clearer dataset discrepancy reports with optional AI explanations and
  repair decisions.
- Improve repairs across programs and macros using related SAS and R code.
  SAS source remains authoritative; dataset row numbers, key values, cell values,
  subject identifiers and raw runtime messages stay out of AI diagnostic prompts.
- Improve SAS comparison-chain handling and translation guidance for DATA-step
  retention and dplyr style.
- Bug fixes for dataset dependency tracking, macro error diagnosis and review
  reuse; add advisory regex checks.
- Older saved checkpoints are invalidated by the updated evidence format.

# sas2r 0.5.6

- Add `migration.execution_order` for programs sharing a WORK session, with
  dataset reads following the latest preceding write.
- Add optional AI diagnosis of preflight failures, including setup suggestions
  and issue-report guidance. Use `diagnose = "off"` for offline inspection.
- Bug fixes for ordered dataset dependencies, macro effects, missing-input
  detection, execution timeouts and diagnosis budget handling.

# sas2r 0.5.5

- Improve installed examples, configuration help and run-status explanations;
  remove the PHUSE benchmark mode.
- Readiness requires at least one mandatory output and checks every scheduled
  component and unresolved lineage. Unsupported SAS behavior remains deferred.
- Bug fixes for SAS missing values, comparisons, rounding, character ordering,
  formats, MERGE behavior and include handling.
- Numeric comparisons now use absolute tolerance by default; relative tolerance
  is opt-in. Output checks respect configured ordering and date/time policies.
- Improve resume, repair diagnostics, budget enforcement and translation
  performance. Prevent concurrent writes to the same migration directory.
- Exports require an empty destination or explicit replacement of an earlier
  sas2r export. Standalone bundles additionally require `cli` and `vctrs`.
- Limit credentials and raw execution diagnostics available to agents.
  Untrusted generated R still requires external isolation.

# sas2r 0.5.4

- Prepare package metadata, documentation links and tests for CRAN submission.
- Store parsing and macro-index caches in temporary storage to leave input
  projects unchanged.
- Support quiet runs with `options(sas2r.progress = FALSE)` and
  `suppressMessages()`, while retaining saved diagnostics and returned results.
- Bug fixes for Windows paths, parallel-worker startup and platform-specific
  tests. Oversized worker configurations report the serial-run alternative.

# sas2r 0.5.3

- Prefer installed, allowlisted tidyverse packages for faithful translations;
  `dialect: tidyverse` is the default and `dialect: base` selects base R preference.
- Add tidyverse and graphics guidance, plus advisory code-style observations
  in translation reports.
- Simplify examples and make budget limits optional and explicit.
- Updated prompts and policies invalidate earlier resume checkpoints.

# sas2r 0.5.2

- Let translation, review and repair retrieve additional SAS and R dependency
  code; improve guidance for native R graphics and PDF output.
- Allow independent programs to execute when other branches have unresolved
  dependencies. Partial runs cannot be reported as migration-ready or validated.
- Improve runtime failure summaries, output coverage and missing-context reports.
- Bug fixes for library paths, dependency resolution, false missing-source
  findings and reader-versus-producer error diagnosis.
- Checkpoints from 0.5.1 or earlier are invalidated; regeneration can incur new
  model calls.

# sas2r 0.5.1

- Continue translating available source despite missing inputs, dependencies or
  cycles, while deferring execution that cannot be supported.
- Preserve completed work after individual component failures and let independent
  programs continue. Provider-wide, configuration and accounting failures remain terminal.
- Improve preflight recognition of SAS metadata, automatic macro variables and
  configured libraries; make unresolved dependencies and incomplete work clearer.
- Bug fixes for resume readiness and custom-adapter worker startup, with guidance
  for oversized configurations and serial execution.

# sas2r 0.5.0

- Add opt-in parallel translation and final reviews through
  `max_parallel_translations`, defaulting to one workflow. Dependency order,
  component review, repair and bundle validation remain enforced.
- Add preflight pipeline coverage checks and consistent console, log and HTML
  run summaries. Simplify the quickstart and provider guides.
- Coordinate parallel budgets, tool requests and usage accounting. With ellmer
  0.5.0+, `max_calls` counts individual requests, including tool continuations;
  existing budgets may need adjustment.
- Older ellmer and custom adapters without a process factory fall back to one
  workflow. `max_parallel_translations` and `max_tries` cannot both exceed one.
- Save component phases, review progress and repair allowances for resume;
  retain compatible version-8 revisions in version-9 checkpoints.
- Bug fixes for worker startup, relative output paths, dependency findings,
  crash recovery and manifest consistency.

# sas2r 0.4.5

- Consolidate reviews of unchanged components before bundle execution and reuse
  completed reviews and smoke checks when their context is unchanged.
- Preserve review progress and repair allowances across interrupted runs.
- Improve shared SAS semantic guidance, integration review and source-derived
  KEEP/DROP context; distinguish representation differences from lost behavior.
- Bug fixes for shared-helper repair checks and bundle-attempt reporting.
- Older checkpoints may regenerate. Review-context changes can refresh reviews;
  shared prompt, policy or runtime changes can also regenerate translations.

# sas2r 0.4.4

- Add registry-aware `lib_members()` and `lib_exists()` helpers and improve macro,
  merge, initialization and runtime guidance shared by all agents.
- Improve shared-helper repairs and investigation of missing outputs, preserving
  the retained runtime when a candidate is rejected.
- Avoid regenerating saved translations solely because the package version
  changes; distinguish focused reviews from full reviews.
- Add clearer repair progress, token-usage summaries and advisory code/output
  observations. Output-change summaries stay out of model requests.
- Bug fixes for helper declarations, package allowlists, macro defaults and
  missing-context handling. Generated R is not a filesystem sandbox.

# sas2r 0.4.3

- Keep reference comparison answers out of translation, review and repair
  requests; only source-grounded findings authorize code changes.
- Preserve correct source translations when references disagree, while keeping
  required reference failures unresolved.
- Bug fixes for repair regressions, shared-helper consistency, missing generated
  intermediates and preservation of completed review evidence.
- Clarify that source code, comments, paths, schemas and diagnostics may reach
  models. Omitting dataset previews is not automatic de-identification.

# sas2r 0.4.2

- Add an offline `START_HERE.html`, an editable bundle and separate outputs,
  reports and diagnostics, including access to failed or incomplete translations.
- Make manual bundle runs use `.sas2r_output_root` (default `bundle/output/`);
  `sas_write()` keeps automated results separately under `saved-outputs/`.
- Add one budgeted correction request for fixer parse/lint failures and improve
  shared guidance for macros, graphics and runtime helpers.
- Bug fixes for repair allowances, pending findings and downstream repairs.
  Clarify unresolved output names and output-family completeness.

# sas2r 0.4.1

- Provide exact source-derived macro interfaces to all agents and improve
  guidance for statistical defaults.
- Increase the default shared tool allowance to 30 per agent invocation,
  preserving explicit overrides and run-wide limits.
- Improve library reassignment and relative-path handling, with clearer
  missing-dataset diagnostics.
- Bug fixes for mechanical repair routing and tool-argument handling; report
  effective settings, package versions and tool outcomes more clearly.

# sas2r 0.4.0

- Share each agent's tool allowance across lookups by default.
- Default to two bundle-repair calls per component, subject to run-wide limits.
  Diagnose independent branches separately and rerun the full bundle for acceptance.
- Improve repair selection and reporting, preserving completed execution and
  diagnostic logs when temporary outputs are removed.

# sas2r 0.3.2

- Translate statically called macros from configured search directories, including
  their dependencies, into separate R files with generated interface tests.
  These tests do not establish SAS semantic equivalence.
- Stop before model calls when a called macro cannot be resolved; unsupported
  dynamic and nested macro forms remain explicit findings.
- Add `lib_delete()` for named datasets in writable libraries. Deletion that
  would expose an original input remains unsupported.
- Isolate smoke runs and preserve diagnostics; `keep_raw_attempts = TRUE` also
  retains partial datasets and replay scripts.
- Bug fixes for comparison-report tools, helper metadata, deferred retries,
  macro parsing, quoting and built-in macro recognition.
- Corrected parsing invalidates older scan caches.

# sas2r 0.3.1

- Give fixers structured execution diagnostics and distinguish upstream failures
  from defects in the current component.
- Share documented runtime helper signatures and return values across agents;
  reject unsupported arguments and comparison operators.
- Add source-derived population checks for supported SET and MERGE patterns,
  reporting unsupported behavior as unverified.
- Bug fixes for repair selection, dependency blockers and progress reporting;
  retain stronger evidence and unresolved findings when a repair is rejected.

# sas2r 0.3.0

- Add offline `sas_preflight()` and reusable `qc_profile()` requirements for
  dataset metadata, keys, row counts and comparison tolerances.
- Verify configured model settings before agent work; verification calls share
  the run budget and required settings cannot be silently dropped.
- Improve project reuse, configuration validation, library resolution and output
  planning. Changed scan settings require a source rescan.
- Improve portable exports with selected outputs, a dependency-ordered `run.R`,
  manifests and input guidance. Reports distinguish execution, review and
  reference-validation coverage.
- Bug fixes for SAS missing-value semantics, WHERE filtering, SQL identifiers,
  macro interfaces, dataset dependencies, reference maps and include execution.
  Unsupported MERGE/SQL behavior remains deferred or explicitly rejected.
- Resume preserves selected revisions and reviews, while rerunning execution and
  output checks. Older planning checkpoints and scan caches regenerate.
- Expand documentation and offline semantic fixtures with reference-generation
  scripts; the saved fixture expectations have not been executed in SAS.

# sas2r 0.2.0

- Introduce dependency-aware `sas_translate()` workflows with component and
  bundle repair, output verification and reproducible exports.
- Add editable `autoexec.R` startup configuration and portable library paths.
  Package, document and version the runtime helpers shared with generated bundles.
- Standardize outcomes as `blocked`, `needs_review`, `migration_ready` and
  `validated`, with per-revision evidence and saved audit reports.
- Improve agent progress, tool finalization and ellmer tool-result compatibility.
- The `github` provider is unavailable with ellmer 0.5.0+; it remains registered
  for ellmer 0.4.2–0.4.x following the upstream provider retirement.
- Replace legacy approval workflows and remove the runtime-only `emit_proc_sort`
  alias; previously generated bundles retain their own runtime copies.
- At this release, `code_only` excludes dataset previews, while opt-in bounded
  evidence can contain data values and identifiers. Endpoint privacy and data
  residency still require user assessment.

# sas2r 0.1.0

- Initial release with SAS-to-R translation and integrated dataset comparison.
- Preserve SAS comments as fallback context, with executable source taking
  precedence, and validate generated macro interfaces.
- Add stable provider deadlines, retry accounting and tool-based agent gathering
  followed by structured finalization.
