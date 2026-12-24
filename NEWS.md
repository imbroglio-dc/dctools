# dctools 0.3.5

* **Exported functions are named for what they do.** The old names still work
  and give no warning, so projects can change over when convenient. A target
  that calls `decision_args()` is still recognised as its decision's args
  target. Switching a target to the new name changes its command, so targets
  reruns it and the computation lock records the new call.

  | New name | Old name |
  |---|---|
  | `read_decision_args()` | `decision_args()` |
  | `derive_decision_links()` | `decision_links()` |
  | `summarize_decisions()` | `decision_summary()` |
  | `compute_egfr_ckd_epi_2021()` | `ckd_epi_2021()` |
  | `create_table1()` | `tbl1()` |
  | `audit_join()` | `join_audit()` |
  | `build_computation_lock()` | `computation_lock()` |
  | `format_lock_review()` | `lock_review_table()` |
  | `draft_release_approval()` | `release_approval_template()` |

  `theme_dc()` keeps its name, because ggplot2 themes are called `theme_*()`.

# dctools 0.3.4

* **`create_project(type = "analysis")` writes a simpler layout.** `code/`
  works on the data, `docs/` explains the analysis, and `output/` holds
  everything generated. New: `code/workbooks/`, `docs/references/`,
  `docs/reports/`, `tests/testthat/fixtures/`, and `output/reports/`,
  `output/workbooks/` and `output/runs/`. Gone: `code/analysis/`, `memos/` and
  `output/models/`, which nothing used. A `_quarto.yml` in `docs/reports/` and
  `code/workbooks/` sends renders to `output/`. Existing projects are not
  changed.
* **The run ledger's default folder is `output/runs/`, not `docs/runs/`.** Run
  records are private, and the scaffold's `.gitignore` covers `output/` but
  never covered `docs/runs/`. A runner that sets `dir` is unaffected; one that
  relies on the default should move its earlier ledgers, which later runs read
  to find where a reused target was built.

# dctools 0.3.3

* **`create_project(type = "analysis")` commits a `main` that passes the trust
  setup's tests check on its own.** The trust-apply PR's tests check restores
  `main`'s `renv.lock`, and on sepsis_burn and ANGLT1 that lockfile lacked
  testthat (and on ANGLT1 targets), so the trust PR and the project-setup PR
  each waited on the other. The scaffold now writes `_dependencies.R`
  (testthat, dctools, and targets with `targets = TRUE`), the two data-zone
  notes and a first test (`tests/testthat/test-data-zones.R`) before
  `renv::init()`, which now runs after `_targets.R` is written so its
  snapshot sees targets. It warns when the lockfile still lacks one of them.

# dctools 0.3.2

* **`create_project(git = TRUE)` commits the scaffold on `main`.** libgit2
  named the first branch after `init.defaultBranch`, else `master`, while the
  trust rulesets and the git guards expect `main`.

# dctools 0.3.1

* **The run ledger and audit find the repository root in R's own path form.**
  On Windows, `git rev-parse --show-toplevel` reports a repository on a
  mapped network drive in UNC form (`//server/share/...`) while R works under
  the drive letter (`S:/...`), so no code location was made repo-relative
  (audit C1: "the source file is not in the repository") and the ledger
  directory was not exempt from the clean-tree check. The root is now built
  from R's normalised path and `git rev-parse --show-cdup`.
* **`renv.lock` is the nearest one from the project folder up to the
  repository root**, so a project kept in a subfolder of its repository uses
  its own. The ledger records it repo-relative as `code$renv_lock`; the audit
  reads that field and falls back to the same search for older ledgers.
* **`lock_review_table()` no longer fails on a link row with no target and an
  `NA` role.** The role became a JSON null and the row a zero-row data frame.

# dctools 0.3.0

* **Breaking: `kind: counts` is retired.** Pinned counts are outputs of the
  decisions, not decisions (biostat-support decided-settings spec, section
  9). A chunk with `kind: counts` is now a `dctools_decision_options_error`
  naming its document, line and label, wherever the decision documents are
  read (`decision_args()`, `decision_links()`, `decision_summary()`,
  `read_open_items()`, `computation_lock()`, the run ledger and the release
  bundle), so an existing one is converted, never ignored. Its jobs move to
  parity targets (0.2.4), count targets, and a `kind: check` chunk for a
  count that comes from outside the data. `as-of` is no longer a decision
  chunk option. This reverses 0.2.3's counts open items.

* **`create_project(type = "package")` no longer writes `.claude/`.** It
  wrote a `git-guard.sh` hook that matched command text: any Bash call
  containing both `git push` and the word `main` was blocked, including
  `gh pr create --base main` and pushes from feature branches. The biostat
  plugin's guards, which check what git will actually do, cover main-branch
  protection, matching `create_project(type = "analysis")`, which never
  wrote `.claude/` either. dctools' own copy of the hook is removed too.

# dctools 0.2.4

* **New: `save_workbook_result()` and `read_workbook_result()`**, for parity
  as pipeline targets (the form the biostat `decision-workbook` skill
  describes). A decision workbook saves each decided section's input and
  result, and its final dataset, under `data/processed/` with the SHA-256 of
  the workbook source; a parity target reads the snapshot back, refusing it
  (`dctools_snapshot_stale_error`) if the workbook has changed since the
  render, and compares it with the rule's or prep's output by
  `check_parity()`. These were meant for 0.2.3 but missed its merge.
* **`check_parity()` errors are also `dctools_safe_error`s** (`code`
  `parity_mismatch` or `parity_input`, integer `counts`), so a failing parity
  target shows a masked status under `run_targets_safe()`. Its `counts` field
  holds integers, no longer masked strings.
* **`decision_summary()` gains `section` and `anchor` columns**: the nearest
  heading above each chunk and its identifier (an explicit `{#id}`, or the
  one Pandoc derives), so a workbook's summary table can link each row to
  its section.

# dctools 0.2.3

* **Breaking: a `kind: counts` chunk not yet decided is an open item**, as a
  decision or check chunk is: it needs `authority` (its owner), and it blocks
  a release until it is decided. Pinned counts that nobody has confirmed no
  longer ship.

# dctools 0.2.2

* **Decided settings: the owner's review of 0.2.0 (2026-12-01).**
  * **Breaking: given links add to the derived ones.** In
    `computation_lock()` and `write_run_ledger()` (and so
    `run_targets_safe(ledger = )`), `links` no longer replaces the links
    derived from the decision documents: a given row for a pair the
    derivation has is dropped, and a derived no-target row stays until the
    code reads the decision. Such a row's lock entry has reason
    `"no args target"`.
  * **Breaking: a function name defined twice anywhere in project code is
    an error** (`dctools_lock_ambiguous_function`), not only one the lock
    uses. Project code excludes `renv/` and `packrat/`.
  * Function hashes drop the serialization header, so they no longer change
    with the R version. Every hash in an existing lock changes once.
  * A hashed function's dependencies include the project S3 methods
    (`<name>.<class>`) of every name it reaches. Its lock entry lists, as
    `unnamespaced`, default-package functions it passes by value without
    `pkg::` (`lapply(x, median)`), and, as `globals`, the project globals
    it reads; the review table shows both.
  * A decided `kind: counts` chunk that nothing reads is a no-target link
    and a lock coverage item; a counts chunk need not name a rule.
  * A decision chunk whose `#|` options are not valid YAML is an error
    naming its document and line, wherever the documents are read.
  * A decision or check chunk not yet decided needs `authority` (its
    owner); without it the inventory cannot be read.
  * The run ledger records `undecided`: the decision, check and counts
    chunks not yet decided. The runner prints one line naming them. It does
    not fail the audit.
  * Lock coverage blockers at release are keyed by their reason
    (`lock:no_target:<decision>:no-args-target`), not numbered `#2`, `#3`,
    so an acceptance stays with its item.
  * `create_project(type = "analysis")` writes a content-free placeholder
    at `docs/sap/sap.qmd` when none exists: no headings, one open item
    (`sap_not_written`) that blocks a release, and a
    `dctools-sap-placeholder` marker for project-setup to replace it by.
* **New: `check_parity()`**, the parity line of a decided decision-workbook
  section. It compares the workbook's inline result with the rule function's
  output (typically `apply_rule()`) by the key columns `by`: same columns
  (or the `cols` given), same column kinds (integer and double are one kind),
  same keys, each present and unique, and equal values (`NA` equals `NA`,
  doubles within a relative tolerance, factors by label). On agreement it
  returns a `dctools_parity` object that prints one line with the row count
  masked. On disagreement it raises `dctools_parity_mismatch` listing each
  kind of difference with counts from 1 to `threshold - 1` masked; nothing
  printed or raised holds a value or a key.

# dctools 0.2.1

* **Decided settings: the owner's decisions of 2026-12-01** (decided-settings
  design, sections 3.2, 3.5, 3.7 and 7; computation-lock spec section 9;
  release-kit spec sections 1 and 3). 0.2.0 was built before them.
  * **Breaking: the config is retired as a settings channel.** In
    `computation_lock()`, `config$a$b` and `config[["a"]][["b"]]` are
    `unresolved` with `reason: "config"`, `config_key`, and the `value`
    when the key is present in the declared config file (previously status
    `config`, accepted). The reasons `"no config file declared"` and
    `"config key not found"` are gone: both are `config`, without a
    `value`. The review table shows the value
    (`config$window$days = 28 (config)`), so an edited config value
    changes the lock. `build_release_bundle()` lists each one as a
    waivable blocker, `lock:config:<decision>/<target>/<key>`. The lock
    schema stays at 2; schema 1 locks with status `config` are still read.
  * **Breaking: one open item per `kind: open` chunk.** Its body is one
    named `list(question =, owner =, disposition =)` and its ID is the
    chunk label (no longer `<label>-1`, `<label>-2`, ...). A body that is an
    unnamed list of several items is a problem ("one open item per chunk;
    split it into chunks with their own labels"), so `read_open_items()`
    errors and the release inventory is `inventory:invalid`.
    `relevant_to_release` is gone (an unknown field), and so is the
    `relevant_to_release` column of `read_open_items()` and of the
    checklist's unresolved items.
  * **Breaking: every item not resolved blocks the release.**
    `build_release_bundle()` gives a waivable `item:<label>` blocker for
    each `kind: open` chunk that is `unresolved` or `accepted_limitation`
    (cleared only by an `accept:` entry in the release approval) and for
    every decision or check chunk that is not `decided`.
  * **Breaking: decisions are cited with a marker.** A target description
    cites decisions as `decision: <label>[, <label> ...]`; the marker is the
    only citation form. A bare label, or an ID such as `SAP-012`, in a
    description is no longer a citation. A cited label that no link pairs
    with the target is `unlinked`, as before, and so is a cited label that
    no decision chunk has (a citation to nothing, audit AUD-003), with the
    reason "the label matches no decision chunk". Both are waivable
    `lock:unlinked:...` blockers at release.
  * With no `plan-v*` tag, the checklist's changes-since-the-plan section
    says there is no `plan-v*` baseline.
  * Test fixtures and examples use snake_case labels.

* **Release bundle: deliverables and nested known-answer tests** (audit
  AUD-028, AUD-029, AUD-032).
  * A `document_linked` receipt, `not_established` ("no report target check
    in this dctools version: read each deliverable"). A requirements file
    that does not declare `document_linked` reads it as `optional`; unknown
    checks are still a `requirements:missing` blocker.
  * The checklist's information section has one line per declared
    deliverable: "<path>: numbers not checked by tooling; read it." The
    checklist's `information$deliverables` lists them.
  * Each declared deliverable that is not among the run ledger's records is
    a waivable `deliverable:unrecorded:<path>` blocker (both sides
    normalised to paths relative to the project root).
  * `known_answer_checked` is `fail` for a directory with a `test*.R` file
    in a subdirectory, which `testthat::test_dir()` does not run ("test
    files in subdirectories of <dir> are not run by test_dir(); move them to
    the top level").

# dctools 0.2.0

* **Decided settings, part 4: release, ledger, runner and scaffold**
  (decided-settings design, sections 3.7, 3.8 and 4.1; audit AUD-010,
  AUD-013, AUD-019).
  * **Breaking:** `build_release_bundle()` drops `unresolved` and gains
    `documents`. The unresolved-item inventory is read from the decision
    documents (non-decided decision or check chunks and `kind: open`
    chunks); `records/unresolved.yml` is no longer read or required. An
    inventory that cannot be read is a nonwaivable `inventory:invalid`
    blocker.
  * The checklist (schema 2) adds waivable blockers for each lock coverage
    item (`lock:no_target:...`, `lock:unlinked:...`), for no `plan-v*` tag
    that is an ancestor of A (`plan:missing`), and for each change to
    `tests/testthat/` since the latest `plan-v*` tag (a `test_that()` block
    removed or modified, with fewer expectations or an added skip noted,
    or a file-level skip added). A **changes since the plan** section lists
    the files changed by top-level directory (names and line counts) and the
    lock's changes against the tag's lock.
  * The manifest (schema 2) hashes each decision document at A instead of
    `records/unresolved.yml`; `verify_release()` checks those digests, that
    the hashed documents are the ones the requirements at A declare, and
    still verifies schema 1 manifests.
  * `write_run_ledger()` and `run_targets_safe(ledger = )` default
    `documents` to the declared decision documents and `links` to
    `decision_links()`.
  * `decision_links()` gives a no-target row only for a *decided* decision or
    check chunk; a chunk not yet decided is an open item, not a missing
    target (so run audit check C6 is not failed by work in progress).
  * `create_project(type = "analysis")` writes `contracts/requirements.yml`
    declaring `docs/sap/sap.qmd` and creates `docs/sap/`; the `_targets.R`
    stub sets `tar_option_set(packages = character())` and names the
    disclosure-safe runner instead of `tar_make()`.

* **Lock schema 2, part 2** (decided-settings design, sections 3.5 item 5
  and 3.6). Each linked target's lock entry lists the project functions
  its command depends on, transitively (`codetools::findGlobals()`,
  counting functions passed as values), each with file, line and the
  SHA-256 of its parse without source references, so a changed rule or
  helper body changes the lock and formatting does not. A project
  function the lock relies on that is defined twice is an error
  (`dctools_lock_ambiguous_function`). Calls outside the project and base
  R without `pkg::` are listed per function as `unnamespaced`, and are
  `unresolved: unnamespaced` in a linked target's own command. A decided
  rule that no applying target depends on is a `no_target` coverage item.
  `lock_review_table()` groups rows by decision document, shows function
  hashes (`changed` against the baseline) and settings at their chunk's
  line, and appends the requirements file (`requirements`, audit
  AUD-024). `codetools` joins Imports.

* **Lock schema 2, part 1** (decided-settings design, section 3.5; audit
  AUD-001, AUD-002, AUD-003). `computation_lock()` and friends gain
  `documents` (default: `decision_documents` in
  `contracts/requirements.yml`), and `links = NULL` now means the links
  derived from the documents and the targets' commands. `list()` literals
  are recorded. A `decision_args()` target's settings are read from its
  chunk (status `document`, with the chunk's status, decider, date,
  authority and rule). A bare symbol is `reference` (with `resolved_by`
  for an args target), `function` (a project function), or `unresolved`
  with reason `global` (with the assigned value) or `unknown symbol`. A
  project function's formals that a call leaves to their defaults are
  `unresolved: default not supplied`, and `apply_rule()` is read through
  to the rule's formals. Coverage entries: `no_target` (role `coverage`)
  for a decided decision or check chunk with no args target, a rule that
  is no project function, or an args target nothing applies; `unlinked`
  for a target description citing a decision no link covers. Existing
  locks are schema 1; the first regeneration is a reviewed lock change.

* Every stamped record now says whether it can be a released result (system
  audit 2026-11-23, AUD-014). `run_targets_safe()` sets `DCTOOLS_RUN_KIND`
  (`"release_candidate"` with a ledger, `"development"` without) and
  restores it afterwards, and `stamp_record()` gains `run_kind` (defaulting
  to that variable) and prints a banner before its run line: "Provisional:
  not a released result" for a development run or a render outside the
  runner, and "Release candidate. A released result only if a results-v*
  release lists run <id>" for a ledgered run. The banner is chosen by run
  kind because a render cannot know the release id, which is allocated
  after the release candidate run. The stamp's JSON comment gains
  `run_kind`; the ledger still records only the four stamp fields and C7 is
  unchanged.
* Decided settings, part 1 (decided-settings design, sections 3.1-3.4 and
  3.7): decisions are read from *decision chunks* in the source of the
  decision documents (workbooks, `docs/sap/sap.qmd`), never from a render.
  `decision_args()` returns a decided chunk's literal settings and refuses
  a chunk that is not `decided`, lacks `decided-by`, `decided-on` or
  `authority`, or whose body is not one assignment of a literal list
  (classed `dctools_decision_*` errors that name no value).
  `decision_links()` derives the decision-to-target links from the
  targets' commands (`"args"` and `"applies"` roles).
  `decision_summary()` generates the decision summary table and
  `read_open_items()` reads the unresolved-item inventory from
  non-decided chunks and `kind: open` chunks. `apply_rule()` calls a rule
  with every setting supplied, so no default governs, and drops the call
  from errors so they carry no data.

* **Breaking:** the render check is retired (`memos/decisions.md`
  2026-11-25). `check_rendered_values()`, the `render_checked` receipt and
  requirement, `render_exemptions` and the bundle's `render/` insertion
  records are removed; a requirements file that still declares
  `render_checked` reports it as an unknown check. Deliverables are still
  copied into the bundle and hashed. `show_count(report, id)` now only
  returns the masked count as text (the HTML span and the `target`, `rule`
  and `format` arguments are gone).

* Release receipts no longer pass vacuously (system audit 2026-11-23,
  AUD-004 and AUD-005). `known_answer_checked` is `not_established` when
  any known-answer test skipped or made no expectation, and its reason gives
  the counts of tests, expectations and skips. `check_rendered_values()` is
  `not_established` for a page with no inserted value and no number
  ("no values checked"), and reports `n_insertions` and `n_bare_numbers`;
  the `render_checked` receipt's reason gives both for each deliverable.

* Release kit, part 3 (P9c): controlled insertion. `show_count()` inserts a
  report's count into a Quarto document exactly as the report masks it
  (masking recomputed by dctools), inside a span naming the target, count id
  and display rule, so the rendered HTML carries its own insertion records.
  `check_rendered_values()` checks every span against the stored reports
  and flags any number in the visible text printed another way (exemptions
  explicit; years by default). `build_release_bundle()` now computes
  `render_checked` from it for each deliverable and writes the insertion
  records under `render/`; non-HTML deliverables are `not_established`.

* Release kit, part 2 (P9b): `verify_release()` and `verify_release_pr()`
  check a release PR: V1 the bundle at E matches the manifest byte for
  byte; V2 A is an ancestor of E, with no merges and only bundle changes
  between them, and the requirements and inventory at A match the
  manifest; V3 the release approver's latest decisive review approves E and
  its `release-approval` block names the release and the manifest digest;
  V4 no nonwaivable blocker, and every waivable one accepted with a
  rationale. `release_approval_template()` writes the PR comment (waivable
  blockers commented out, so nothing is accepted by default).
  `archive_release_approval()` writes the binding review verbatim to
  `evidence/approvals/<release ID>.json`, and `check_approval_archive()`
  flags a review edited or dismissed since. Bundles now carry a
  `.gitattributes` (`* -text`), and the manifest's requirements and
  inventory digests come from git, so digests hold on every platform.

* Release kit, part 1 (P9a): `allocate_release_id()` and
  `build_release_bundle()`. The bundle (`evidence/releases/<release ID>/`)
  holds the release run's exported evidence, receipts computed by dctools
  (`execution_recorded` from the run audit, `contract_checked` from the
  computation lock, `known_answer_checked` from testthat in a separate
  process; the rest `not_established` or `not_run` with a reason), the
  candidate checklist (`checklist.json`, `checklist.md`: requirements,
  outcomes, unresolved items and blockers, waivable or nonwaivable, with no
  acceptances proposed), byte copies of the deliverables, and the manifest,
  written last (schema 1; plain SHA-256; no self-hash, evidence commit,
  approval or tag). It reads `contracts/requirements.yml` and
  `records/unresolved.yml`, and refuses a dirty tree, a run not ledgered from
  a clean tree at HEAD, and an existing bundle directory.

* Computation lock v0 (schema version 1): `computation_lock()`,
  `write_computation_lock()`, `read_computation_lock()` (also at a git ref),
  `check_computation_lock()` and `lock_review_table()`. For each
  decision-linked target, the lock records the top-level call of its command
  and each argument as a `literal`, a `config` value (from a declared YAML
  file), a `reference` or `unresolved` with the expression and reason, plus
  the `tar_target()` location. Project code is parsed, never run, and helpers
  are not followed. The JSON carries no timestamp, commit or version, so the
  check regenerates it from source and fails (`dctools_lock_mismatch`) on any
  byte difference. The review table shows changes against a baseline lock.
  `yaml` joins Suggests.

# dctools 0.1.0

First release: the first verifier pin for analysis projects (the run ledger,
audit, evidence export and disclosure-safe runner below).

* `run_targets_safe()` brackets its output with
  `== dctools runner output schema 1 ==` and `== end of runner output ==`, so a
  wrapper can drop what R, renv, an `.Rprofile` or package loading print
  before the runner starts, and R's exit-time warnings after it. While the
  runner works, anything printed in its own process goes to `stdout.log` in
  the debug directory; the summary is printed after.
* `export_run_evidence()` writes the committable copy of a run's evidence
  (`ledger.json`, `audit.md`, `provenance.md`; export schema version 1).
  The copy is built field by field, so unknown fields are dropped. Targets,
  reports, count ids and function names must come from the committed
  source (dynamic branches are dropped); undeclared paths become `null`;
  decision ids must appear in a declared document. Digests are kept only for
  files (inputs, documents, records); store-object digests, data and
  dependency hashes, library paths and dirty file names stay private.
  `export$withheld` counts what was dropped, and the audit page keeps each
  check's status but not its details.
* `run_targets_safe()` applies a closed output schema (version 1, recorded
  in the ledger as `run$output_schema_version`). Printed strings must come
  from an allowlist built from the committed source (target names from
  `tar_manifest()`, symbols and identifier-shaped words of string constants
  in the project's R files). Dynamic branches, whose names hash their data,
  print only as `<pattern>: <n> branches <progress>` with the count masked.
  Sidecar targets, codes and count names outside the allowlist are withheld.
  `== run status ==` lines must read `<identifier>: <value>`, with integers
  masked below `mask_below`; other lines are replaced by a placeholder and
  logged privately, and a `withheld:` line counts them. An unreadable
  manifest withholds every target line.
* Run ledger schema 2. `capture_environment()` records the computational
  tier (R, BLAS/LAPACK, RNG kind, collation locale, thread settings, and
  versions plus `RemoteSha` of named packages) and the full tier (OS and
  kernel, locales, time zone, library paths, every installed package);
  assigning the computational tier to a global in `_targets.R` makes the
  targets that reference it rebuild when it drifts. `run_targets_safe()`
  hashes inputs before the run (declared inputs, literal file-target paths,
  files under the new `input_dirs`), and `write_run_ledger()` records them
  with their post-run digests; undeclared files are recorded by number, not
  name. Each target records `built` and, when reused, the earlier run that
  built it (`origin_run_id`, or unknown). `audit_run()` adds C10 Input
  stability and C11 Environment (installed packages and R against
  `renv.lock`), and C2 now fails a target whose built label disagrees with
  the store.
* Disclosure-safe reports, ported from sepsis_burn: `create_report()`,
  `record_count()`, `record_unprinted_count()`, `add_line()`,
  `add_literal_line()`, `add_data_frame()`, `add_count_table()`,
  `add_tabulation()`, `declare_linear_relation()`, `declare_sum_relation()`,
  `run_section()`, `render_report()`, `print_report_section()`. Every count
  records the source lines and function that computed it; count ids must be
  identifier-like. Digit runs in text added by `add_line()`,
  `add_literal_line()`, `add_data_frame()` (cells and column names) and
  `run_section()` titles that come neither from `record_count()` nor from a
  literal written in the call are recorded by location, and audit check C8
  fails. Only digits right after a letter or underscore (`J7`, `death_28d`,
  `n42`) are exempt; `64d`, `45min` and `.031` count as bare numbers.
  Count-table labels from data that hold a bare number print as `<other>`
  (`labels_from_code = TRUE` labels are printed as given). Numbers enter a
  report through `record_count()` and its siblings; direct edits of a
  report's internal fields are not detected and are a code-review matter.
* Run ledger and audit: `write_run_ledger()` writes a PHI-free JSON index of a
  targets run; `audit_run()` checks it (C1-C9: code, store, freshness,
  completeness, inputs, decisions, records, provenance, engine) and writes a
  one-page verdict and a provenance page; `stamp_record()` stamps rendered
  records. `run_targets_safe(ledger = )` refuses a dirty working tree
  (ignoring the ledger directory and the declared records; the targets store
  and debug output must be git-ignored), then writes and audits a ledger
  after every run (new exit status 3: the audit did not pass). C7 accepts
  only stamped objects that are available reportable reports, and C8 fails a
  reportable target that is not available. Record content outside dctools
  reports (anything a record reads without stamping it) is not covered by
  the audit.
* Initial package scaffold (renamed from the `helpers` script collection).
* The scaffolded `.gitignore` now un-ignores `data/raw/README.md` and
  `data/processed/README.md` (the private zones keep only a tracked README),
  and the `.gitignore` comment and README layout line describe `data/metadata/`
  as publishable, paper-shaped codebooks and dictionaries.
* Project scaffolding: `create_project()` (analysis + package archetypes) and
  `make_file_dirs()`.
* `create_project(type = "analysis")`'s README now pins the R version the
  scaffold ran under in `## Reproducibility`, with a matching
  [`rig`](https://github.com/r-lib/rig) command when `rig` is on `PATH` —
  `renv` pins packages but not the R version itself, and this fires whether
  or not the project was set up through a Claude session.
* `create_project(type = "analysis")` now builds the project directly instead of
  cloning an external template: a PHI-aware `.gitignore`, `.Rprofile`, `.Rproj`,
  a README stub, and the `memos/` + `workflow-feedback.md` state stack. It no
  longer writes a `CLAUDE.md` or `.claude/` — the router is generated by the
  `project-setup` skill and safety hooks live in the installed kernel. Removes
  the runtime network dependency (the analysis archetype is now unit-tested) and
  the `template_repo` argument.
* `create_project(type = "analysis")` now initialises `renv` (skipped with a
  warning when `renv` isn't installed), so `renv.lock` pins the package and R
  versions from the start; `.Rprofile` keeps the guarded activation line.
* Package & environment helpers: `read_packages()`, `load_packages()`,
  `configure_parallel()`.
* Data validation: `assert_columns()`, `check_unique_id()`, `flag_out_of_range()`.
* Join integrity: `join_audit()` — strict-join wrapper that declares the
  `relationship`/`unmatched`/`na_matches` contract (`na_matches` defaults to
  `"never"`), returns the joined data with a before/after row-count + match-rate
  audit trail attached, and warns on row inflation. Home skill: `data-qc`.
* Data-intake QC: `describe_cohort()`, `detect_missing_sentinels()`,
  `check_colnames()`, `clean_colnames()`, `check_types()`,
  `check_constant_cols()`, `check_collinearity()`.
* PHI-safe output: `suppress_small_cells()`.
* Disclosure-safe targets pipelines: `run_targets_safe()` runs `tar_make()` with
  every byte of pipeline output sent to `data/processed/debug/<run_id>/` and prints
  only an allowlist (target progress, pattern-checked error codes, small counts
  masked, caller-owned run-status lines), exiting 0/1/2. Inside targets,
  `capture_target_debug()` writes full error detail to a private bundle plus a
  pattern-checked status sidecar; `abort_safe()` raises errors whose code and
  counts may be printed; `create_debug_sink()` and `read_debug_status()` round it
  out. Generalized from sepsis_burn's safe runner.
* Replication / reproducibility: `compare_targets()` — per-target
  PASS/FAIL/UNMATCHED comparison of computed results against documented targets
  at kind-based tolerances (integers exact, estimates < 0.01, SEs < 0.05,
  percentages < 0.1, p-values by significance level). Home skill:
  `estimation-diagnostics`; also used by the `audit-reproducibility` skill.
* Clinical formulas: `ckd_epi_2021()`.
* House plotting / tables: `theme_dc()`, `tbl1()`.
