# invar

Check saved CSVs against independent, trusted R contracts without running
the analysis. Requires R >= 4.1 and jsonlite. From a checkout:

```sh
Rscript --vanilla exec/invar check inst/examples/project
R CMD INSTALL .
```

```r
library(invar)
root <- system.file("examples", "project", package = "invar")
specs <- read_contracts("contracts", root = root)
plan <- plan_contracts(specs, root = root)
report <- verify_contracts(plan)
report$verdict
write_report(report, tempfile(fileext = ".json"))
```

The [example contract](inst/examples/project/contracts/samples.R) permits
exclusions, checks unique nonempty IDs and detects changed sites even when
the counts and ID sets agree. Add `expected_nrow("clean", min = 1)` if an
empty result is invalid. Use `accounted_exclusions()` to require a reason
for every removed key. These are scientific choices for independent review.
A pass only covers the inspected bytes and declared checks.

Each trusted R file in `contracts/` returns one contract or a list. Loading
and restoring definitions executes R code. Use project-relative paths,
explicit column types and exact missing tokens. CSVs default to character
and "NA" is missing. Empty strings are distinct. Mapping compares typed
values, including matching missing values. Use `no_missing()` to forbid
missing fields. Numeric comparisons require finite values, with no implicit
removal or recycling. Use `assertion()` only for trusted deterministic
checks with all dependencies declared. For inline custom contracts supply
the original definitions again via `verify_contracts(plan, specs = specs)`.

## Plans and reports

Use `write_plan()` and `read_plan(file, root)` for trusted saved plans.
Rebuild stale plans. In-memory plans check the original evidence files.
Saved JSON records hashes and project-relative references. For evidence
outside the project it retains only hashes and traversal results. Rebuild
the plan if those external inputs change. The [plan](inst/examples/plan.json) and
[report](inst/examples/report.json) follow the [v1 schemas](inst/schema).
Keep contract IDs, aliases, column names, paths and reader settings free of
sensitive values. Reports include these declarations, versions and local
MD5 change detectors. They omit row values and exception text. Hashes do
not authenticate evidence.

The CLI writes JSON to stdout or atomically to `--output FILE`. Exit 0
means all selected checks passed, 1 a confirmed violation, 2 a configuration
or execution error and 3 undetermined or empty. A violation takes precedence
over blockers, which remain visible. Skipped checks receive no verdict.

## Optional impact selection

Install a compatible [astr](https://github.com/Hide-Fun/astr) checkout
with `R CMD INSTALL /path/to/astr` for offline integration tests. The
adapter uses the exported `impact_audit()` and saved schema 0.5.0. Run
`testthat::test_local()` with and without astr on the library path.

```r
plan <- plan_contracts(specs, root, audit = head_json, base_audit = base_json,
                       diff = readLines(patch), previous = full_report)
report <- verify_contracts(plan)
report$coverage
```

Supply comparable saved audits, a complete unified diff for those revisions
and a previous full report. Use `character(0)` for identical analysis
sources. The caller is responsible for revision correspondence. The adapter
checks for omitted changed script paths, traces both graphs and independently
compares contract definitions, reader settings and artifact hashes. Custom
checks always run. Review removed IDs. Missing, ambiguous or depth-limited
evidence triggers a full check. Static candidate edges cannot prove complete
lineage. A targeted pass applies only to the selected scope.

## Required write provenance

```r
report <- verify_contracts(plan, runtime_audit = runtime_json,
                           workspace = observed_workspace,
                           provenance = "required")
report$content
report$provenance
report$coverage
```

Use an existing completed runtime audit (schema 0.5.0 or 0.4.2) with
output hashes and the corresponding saved workspace. If moved, supply
`workspace_from` with the recorded absolute workspace path. All input
and output tables then come from the supplied workspace. A different
workspace manifest forces a full evaluation of a targeted plan.
Designate outputs with `csv(..., role = "output")`. Optionally specify
`producer = "scripts/clean.R"` to require a unique matching write site.

A hash mismatch against an unambiguous final write is a violation.
Missing hashes, uncertain histories, incomplete observations, missing
workspace bytes and unavailable producer evidence leave provenance
undetermined. Review the reported run, operation and version IDs.
A matching write establishes neither complete read lineage nor freshness
relative to subsequent script edits. No audit is launched by invar.
