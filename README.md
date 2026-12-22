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
Rebuild stale plans. The [plan](inst/examples/plan.json) and
[report](inst/examples/report.json) follow the [v1 schemas](inst/schema).
Keep contract IDs, aliases, column names, paths and reader settings free of
sensitive values. Reports include these declarations, versions and local
MD5 change detectors. They omit row values and exception text. Hashes do
not authenticate evidence.

The CLI writes JSON to stdout or atomically to `--output FILE`. Exit 0
means all selected checks passed, 1 a confirmed violation, 2 a configuration
or execution error and 3 undetermined or empty. A violation takes precedence
over blockers, which remain visible. Skipped checks receive no verdict.
