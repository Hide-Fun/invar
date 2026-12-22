selection_project <- function() {
  root <- tempfile()
  dir.create(root)
  dir.create(file.path(root, "contracts"))
  for (id in c("old", "new", "other")) {
    writeLines("id\n001", file.path(root, paste0(id, ".csv")))
    definition <- sprintf(
      'contract("%s", "key", list(x = csv("%s.csv")), ensures = list(k = unique_key("x", "id")))',
      id, id
    )
    writeLines(definition, file.path(root, "contracts", paste0(id, ".R")))
  }
  root
}

selection_plan <- function(root, previous, base = "head", diff = character(), depth = 20L,
                           head = test_path("fixtures", "head.json")) {
  plan_contracts(read_contracts(root = root), root, audit = head,
    base_audit = test_path("fixtures", paste0(base, ".json")),
    diff = diff, previous = previous, depth = depth)
}

baseline_report <- function(root) {
  verify_contracts(plan_contracts(read_contracts(root = root), root))
}

test_that("optional or incomplete evidence cannot justify skipping", {
  root <- selection_project()
  report <- baseline_report(root)
  bad <- report
  bad$manifest[[1]]$artifacts <- list()
  expect_equal(selection_plan(root, bad)$scope$limitations, list("incompatible_baseline"))
  plan <- plan_contracts(read_contracts(root = root), root, previous = report)
  expect_equal(plan$scope$mode, "full")
  if (!requireNamespace("astr", quietly = TRUE)) {
    expect_equal(selection_plan(root, report)$scope$limitations, list("astr_unavailable"))
  }
})

test_that("renames join both graphs and a deleted producer selects old output", {
  skip_if_not_installed("astr")
  root <- selection_project()
  report <- baseline_report(root)
  diff <- readLines(test_path("fixtures", "rename.diff"))
  plan <- selection_plan(root, report, "base", diff)
  expect_equal(plan$scope$mode, "targeted")
  expect_equal(plan$scope$selected, list("new", "old"))
  expect_equal(plan$scope$skipped, list("other"))
  expect_length(verify_contracts(plan)$contracts, 2)
  expect_equal(selection_plan(root, report, "base", diff, 1)$scope$limitations,
    list("possible_depth_cutoff"))
  expect_equal(selection_plan(root, report, "base", diff[1:3], 2)$scope$limitations,
    list("possible_depth_cutoff"))
  expect_equal(selection_plan(root, report, "base")$scope$limitations, list("incomplete_diff"))
  head <- jsonlite::read_json(test_path("fixtures", "head.json"))
  head$scripts <- head$io <- head$graph$accesses <- head$graph$files <- list()
  head$summary$scripts <- head$summary$graph_files <- head$summary$io_candidates <- 0L
  head$inputs$sources <- head$files <- list()
  delete <- c("--- old.R", "+++ /dev/null", "@@ -1 +0,0 @@", "-old")
  expect_equal(selection_plan(root, report, "base", delete, head = head)$scope$selected,
    list("old"))
})

test_that("artifacts, definitions, failures and removals independently affect selection", {
  skip_if_not_installed("astr")
  root <- selection_project()
  report <- baseline_report(root)
  file <- tempfile()
  write_report(report, file)
  empty <- selection_plan(root, file)
  expect_equal(empty$scope$selected, list())
  expect_equal(verify_contracts(empty)$verdict, "undetermined")
  writeLines("id\n001\n001", file.path(root, "other.csv"))
  expect_error(verify_contracts(empty), "Stale")
  expect_equal(selection_plan(root, report)$scope$selected, list("other"))
  failed <- baseline_report(root)
  expect_equal(selection_plan(root, failed)$scope$selected, list("other"))
  cat("# comment\n", file = file.path(root, "contracts", "new.R"), append = TRUE)
  unlink(file.path(root, "contracts", "old.R"))
  plan <- selection_plan(root, report)
  expect_equal(plan$scope$selected, list("new", "other"))
  expect_equal(plan$scope$removed, list("old"))
  expect_equal(selection_plan(root, report, diff = "not a patch")$scope$mode, "full")
})
