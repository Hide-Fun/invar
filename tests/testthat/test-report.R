plan_sample <- function(root) plan_contracts(read_contracts(root = root), root)

test_that("plans round trip and reject a changed source or artifact", {
  root <- project_copy()
  plan <- plan_sample(root)
  path <- tempfile()
  write_plan(plan, path)
  restored <- read_plan(path, root)
  report <- verify_contracts(restored)
  expect_identical(json_text(report), json_text(verify_contracts(plan)))
  expect_match(json_text(report), '"selected":["sample_identity"]', fixed = TRUE)
  expect_match(json_text(report), '"skipped":[]', fixed = TRUE)
  expect_false(grepl(root, json_text(report), fixed = TRUE))
  expect_false(grepl("001", json_text(report), fixed = TRUE))
  writeLines("sample_id,site_id", file.path(root, "rawdata", "samples.csv"))
  expect_error(verify_contracts(plan), "Stale")
  expect_error(read_plan(path, root), "Stale")
  plan <- plan_sample(root)
  cat("\n# changed\n", file = file.path(root, "contracts", "samples.R"), append = TRUE)
  expect_error(verify_contracts(plan), "Stale")
  plan$schema_version <- "2.0"
  expect_error(verify_contracts(plan), "Incompatible")
})

test_that("output cannot overwrite inputs, contract sources or their aliases", {
  root <- project_copy()
  plan <- plan_sample(root)
  report <- verify_contracts(plan)
  path <- file.path(root, "rawdata", "samples.csv")
  expect_error(write_plan(plan, path))
  expect_error(write_report(report, path))
  expect_error(write_report(report, file.path(root, "contracts", "samples.R")))
  if (.Platform$OS.type == "unix") {
    link <- file.path(root, "link")
    file.symlink(path, link)
    expect_error(write_report(report, link))
    hard <- file.path(root, "hard")
    file.link(path, hard)
    expect_error(write_report(report, hard))
  }
  dest <- tempfile()
  write_report(report, dest)
  expect_equal(jsonlite::read_json(dest)$verdict, "holds")
})

test_that("CLI reports scoped outcomes without executing a pipeline", {
  root <- project_copy()
  writeLines('stop("pipeline ran")', file.path(root, "pipeline.R"))
  run <- function() invar_cli(c("check", root, "--output", tempfile()))
  expect_equal(run(), 0L)
  output <- file.path(root, "results", "clean_samples.csv")
  writeLines("sample_id,site_id\n001,B", output)
  expect_equal(run(), 1L)
  unlink(output)
  expect_equal(run(), 3L)
  expect_message(expect_equal(invar_cli("bad"), 2L), "invalid")
  unlink(file.path(root, "contracts", "samples.R"))
  expect_equal(run(), 3L)
})

test_that("custom errors are redacted and cannot hide other violations", {
  root <- project_copy()
  x <- contract("c", "private description", list(a = csv("rawdata/samples.csv")),
    ensures = list(
      n = expected_nrow("a", 1),
      custom = assertion("a", function(a) stop("PRIVATE-VALUE"))
    ))
  plan <- plan_contracts(x, root)
  expect_null(attr(plan, "inline"))
  report <- verify_contracts(plan, specs = x)
  expect_equal(report$verdict, "not_holds")
  expect_equal(codes(report$contracts[[1]]), c("row_bound", "custom_error"))
  expect_false(grepl("PRIVATE-VALUE", json_text(report)))
})

test_that("aggregate blockers remain resolvable without exposing local paths", {
  root <- project_copy()
  unlink(file.path(root, "rawdata", "samples.csv"))
  plan <- plan_sample(root)
  report <- verify_contracts(plan)
  expect_true(length(report$blocking) > 0L)
  expect_true("stable_readable_csv" %in% unlist(report$resolves_with))
  expect_true(length(report$contracts[[1]]$blocking) > 0L)
  expect_false(any(grepl(root, capture.output(print(report)), fixed = TRUE)))
  expect_false(any(grepl(root, capture.output(print(plan)), fixed = TRUE)))
})

test_that("numeric parameter precision survives JSON serialization", {
  root <- project_copy()
  bound <- 1 + .Machine$double.eps
  spec <- contract("x", "precision", list(x = csv("rawdata/samples.csv")),
    ensures = list(p = same_sum("x", "x", "x", rtol = bound)))
  plan <- plan_contracts(spec, root)
  file <- tempfile()
  write_plan(plan, file)
  restored <- read_plan(file, root, specs = spec)
  expect_identical(restored$manifest[[1]]$checks[[1]]$parameters$rtol, bound)
})
