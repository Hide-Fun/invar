runtime_fixture <- function() jsonlite::read_json(test_path("fixtures", "runtime.json"))

observed <- function(audit, workspace, root = example_root(),
                     from = "/example/observation/workspace") {
  plan <- plan_contracts(read_contracts(root = root), root)
  verify_contracts(plan, runtime_audit = audit, workspace = workspace,
    provenance = "required", workspace_from = from)
}

test_that("matching saved writes are separate from content and need explicit mapping", {
  work <- project_copy()
  audit <- runtime_fixture()
  result <- observed(test_path("fixtures", "runtime.json"), work)
  expect_identical(result$verdict, "holds")
  expect_identical(result$provenance$outputs[[1]]$version_id, "version:10")
  expect_false(grepl("/example/", json_text(result), fixed = TRUE))
  expect_identical(observed(audit, work, from = NULL)$verdict, "undetermined")
  expect_identical(observed(NULL, work)$content, "holds")
  expect_identical(observed(NULL, work)$verdict, "undetermined")
  expect_identical(observed(audit, NULL)$content, "undetermined")
  writeLines("sample_id,site_id\n001,A", file.path(work, "results", "clean_samples.csv"))
  x <- observed(audit, work)
  expect_identical(x$content, "holds")
  expect_identical(x$provenance$verdict, "not_holds")
  expect_identical(x$verdict, "not_holds")
  unlink(file.path(work, "rawdata", "samples.csv"))
  expect_identical(observed(audit, work)$content, "undetermined")
})

test_that("stale files, failed runs, issues and uncertain histories cannot pass", {
  work <- project_copy()
  blocked_by <- function(change) {
    audit <- runtime_fixture()
    audit$runtime <- change(audit$runtime)
    x <- observed(audit, work)
    expect_identical(x$content, "holds")
    expect_identical(x$verdict, "undetermined")
    expect_true(nzchar(x$provenance$outputs[[1]]$resolves_with))
  }
  blocked_by(function(rt) {
    rt$versions[[2]]$output_hash <- NULL
    rt
  })
  blocked_by(function(rt) {
    rt$versions <- rt$versions[1]
    rt
  })
  blocked_by(function(rt) {
    rt$runs[[1]]$status <- "failed"
    rt
  })
  blocked_by(function(rt) {
    rt$operations[[1]]$status <- "incomplete"
    rt
  })
  blocked_by(function(rt) {
    rt$issues <- list(list(code = "observer_error"))
    rt
  })
  blocked_by(function(rt) {
    rt$versions[[2]]$overlapping_operation_ids <- list("operation:8")
    rt
  })
  blocked_by(function(rt) {
    rt$versions[[3]] <- rt$versions[[2]]
    rt$versions[[3]]$id <- "branch"
    rt
  })
  blocked_by(function(rt) {
    rt$versions[[3]] <- rt$versions[[2]]
    rt$versions[[3]]$previous_version_id <- "version:10"
    rt$versions[[3]]$id <- "version:11"
    rt$versions[[3]]$kind <- "delete"
    rt
  })
})

test_that("the last linked write determines the hash and expected producer", {
  work <- project_copy()
  audit <- runtime_fixture()
  rt <- audit$runtime
  rt$operations[[2]] <- rt$operations[[1]]
  rt$operations[[2]]$id <- "operation:10"
  rt$operations[[2]]$start_sequence <- 3L
  rt$operations[[2]]$end_sequence <- 4L
  rt$operations[[2]]$source$path <- "other.R"
  rt$versions[[3]] <- rt$versions[[2]]
  rt$versions[[3]]$id <- "version:11"
  rt$versions[[3]]$previous_version_id <- "version:10"
  rt$versions[[3]]$operation_id <- "operation:10"
  rt$operations[[2]]$output_hash <- rt$versions[[3]]$output_hash <- strrep("0", 32)
  rt$versions <- rev(rt$versions)
  audit$runtime <- rt
  expect_equal(observed(audit, work)$verdict, "not_holds")
  spec <- contract("x", "producer", list(clean = csv("results/clean_samples.csv",
    role = "output", producer = "clean.R")), ensures = list(n = expected_nrow("clean", 2)))
  plan <- plan_contracts(spec, work)
  result <- verify_contracts(plan, audit, work, "required",
    workspace_from = "/example/observation/workspace")
  expect_equal(result$verdict, "undetermined")
  expect_equal(result$provenance$outputs[[1]]$code, "producer_unconfirmed")
})
