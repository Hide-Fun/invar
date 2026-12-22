test_that("typed CSV preserves literal identifiers, quotes and whitespace", {
  path <- tempfile()
  writeLines(c('id,label,other', '001,"a,""b""", ', '1,"x', 'y",', 'NA,NA,NA'), path)
  x <- read_table(path, csv("x")$reader)$data
  expect_identical(x$id, c("001", "1", NA_character_))
  expect_identical(x$label, c('a,"b"', "x\ny", NA_character_))
  expect_identical(x$other, c(" ", "", NA_character_))
  for (bad in c("a,a\n1,2", "a,b\n1", 'a\n"x', 'a\nx"y', "a\n1,2")) {
    writeLines(bad, path)
    expect_error(read_table(path, csv("x")$reader))
  }
  writeLines("x\n3.1", path)
  expect_error(read_table(path, csv("x", c(x = "integer"))$reader))
})

test_that("sample contract accepts retained rows and blocks after failed keys", {
  root <- project_copy()
  expect_identical(sample_result(root)$content, "holds")
  clean <- file.path(root, "results", "clean_samples.csv")
  writeLines(c("sample_id,site_id", "001,A", "001,B"), clean)
  x <- sample_result(root)
  expect_identical(x$content, "not_holds")
  expect_identical(codes(x), c("ok", "duplicate_key", "ok", "ok",
    "prerequisite_failed", "prerequisite_failed"))
  writeLines("sample_id,other\n001,A", clean)
  expect_identical(sample_result(root)$content, "not_holds")
  writeLines("sample_id,site_id\n001", clean)
  expect_true("parse_failure" %in% codes(sample_result(root)))
  unlink(clean)
  expect_identical(sample_result(root)$content, "undetermined")
})

test_that("contract files are isolated, scoped and checked before reading", {
  root <- project_copy()
  file <- file.path(root, "contracts", "second.R")
  file.copy(file.path(root, "contracts", "samples.R"), file)
  expect_error(read_contracts(root = root), "Duplicate")
  expect_error(csv("../x"))
  expect_error(csv("/x"))
  expect_error(contract("x", "x", list(a = csv("x")),
    ensures = list(k = unique_key("b", "x"))))
  if (.Platform$OS.type == "unix") {
    file.symlink(tempdir(), file.path(root, "outside"))
    expect_error(resolve_path(root, "outside/x"))
  }
})

test_that("a changed declaration is rejected before reading or evaluating", {
  spec <- contract("id", "count", list(x = csv("absent.csv")),
    ensures = list(check = same_sum("x", "x", "z")))
  spec$ensures$check$params$atol <- -1
  expect_error(plan_contracts(spec, example_root()), "tolerance")
  spec$ensures$check$kind <- "other"
  expect_error(plan_contracts(spec, example_root()), "Unknown predicate")
})

test_that("cache respects reader configuration and changes after binding", {
  root <- project_copy()
  path <- "rawdata/samples.csv"
  types <- list(text = csv(path), number = csv(path, c(sample_id = "integer")))
  spec <- contract("check", "typed", types, ensures = list(
    text = column_type("text", "sample_id", "character"),
    number = column_type("number", "sample_id", "integer")
  ))
  expect_equal(verify_contracts(plan_contracts(spec, root))$verdict, "holds")
  specs <- ordered_specs(spec)
  fetch <- table_cache(specs, root, by_contract(manifest_for(specs, root)))
  writeLines("sample_id,site_id\n003,C", file.path(root, path))
  expect_identical(fetch("check")$text$error, "artifact_changed")
})

test_that("UTF-8 names and explicit missing tokens stay distinct", {
  path <- tempfile()
  writeLines(enc2utf8(c("\ufeff\u6a19\u672c,ok", "001,TRUE", "NA,FALSE", ",?")), path,
    useBytes = TRUE)
  table <- read_table(path, csv("x", c(ok = "logical"), na = "?")$reader)$data
  expect_identical(table[["\u6a19\u672c"]], c("001", "NA", ""))
  expect_identical(table$ok, c(TRUE, FALSE, NA))
})

test_that("numeric conversions reject overflow, underflow and rounded integer tokens", {
  expect_error(typed_field("9007199254740993", "double"))
  expect_error(typed_field("1e309", "double"))
  expect_error(typed_field("1e-400", "double"))
  expect_identical(typed_field("+09007199254740992", "double"), 2^53)
})
