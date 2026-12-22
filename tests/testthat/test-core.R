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
