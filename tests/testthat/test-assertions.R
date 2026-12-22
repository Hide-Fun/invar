assess <- function(pred, ...) {
  run_predicate(pred, lapply(list(...), function(x) list(data = x)))
}

test_that("swapping two sites is visible even when IDs and counts agree", {
  root <- project_copy()
  writeLines("sample_id,site_id\n001,B\n002,A", file.path(root, "results", "clean_samples.csv"))
  x <- sample_result(root)
  expect_identical(x$content, "not_holds")
  expect_identical(x$assertions[[6]]$code, "mapping_changed")
  expect_equal(x$assertions[[6]]$violation_count, 2)
})

test_that("tuples retain component types and boundaries", {
  a <- data.frame(x = c("a|b", "a"), y = c("c", "b|c"), z = 1:2)
  by <- c("x", "y")
  expect_equal(assess(unique_key("a", by), a = a)$verdict, "holds")
  eq <- same_keys("a", "b", by)
  expect_equal(assess(eq, a = a[1, ], b = a[2, ])$code, "key_mismatch")
  expect_equal(assess(eq, a = a, b = a[c(1, 2, 1), ])$verdict, "holds")
  expect_equal(assess(same_keys("a", "b", "z"), a = a,
    b = transform(a, z = as.character(z)))$code, "key_type_mismatch")
  for (bad in c("", NA_character_)) {
    expect_equal(assess(unique_key("a", "x"), a = data.frame(x = bad))$code,
      "invalid_key")
  }
  p <- preserve_mapping("a", "b", by, "z")
  expect_equal(assess(p, a = a, b = a[2:1, ])$verdict, "holds")
  expect_equal(assess(p, a = a, b = a[0, ])$verdict, "holds")
})

test_that("exclusions partition the source with complete reasons", {
  a <- data.frame(id = letters[1:3], why = "removed")
  check <- function(x) {
    p <- accounted_exclusions("a", "b", "x", "id", "why")
    assess(p, a = a, b = a[1, ], x = x)$code
  }
  expect_equal(check(a[2:3, ]), "ok")
  expect_equal(check(a[2, ]), "partition_mismatch")
  expect_equal(check(a), "overlap")
  expect_equal(check(a[c(2, 2, 3), ]), "duplicate_key")
  expect_equal(check(transform(a[2:3, ], why = " ")), "missing_reason")
  expect_equal(check(transform(a[2:3, ], why = NA)), "missing_reason")
})

test_that("offsetting group errors, empty sets and tolerance boundaries", {
  a <- data.frame(g = c("x", "y", "x"), z = c(2, 4, 6))
  b <- transform(a, z = c(3, 3, 6))
  group <- same_group_totals("a", "b", "g", "z")
  expect_equal(assess(same_sum("a", "b", "z"), a = a, b = b)$code, "ok")
  expect_equal(assess(group, a = a, b = b)$violation_count, 2)
  expect_equal(assess(group, a = a, b = a[3:1, ])$code, "ok")
  expect_equal(assess(group, a = a, b = a[1, ])$code, "group_mismatch")
  expect_equal(assess(group, a = a[0, ], b = a[0, ])$code, "ok")
  compare <- function(y, ...) {
    assess(equal_within("a", "b", "z", ...), a = a, b = y)$code
  }
  expect_equal(compare(b, atol = 1), "ok")
  expect_equal(compare(b, atol = .99), "numeric_difference")
  expect_equal(compare(b, rtol = 1 / 3), "ok")
  expect_equal(compare(b[1, ]), "length_mismatch")
  expect_equal(compare(transform(b, z = NA_real_)), "nonfinite_operand")
  expect_error(equal_within("a", "b", "z", rtol = -1))
  expect_error(same_sum("a", "b", "z", atol = Inf))
  expect_equal(assess(expected_nrow("a", min = 1), a = a[0, ])$code, "row_bound")
  expect_equal(assess(same_nrow("a", "b"), a = a, b = b)$code, "ok")
  expect_equal(assess(column_type("a", "z", "double"), a = a)$code, "ok")
  expect_equal(assess(has_columns("a", "id"), a = a)$code, "missing_column")
})

test_that("custom results are bounded by the result protocol", {
  check <- function(f) {
    assess(assertion("a", f), a = data.frame(x = 1), other = data.frame(y = 2))
  }
  expect_equal(check(function(a) a$x == 1)$code, "ok")
  expect_equal(check(function(a) NA)$code, "custom_na")
  expect_equal(check(function(a) c(TRUE, TRUE))$code, "invalid_return")
  expect_equal(check(function(a) stop("private"))$code, "custom_error")
  expect_equal(check(function(a) list(verdict = "not_holds",
    violation_count = 3))$violation_count, 3)
})

test_that("key comparisons do not treat alias names as function arguments", {
  a <- data.frame(x = "001")
  b <- data.frame(x = "002")
  expect_equal(assess(same_keys("recursive", "use.names", "x"),
    recursive = a, use.names = b)$code, "key_mismatch")
})
