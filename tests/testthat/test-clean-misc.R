context("episcout miscellaneous cleaning functions")

library(episcout)
library(testthat)
library(data.table)

# epi_clean_drop_zero_levels_vector

test_that("epi_clean_drop_zero_levels_vector removes unused levels", {
  f <- factor(c("a", "b", "a"), levels = c("a", "b", "c"))
  res <- epi_clean_drop_zero_levels_vector(f)
  expect_equal(levels(res), c("a", "b"))
})

test_that("epi_clean_drop_zero_levels_vector errors for non-factor", {
  expect_error(epi_clean_drop_zero_levels_vector(c(1, 2)), "not a factor")
})

# epi_clean_fct_to_na

test_that("epi_clean_fct_to_na converts values", {
  vec <- factor(c("M", "F", "Unknown", "M"), levels = c("M", "F", "Unknown"))
  res <- getFromNamespace("epi_clean_fct_to_na", "episcout")(vec, "Unknown")
  expect_equal(as.character(res), c("M", "F", NA, "M"))
  expect_false("Unknown" %in% levels(res))
})

test_that("epi_clean_fct_to_na errors for non-factor", {
  expect_error(getFromNamespace("epi_clean_fct_to_na", "episcout")(1:3, 1))
})

# epi_clean_int_to_factor

test_that("epi_clean_int_to_factor converts integer columns", {
  dt <- data.table(
    a = 1:3,
    b = as.integer(c(4, 5, 6)),
    c = as.IDate("2020-01-01") + 0:2
  )
  res <- getFromNamespace("epi_clean_int_to_factor", "episcout")(dt)
  expect_true(is.factor(res$a))
  expect_true(is.factor(res$b))
  expect_true(inherits(res$c, "IDate"))
})
