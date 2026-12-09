test_that("epi_survfit_to_df converts survfit objects", {
  skip_if_not_installed("survival")
  fit <- survival::survfit(survival::Surv(time, status) ~ sex, data = survival::lung)
  df <- epi_survfit_to_df(fit)
  expect_true(is.data.frame(df))
  expect_true(all(c("time", "surv") %in% names(df)))
  expect_equal(nrow(df), length(fit$time))
})

test_that("epi_plot_km creates plot and saves to file", {
  skip_if_not_installed("survival")
  skip_if_not_installed("ggplot2")
  fit <- survival::survfit(survival::Surv(time, status) ~ sex, data = survival::lung)
  tmp <- tempfile(fileext = ".png")
  p <- epi_plot_km(fit, group_var = "sex", save_path = tmp)
  expect_true(inherits(p, "ggplot"))
  expect_true(file.exists(tmp))
})

test_that("survival group fields preserve punctuation and names", {
  skip_if_not_installed("survival")
  data <- data.frame(t = 1:8, event = 1, site = rep(c("North, rural", "South"), 4),
                     arm = rep(c("A", "A", "B", "B"), 2))
  one <- survival::survfit(survival::Surv(t, event) ~ site, data = data)
  two <- survival::survfit(survival::Surv(t, event) ~ site + arm, data = data)
  expect_setequal(epi_survfit_to_df(one)$site, data$site)
  expect_setequal(epi_survfit_to_df(two)$site, data$site)
  expect_setequal(epi_survfit_to_df(two)$arm, data$arm)
})
