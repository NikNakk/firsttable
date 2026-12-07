test_that("SMD uses fixed reference SD and second group direction", {
  d <- data.frame(g = factor(rep(c("IV", "SC"), each = 3)),
                  x = c(1, 2, 3, 2, 3, 4))
  opts <- first_table_options(include_p = FALSE, include_smd = TRUE,
                              smd_denom = "treated")
  t <- first_table(d, Age = x, .column_variable = g, .options = opts)
  expect_equal(t$SMD, "1.00")
  ref <- d
  ref$x <- ref$x * 2
  t <- first_table(d, Age = x, .column_variable = g, .options = opts,
                   .smd_reference_data = ref)
  expect_equal(t$SMD, "0.50")
})

test_that("binary and degenerate SMDs are handled", {
  opts <- first_table_options(include_smd = TRUE)
  g <- factor(rep(c("IV", "SC"), each = 4))
  x <- c(0, 0, 1, 1, 0, 1, 1, 1)
  expect_equal(balance_smd(x, g, x, g, opts, binary = TRUE),
               .25 / sqrt((.25 + .1875) / 2))
  expect_equal(balance_smd(rep(1, 8), g, rep(1, 8), g, opts), 0)
  expect_true(is.infinite(balance_smd(as.numeric(g), g, as.numeric(g), g, opts)))
  expect_true(is.na(balance_smd(rep(NA_real_, 8), g, x, g, opts)))
})

test_that("SMD remains opt-in and supports count rows", {
  d <- data.frame(g = rep(c(FALSE, TRUE), each = 3), x = 1:6)
  t <- first_table(d, x, .column_variable = g,
                   .options = list(include_p = FALSE))
  expect_false("SMD" %in% names(t))
  t <- first_table(d, x, .column_variable = g,
                   .options = list(include_p = FALSE, include_smd = TRUE,
                                   include_n_per_col = "row"))
  expect_equal(t$SMD, c("", "3.00"))
})
