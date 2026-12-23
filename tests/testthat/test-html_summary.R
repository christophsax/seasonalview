test_that("html_tests uses Box-Ljung statistic and p-value from summary.seas", {
  m <- seasonal::seas(AirPassengers)
  s <- summary(m)
  html <- seasonalview:::html_tests(m)

  expected_stat <- formatC(s$lbq["statistic"], digits = 4)
  legacy_stat <- formatC(
    stats::Box.test(s$resid, lag = 24, type = "Ljung")$statistic,
    digits = 4
  )

  expect_false(identical(expected_stat, legacy_stat))
  expect_match(html, expected_stat, fixed = TRUE)
  expect_no_match(html, legacy_stat, fixed = TRUE)
  expect_match(html, "QS", fixed = TRUE)
  expect_match(html, "Shapiro", fixed = TRUE)
})

test_that("html_tests renders Box-Ljung significance badge from summary.seas p-value", {
  m <- seasonal::seas(UKDriverDeaths)
  s <- summary(m)
  html <- seasonalview:::html_tests(m)

  expect_lt(s$lbq["p.value"], 0.05)
  expect_gte(s$lbq["p.value"], 0.01)
  expect_match(html, formatC(s$lbq["statistic"], digits = 4), fixed = TRUE)
  expect_match(
    html,
    "Box-Ljung.*<span class=\"label label-table label-warning\">5%</span>"
  )
})
