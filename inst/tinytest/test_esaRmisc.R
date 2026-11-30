# wy_yday
expect_equal(
  wy_yday(
    c(
      "2016-10-01",
      "2017-03-01",
      "2016-03-01",
      "2017-09-30",
      "2016-09-30"
    )
  ),
  c(1, 152, 153, 365, 366)
)
expect_error(wy_yday("02/19/78"))
expect_error(wy_yday(100))

# wy_week
expect_equal(
  wy_week(seq(as.Date("2022-10-01"), as.Date("2023-09-30"), by = "1 week")),
  1:53
)
expect_error(wy_week("02/19/78"))
expect_error(wy_week(100))

# wy_date
expect_equal(
  wy_date(c(1, 152, 365), 2017),
  as.Date(c("2016-10-01", "2017-03-01", "2017-09-30"))
)
expect_equal(wy_date(c(153, 366), 2016), as.Date(c("2016-03-01", "2016-09-30")))

# water_year
expect_equal(
  water_year(c("2022-10-01", "2022-12-31", "2023-01-01", "2023-09-30")),
  rep(2023, 4)
)

# exceedance_prob
expect_equal(exceedance_prob(c(10, 40, 20, 30)), c(0.8, 0.2, 0.6, 0.4))
# ties share the "equaled or exceeded" probability
expect_equal(exceedance_prob(c(5, 5, 1, 9)), c(0.6, 0.6, 0.8, 0.2))
# missing values are excluded and return NA
expect_equal(exceedance_prob(c(10, NA, 20, 30)), c(0.75, NA, 0.5, 0.25))

# exceedance_flow
expect_equal(exceedance_flow(c(10, 20, 30), c(0.25, 0.5, 0.75)), c(30, 20, 10))
expect_equal(
  exceedance_flow(c(10, NA, 20, 30), c(0.25, 0.5, 0.75)),
  c(30, 20, 10)
)
set.seed(1)
f = runif(30, 0, 10000)
expect_equal(
  exceedance_flow(f, seq(0.1, 0.9, 0.1)),
  unname(quantile(f, 1 - seq(0.1, 0.9, 0.1), type = 6))
)
# probabilities outside the observed range return the max/min flow
expect_equal(exceedance_flow(f, c(0.01, 0.99)), c(max(f), min(f)))
expect_equal(exceedance_flow(c(5, 5, 5, 1), c(0.2, 0.4, 0.6, 0.8)), c(5, 5, 5, 1))
expect_equal(exceedance_flow(c(NA, NA), 0.5), NA_real_)
expect_equal(exceedance_flow(c(7, 7), c(0.1, 0.9)), c(7, 7))
