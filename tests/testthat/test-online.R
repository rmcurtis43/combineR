# These read data over the internet, so they are skipped on CRAN and offline.

test_that("pull_combine_data() returns recent combines (issue #1)", {
  skip_on_cran()
  skip_if_offline("github.com")
  d <- pull_combine_data(2025, 2026)
  expect_gt(nrow(d), 500)
  expect_setequal(unique(d$combine_year), c(2025, 2026))
  expect_false(anyNA(d$position2))
})

test_that("benchmark_table() runs without error (issue #1)", {
  skip_on_cran()
  skip_if_offline("github.com")
  for (test in c("40yd", "Vertical Jump", "Broad Jump", "Bench", "3cone", "Shuttle", "Height", "Weight")) {
    expect_no_error(utils::capture.output(benchmark_table(test, c("DB", "WR", "OL"))))
  }
})

test_that("benchmark percentiles run fastest (100th) to slowest (<10th)", {
  skip_on_cran()
  skip_if_offline("github.com")
  utils::capture.output(t <- benchmark_table("40yd", "WR"))
  html <- as.character(t)
  best  <- as.numeric(regmatches(html, regexpr("(?<=\u2264)[0-9.]+", html, perl = TRUE)))
  worst <- as.numeric(regmatches(html, regexpr("(?<=&gt;)[0-9.]+(?=</td>)", html, perl = TRUE)))
  expect_length(best, 1)
  expect_length(worst, 1)
  expect_gt(best, 4)       # a plausible WR 40 time
  expect_lt(best, worst)   # top bin is faster than bottom bin
})

test_that("pull_combine_data() fills in draft picks for the newest class", {
  skip_on_cran()
  skip_if_offline("github.com")
  d <- pull_combine_data(2026, 2026)
  mendoza <- d[d$player == "Fernando Mendoza", ]
  expect_equal(mendoza$draft_overall_pick, 1)
  expect_equal(mendoza$draft_team, "Las Vegas Raiders")
  expect_type(d$weight_lbs, "double")
})
