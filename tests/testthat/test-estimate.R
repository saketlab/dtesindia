df <- data.frame(
  mode = factor(c("bus", "train", "bus", "air")),
  nights = c(2, 4, 1, 3),
  sector = c("Rural", "Rural", "Urban", "Urban"),
  weight = c(10, 5, 8, 2)
)

test_that("categorical estimates are weighted shares that sum to 100", {
  out <- dtes_estimate(df, "mode")
  expect_equal(out$pct[out$mode == "bus"], 100 * 18 / 25)
  expect_equal(sum(out$pct), 100)
  by <- dtes_estimate(df, "mode", by = "sector")
  expect_equal(as.vector(tapply(by$pct, by$sector, sum)), c(100, 100))
  expect_equal(by$n, c(1L, 1L, 1L, 1L))
})

test_that("numeric estimates are weighted means", {
  out <- dtes_estimate(df, "nights", by = "sector")
  expect_equal(out$mean, c((2 * 10 + 4 * 5) / 15, (1 * 8 + 3 * 2) / 10))
  expect_equal(dtes_estimate(df, "nights")$mean, (20 + 20 + 8 + 6) / 25)
})

test_that("missing values are dropped and bad columns are reported", {
  d <- df
  d$mode[1] <- NA
  expect_equal(sum(dtes_estimate(d, "mode")$n), 3L)
  expect_error(dtes_estimate(df, "nope"), "nope")
})

test_that("dtes_flows fills within-state destinations and normalises by origin", {
  trips <- dtes_read("trips", fixture_dir())
  f <- dtes_flows(trips)
  expect_equal(nrow(f), 2)
  up <- f[f$destination == "Uttar Pradesh", ]
  expect_equal(up$pct_of_origin, 100 * 200 / 500)
  expect_equal(f$pct_of_destination, c(100, 100))
})

test_that("dtes_spend_shares splits total spending by component", {
  out <- dtes_spend_shares(dtes_read("spending", fixture_dir()))
  total <- 4000 * 100 + 8000 * 300
  expect_equal(out$pct[out$component == "package"], 100 * 6000 * 300 / total)
  expect_equal(out$pct[out$component == "transport"], 100 * (3000 * 100 + 2000 * 300) / total)
  expect_equal(sum(out$pct), 100)
  expect_equal(out$mean_rs[out$component == "accommodation"], 1000 * 100 / 400)
})

test_that("groups whose labels contain dots are never merged", {
  d <- data.frame(a = c("x.y", "x", "x"), b = c("z", "y.z", "y.z"),
                  v = c("p", "q", "q"), w = c(1, 10, 100))
  out <- dtes_estimate(d, "v", by = c("a", "b"), weight = "w")
  expect_equal(nrow(out), 2)
  expect_equal(out$pct, c(100, 100))
})
