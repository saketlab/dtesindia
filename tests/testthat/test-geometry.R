test_that("district lookup has one row per code and unique boundary names", {
  d <- dtes_districts()
  expect_equal(nrow(d), 765)
  expect_false(anyDuplicated(d[c("state_code", "district")]) > 0)
  named <- d[!is.na(d$lgd_name), ]
  expect_false(anyDuplicated(named[c("state_code", "lgd_name")]) > 0)
  expect_equal(d$lgd_name[d$state_code == "09" & d$district_name %in% "Allahabad"], "Prayagraj")
})

test_that("all NSS state names match bharatviz boundaries", {
  skip_if_offline("geo.bharatviz.org")
  geo <- dtesindia:::.bharatviz_boundaries("state")
  nss <- dtesindia:::.state_names()
  nss[nss %in% names(dtesindia:::.bharatviz_state)] <- dtesindia:::.bharatviz_state
  expect_setequal(nss, geo$state_name)
})

test_that("attach_geometry joins state estimates", {
  skip_if_offline("geo.bharatviz.org")
  est <- data.frame(state = c("Uttar Pradesh", "Dadra & Nagar Haveli and Daman & Diu"), pct = c(10, 20))
  map <- attach_geometry(est)
  expect_s3_class(map, "sf")
  expect_equal(nrow(map), 36)
  expect_equal(map$pct[map$state_name == "DNHDD"], 20)
})
