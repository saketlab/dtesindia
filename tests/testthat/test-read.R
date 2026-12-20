test_that("layout widths match the record lengths in the NSO README", {
  lay <- dtesindia:::.extdata("dtes_layout.csv")
  widths <- tapply(as.integer(lay$end) - as.integer(lay$start) + 1L, lay$level, sum)
  expect_equal(unname(as.integer(widths)), c(62L, 70L, 54L, 74L, 74L, 378L, 378L, 126L))
  expect_true(all(lay$name[cumsum(table(lay$level))] == "multiplier"))
})

test_that("every coded variable has distinct labels", {
  codes <- dtesindia:::.extdata("dtes_codes.csv")
  expect_false(anyDuplicated(codes[c("var", "label")]) > 0)
  expect_equal(sum(codes$var == "state"), 36)
})

test_that("dtes_read parses, labels and weights trips", {
  dir <- fixture_dir()
  trips <- dtes_read("trips", dir)
  expect_equal(nrow(trips), 3)                          # trip 99 placeholders dropped
  expect_equal(trips$weight, c(100, 100, 300))
  expect_equal(as.character(trips$mode_major), c("bus", "bus", "train(railways)"))
  expect_equal(as.character(trips$state), rep("Uttar Pradesh", 3))
  expect_equal(as.character(trips$dest_state), c("Uttar Pradesh", "Uttar Pradesh", "Andhra Pradesh"))
  expect_equal(as.character(trips$gender), c("male", "female", "female"))
  expect_equal(as.character(trips$age_group), c("30-44", "30-44", "60+"))
  expect_equal(trips$hh_id, c("10001101", "10001101", "10001102"))
})

test_that("dtes_read zeroes blank amounts and treats package flag 0 as not applicable", {
  spend <- dtes_read("spending", fixture_dir())
  expect_equal(spend$package_rs, c(0, 6000))
  expect_equal(spend$food_total, c(0, 0))
  expect_true(is.na(spend$pkg_transport[1]))
  expect_equal(as.character(spend$pkg_transport[2]), "yes")
})

test_that("dtes_read reads from a zip file", {
  dir <- fixture_dir()
  zip <- file.path(dir, "DTES_data.zip")
  withr::with_dir(dir, utils::zip(zip, c("sch211l03.TXT", "sch211l04.TXT"), flags = "-q"))
  unlink(file.path(dir, "sch211l04.TXT"))
  unlink(file.path(dir, "sch211l03.TXT"))
  expect_equal(nrow(dtes_read("trips", zip)), 3)
})

test_that("dtes_read fails clearly without a path or with a missing file", {
  withr::local_envvar(DTES_PATH = "")
  expect_error(dtes_read("trips"), "DTES_PATH")
  expect_error(dtes_read("trips", tempdir()), "sch211l04.TXT not found")
})

test_that("unknown codes trigger a warning", {
  dir <- fixture_dir()
  write_fixture(dir, 3, make_record(3, person_no = "01", gender = "7", age = "40"))
  expect_warning(dtes_read("persons", dir), "gender")
})

test_that("spending tables carry trip details from the trip table", {
  spend <- dtes_read("spending", fixture_dir())
  expect_equal(as.character(spend$leading_purpose),
               c("pilgrimage and religious activities", "health and medical"))
  expect_equal(spend$n_members, c(2, 1))
  expect_equal(as.character(spend$dest_state), c("Uttar Pradesh", "Andhra Pradesh"))
})

test_that("households get per-person consumption and population-weighted quintiles", {
  dir <- fixture_dir()
  ids <- sprintf("%02d", 1:5)
  write_fixture(dir, 1, vapply(ids, function(h) make_record(1, hh_no = h), ""))
  write_fixture(dir, 2, vapply(seq_along(ids), function(i) {
    make_record(2, hh_no = ids[i], hh_size = c("1", "1", "1", "1", "6")[i],
                monthly_consumption_rs = c("1000", "2000", "3000", "4000", "6000")[i])
  }, ""))
  hh <- dtes_read("households", dir)
  expect_equal(hh$mpce, c(1000, 2000, 3000, 4000, 1000))
  # the six-person household spans 10%-70% and is placed by its upper end
  expect_equal(as.integer(hh$mpce_quintile), c(1L, 4L, 5L, 5L, 4L))
})

test_that("short_labels shortens factors, vectors and data frames", {
  f <- factor(c("bus", "train(railways)"), levels = c("train(railways)", "bus"))
  expect_equal(levels(short_labels(f)), c("train", "bus"))
  expect_equal(short_labels(c("health and medical", "x")), c("health", "x"))
  df <- short_labels(data.frame(m = f, n = 1:2))
  expect_equal(as.character(df$m), c("bus", "train"))
  expect_equal(df$n, 1:2)
})
