make_record <- function(level, ...) {
  lay <- dtesindia:::.extdata("dtes_layout.csv")
  lay <- lay[lay$level == level, ]
  vals <- list(...)
  defaults <- list(round = "80", schedule = "211", fsu = "10001", sample_type = "1",
                   sector = "1", state = "09", nss_region = "091", district = "01",
                   stratum = "01", sub_stratum = "01", sub_round = "1",
                   fod_sub_region = "0911", su = "01", sub_division = "1", sss = "1",
                   hh_no = "01", level = sprintf("%02d", level), multiplier = "10000")
  vals <- utils::modifyList(defaults, vals)
  paste(vapply(seq_len(nrow(lay)), function(i) {
    w <- as.integer(lay$end[i]) - as.integer(lay$start[i]) + 1L
    v <- vals[[lay$name[i]]]
    if (is.null(v)) strrep(" ", w) else formatC(as.character(v), width = w, flag = " ")
  }, character(1)), collapse = "")
}

write_fixture <- function(dir, level, records) {
  writeLines(records, file.path(dir, sprintf("sch211l%02d.TXT", level)), sep = "\r\n")
}

fixture_dir <- function() {
  dir <- withr::local_tempdir(.local_envir = parent.frame())
  write_fixture(dir, 3, c(
    make_record(3, person_no = "01", gender = "1", age = "40"),
    make_record(3, person_no = "02", gender = "2", age = "35"),
    make_record(3, hh_no = "02", person_no = "01", gender = "2", age = "70", multiplier = "30000")
  ))
  write_fixture(dir, 4, c(
    # within-district trip: source leaves destination blank
    make_record(4, trip_no = "01", n_members = "2", person_no = "01", age = "40", mode_major = "2",
                nights = "2", leading_purpose = "4", main_destination = "1", start_month = "02"),
    make_record(4, trip_no = "01", n_members = "2", person_no = "02", age = "35", mode_major = "2",
                nights = "2", leading_purpose = "4", main_destination = "1", start_month = "02"),
    make_record(4, hh_no = "02", trip_no = "01", n_members = "1", person_no = "01", age = "70",
                mode_major = "3", nights = "6", leading_purpose = "6", main_destination = "3",
                dest_state = "28", start_month = "05", multiplier = "30000"),
    make_record(4, trip_no = "99", person_no = "01"),
    make_record(4, hh_no = "02", trip_no = "99", person_no = "01", multiplier = "30000")
  ))
  write_fixture(dir, 6, c(
    make_record(6, trip_no = "01", trip_type = "2", pkg_transport = "0", acc_total = "1000",
                tr_total = "3000", non_package_total = "4000", total_rs = "4000"),
    make_record(6, hh_no = "02", trip_no = "01", trip_type = "1", package_rs = "6000",
                pkg_transport = "1", tr_total = "2000", non_package_total = "2000",
                total_rs = "8000", multiplier = "30000")
  ))
  dir
}
