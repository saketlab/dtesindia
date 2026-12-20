# Builds dtes_layout.csv and dtes_codes.csv from NSO's Data_Layout80211.xlsx and CODEs_for_Blocks_of_Sch211.xlsx.
# Usage: Rscript data-raw/build_dictionary.R <dir containing the two xlsx files>

args <- commandArgs(trailingOnly = TRUE)
src <- if (length(args)) args[[1]] else "../householdtravelsurveyindia/data"

# ---- layout ---------------------------------------------------------------

raw <- readxl::read_excel(file.path(src, "Data_Layout80211.xlsx"),
                          col_names = FALSE, .name_repair = "minimal")
raw <- as.data.frame(raw)
items <- list()
lv <- NA_integer_
for (i in seq_len(nrow(raw))) {
  b <- raw[[2]][i]
  if (!is.na(b) && grepl("LEVEL", b)) {
    lv <- as.integer(sub(".*LEVEL\\s*-\\s*(\\d+).*", "\\1", b))
  } else if (!is.na(lv) && grepl("^[0-9]+$", raw[[1]][i]) && !is.na(suppressWarnings(as.numeric(raw[[6]][i])))) {
    items[[length(items) + 1]] <- data.frame(level = lv, label = trimws(gsub("\\s+", " ", b)), width = as.integer(raw[[6]][i]))
  }
}
items <- do.call(rbind, items)

prefix <- c("round", "schedule", "fsu", "sample_type", "sector", "state",
            "nss_region", "district", "stratum", "sub_stratum", "sub_round",
            "fod_sub_region", "su", "sub_division", "sss", "hh_no", "level")
trip_fields <- c("trip_no", "n_members", "person_no", "age", "purpose",
                 "trip_type", "mode_major", "mode_minor", "stay_major",
                 "stay_minor", "nights", "leading_purpose", "start_month",
                 "main_destination", "dest_state")
spend_fields <- c(
  "trip_no", "trip_type",
  "package_rs", "pkg_transport", "pkg_accommodation", "pkg_food", "pkg_sightseeing",
  "acc_hotel", "acc_guest_house", "acc_dharamshala", "acc_rented_house",
  "acc_homestay", "acc_others", "acc_total",
  "food_in_accommodation", "food_outside", "food_total",
  "tr_rail", "tr_bus", "tr_own_vehicle", "tr_hired_vehicle", "tr_water",
  "tr_air", "tr_travel_agency", "tr_others", "tr_total",
  "shop_clothing", "shop_processed_food", "shop_alcohol_tobacco",
  "shop_travel_goods", "shop_footwear", "shop_toiletries", "shop_jewellery",
  "shop_books", "shop_souvenir", "shop_others", "shop_total",
  "rec_entertainment", "rec_religious", "rec_cultural", "rec_sports",
  "health_medicine", "health_accessories", "health_services", "health_total",
  "rec_health_total", "other_rs", "non_package_total", "total_rs",
  "govt_reimbursed", "govt_amount_rs", "other_reimbursed", "other_amount_rs",
  "book_operator_online", "book_operator_offline", "book_direct_online",
  "book_direct_offline", "tour_guide")
names_by_level <- list(
  `1` = c(prefix, "survey_code", "substitution_reason", "survey_date",
          "canvass_minutes", "response_code"),
  `2` = c(prefix, "hh_size", "hh_type", "religion", "social_group",
          "any_trip_365d", "n_trips_365d_business", "n_trips_365d_social",
          "n_trips_365d_education", "n_trips_365d_others", "any_trip_30d",
          "any_sameday_30d", "monthly_consumption_rs"),
  `3` = c(prefix, "person_no", "relation", "gender", "age", "marital_status"),
  `4` = c(prefix, trip_fields),
  `5` = c(prefix, trip_fields),
  `6` = c(prefix, spend_fields),
  `7` = c(prefix, spend_fields),
  `8` = c(prefix, "trip_no", "n_members", "leading_purpose", "package_rs",
          "acc_total", "food_total", "tr_total", "shop_total",
          "rec_total", "health_total", "other_rs", "non_package_total",
          "total_rs", "book_operator_online", "book_operator_offline",
          "book_direct_online", "book_direct_offline", "tour_guide")
)
record_length <- c(62, 70, 54, 74, 74, 378, 378, 126)  # from README_DTES_211_80

numeric_fields <- c("hh_size", "monthly_consumption_rs", "age", "n_members",
                    "nights", "canvass_minutes", "multiplier",
                    grep("^n_trips_|_rs$|^acc_|^food_|^tr_|^shop_|^rec_|^health_|_total$",
                         unique(unlist(names_by_level)), value = TRUE))

layout <- do.call(rbind, lapply(names(names_by_level), function(l) {
  it <- items[items$level == as.integer(l), ]
  nm <- c(names_by_level[[l]], "multiplier")
  stopifnot(
    "field count mismatch" = nrow(it) == length(nm),
    "record length mismatch" = sum(it$width) == record_length[as.integer(l)],
    "last field is not the multiplier" = it$label[nrow(it)] == "Multiplier"
  )
  end <- cumsum(it$width)
  data.frame(level = as.integer(l), name = nm, start = end - it$width + 1L,
             end = end, type = ifelse(nm %in% numeric_fields, "num", "chr"),
             label = it$label)
}))

# names are assigned by position, so spot-check against NSO labels
chk <- function(lv, nm, pattern) {
  lab <- layout$label[layout$level == lv & layout$name == nm]
  if (!grepl(pattern, lab, ignore.case = TRUE)) stop(sprintf("level %d %s is '%s'", lv, nm, lab))
}
chk(1, "survey_date", "date"); chk(2, "monthly_consumption_rs", "consumption")
chk(3, "gender", "gender"); chk(4, "dest_state", "destination state")
chk(4, "nights", "nights"); chk(6, "tr_air", "air"); chk(6, "total_rs", "^total")
chk(6, "tour_guide", "tour guide"); chk(6, "rec_health_total", "8\\.5\\.0")
chk(7, "health_total", "8\\.5\\.1"); chk(8, "health_total", "health")
chk(8, "total_rs", "^total"); chk(2, "n_trips_365d_education", "education")
for (l in 1:8) chk(l, "state", "^state$")

write.csv(layout, "inst/extdata/dtes_layout.csv", row.names = FALSE)

# ---- codes ----------------------------------------------------------------

sheets <- readxl::excel_sheets(file.path(src, "CODEs_for_Blocks_of_Sch211.xlsx"))
codes <- do.call(rbind, lapply(sheets, function(s) {
  x <- as.data.frame(readxl::read_excel(file.path(src, "CODEs_for_Blocks_of_Sch211.xlsx"), sheet = s, skip = 1))
  x[!is.na(x$CODE), c("BLOCK", "COL_ITEM", "VARIABLE_NAME", "CODE", "CODE_DESCRIPTION")]
}))
pick <- function(var, block, item, pattern = NULL) {
  x <- codes[codes$BLOCK == block & codes$COL_ITEM == item, ]
  if (!is.null(pattern)) x <- x[grepl(pattern, x$VARIABLE_NAME, ignore.case = TRUE), ]
  stopifnot(nrow(x) > 0)
  data.frame(var = var, code = as.integer(x$CODE), label = trimws(gsub("\\s+", " ", x$CODE_DESCRIPTION)))
}
yes_no <- c("any_trip_365d", "any_trip_30d", "any_sameday_30d", "pkg_transport",
            "pkg_accommodation", "pkg_food", "pkg_sightseeing",
            "book_operator_online", "book_operator_offline",
            "book_direct_online", "book_direct_offline", "tour_guide")
out <- rbind(
  pick("sector", "BLOCK_01", "ITM_01"),
  pick("sample_type", "BLOCK_01", "ITM_02"),
  pick("survey_code", "BLOCK_01", "ITM_15"),
  pick("substitution_reason", "BLOCK_01", "ITM_16"),
  pick("response_code", "BLOCK_02", "ITM_09"),
  pick("relation", "BLOCK_03", "COL_03"),
  pick("gender", "BLOCK_03", "COL_04"),
  pick("marital_status", "BLOCK_03", "COL_06"),
  pick("hh_type_rural", "BLOCK_04", "ITM_02", "rural"),
  pick("hh_type_urban", "BLOCK_04", "ITM_02", "urban"),
  pick("religion", "BLOCK_04", "ITM_03"),
  pick("social_group", "BLOCK_04", "ITM_04"),
  pick("purpose", "BLOCK_5.1", "COL_05"),
  pick("leading_purpose", "BLOCK_07", "COL_03"),  # full list; block 5.1 uses a subset
  pick("trip_type", "BLOCK_5.1", "COL_06"),
  pick("trip_type", "BLOCK_5.1", "COL_07", "type of trip"),
  pick("mode", "BLOCK_5.1", "COL_07", "mode"),
  pick("stay", "BLOCK_5.1", "COL_09"),
  pick("start_month", "BLOCK_5.1", "COL_13"),
  pick("main_destination", "BLOCK_5.1", "COL_14"),
  pick("state", "BLOCK_5.1", "COL_15"),
  pick("reimbursed", "BLOCK_6.1", "ITM_12"),
  do.call(rbind, lapply(yes_no, function(v) data.frame(var = v, code = 1:2, label = c("yes", "no"))))
)
out <- out[!duplicated(out[c("var", "code")]), ]
# NSO labels both of these "others"
out$label[out$var == "stay" & out$code == 9] <- "others (commercial)"
out$label[out$var == "stay" & out$code == 19] <- "others (non-commercial)"
stopifnot("duplicate labels within a variable" = !anyDuplicated(out[c("var", "label")]))
stopifnot(sum(out$var == "state") == 36, all(c(25, 36, 37) %in% out$code[out$var == "state"]))
write.csv(out[order(out$var, out$code), ], "inst/extdata/dtes_codes.csv", row.names = FALSE)
message("Wrote ", nrow(layout), " layout fields and ", nrow(out), " codes.")
