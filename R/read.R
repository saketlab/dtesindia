.tables <- c(
  households = 1L, persons = 3L, trips = 4L, trips_30d = 5L,
  spending = 6L, spending_30d = 7L, sameday = 8L
)

# field = its var in dtes_codes.csv, where they differ
.code_alias <- c(
  state = "state", dest_state = "state", mode_major = "mode",
  mode_minor = "mode", stay_major = "stay", stay_minor = "stay",
  govt_reimbursed = "reimbursed", other_reimbursed = "reimbursed"
)

.drop_fields <- c("round", "schedule", "level", "multiplier")

.extdata <- function(file) {
  utils::read.csv(system.file("extdata", file, package = "dtesindia"),
                  colClasses = "character")
}

#' Read a DTES table
#'
#' Reads one table of the Domestic Tourism Expenditure Survey (NSS 80th
#' round, Schedule 21.1, July 2025 - June 2026) from the unit-level data
#' released by NSO, and returns a data frame with readable column names,
#' labelled codes and a survey `weight` column.
#'
#' The unit-level data is not bundled with the package. Download
#' `DTES_data.zip` from the [MoSPI microdata
#' portal](https://microdata.gov.in/NADA/index.php/catalog/307) and pass its
#' path, or the folder it was unzipped into. Set the `DTES_PATH` environment
#' variable to avoid passing `path` every time.
#'
#' @section Tables:
#' * `households`: one row per household (blocks 1, 2 and 4): household
#'   size, type, religion, social group, last month's consumption
#'   expenditure and trip counts.
#' * `persons`: one row per household member (block 3).
#' * `trips`: overnight trips in the last 365 days for holidaying, health,
#'   shopping and pilgrimage (block 5.1). **One row per member per trip**,
#'   so estimates are per visitor-trip.
#' * `trips_30d`: overnight trips in the last 30 days for business, social,
#'   education and other purposes (block 5.2), one row per member per trip.
#' * `spending`, `spending_30d`: expenditure in rupees for each trip in
#'   `trips` and `trips_30d` (blocks 6.1 and 6.2), one row per trip.
#' * `sameday`: same-day trips in the last 30 days and their expenditure
#'   (block 7), one row per trip.
#'
#' @section Columns:
#' Every table carries the household key `hh_id`, `sector`, `state`,
#' `state_code`, `district` (two-digit code, unique only within a state),
#' `nss_region`, `sub_round` and `weight`. `weight` is the final weight
#' `Multiplier / 100` for estimates pooled over all sub-rounds.
#'
#' Trip tables also get `gender` and `age_group` of the member, joined from
#' `persons`. In the source data `dest_state` is recorded only for trips
#' that leave the home state; `dtes_read()` fills it with the home state for
#' trips within the district or state, so it is always the destination state.
#' Amount columns in spending tables are in rupees, with blanks read as 0.
#' Spending tables also get the trip's `leading_purpose`, `mode_major`,
#' `stay_major`, `nights`, `n_members`, `main_destination`, `dest_state`,
#' `dest_state_code` and `start_month`, joined from `trips` or `trips_30d`.
#'
#' `households` gets `mpce`, monthly consumption expenditure per person
#' (rupees), and `mpce_quintile`, its quintile class with cut points at
#' 20% steps of the population (households weighted by `weight * hh_size`).
#'
#' @param table One of `"households"`, `"persons"`, `"trips"`,
#'   `"trips_30d"`, `"spending"`, `"spending_30d"` or `"sameday"`.
#' @param path Path to `DTES_data.zip` or the folder containing the
#'   `sch211l0*.TXT` files. Defaults to the `DTES_PATH` environment variable.
#' @return A data frame.
#' @export
#' @examples
#' \dontrun{
#' trips <- dtes_read("trips", "~/data/DTES_data.zip")
#' dtes_estimate(trips, "mode_major")
#' }
dtes_read <- function(table = names(.tables), path = Sys.getenv("DTES_PATH")) {
  table <- match.arg(table)
  if (!nzchar(path)) {
    stop("Pass `path` or set the DTES_PATH environment variable to the location of DTES_data.zip.", call. = FALSE)
  }
  if (!file.exists(path)) stop("Not found: ", path, call. = FALSE)

  level <- .tables[[table]]
  out <- .read_level(path, level)

  if (table == "households") {
    blk4 <- .read_level(path, 2L)
    keep <- setdiff(names(blk4), names(out))
    out <- cbind(out, blk4[match(out$hh_id, blk4$hh_id), keep, drop = FALSE])
    rownames(out) <- NULL
    out$hh_type <- .label_hh_type(out$hh_type, out$sector)
    out$mpce <- out$monthly_consumption_rs / out$hh_size
    out$mpce_quintile <- .weighted_quintile(out$mpce, out$weight * out$hh_size)
  }

  if (table %in% c("trips", "trips_30d")) {
    # trip 99 is an empty placeholder, one per household
    out <- out[out$trip_no != "99", , drop = FALSE]
    within_state <- out$main_destination %in% c(
      "destination within the district",
      "destination outside the district but within the state"
    )
    out$dest_state_code[within_state] <- out$state_code[within_state]
    out$dest_state[within_state] <- out$state[within_state]
    persons <- .read_level(path, 3L)
    idx <- match(paste(out$hh_id, out$person_no), paste(persons$hh_id, persons$person_no))
    out$gender <- persons$gender[idx]
  }

  if (table %in% c("spending", "spending_30d")) {
    trips <- dtes_read(if (table == "spending") "trips" else "trips_30d", path)
    trips <- trips[!duplicated(trips[c("hh_id", "trip_no")]), ]
    idx <- match(paste(out$hh_id, out$trip_no), paste(trips$hh_id, trips$trip_no))
    for (col in .trip_fields) out[[col]] <- trips[[col]][idx]
  }

  if ("age" %in% names(out)) out$age_group <- age_group(out$age)
  if (table %in% c("spending", "spending_30d", "sameday")) {
    amounts <- .amount_fields(names(out))
    out[amounts] <- lapply(out[amounts], function(v) ifelse(is.na(v), 0, v))
  }
  rownames(out) <- NULL
  out
}

#' Group ages into bands
#'
#' @param age Numeric vector of ages in years.
#' @return A factor with levels `0-14`, `15-29`, `30-44`, `45-59`, `60+`.
#' @export
#' @examples
#' age_group(c(5, 22, 71))
age_group <- function(age) {
  cut(age, c(-Inf, 14, 29, 44, 59, Inf),
      labels = c("0-14", "15-29", "30-44", "45-59", "60+"))
}

.trip_fields <- c("leading_purpose", "mode_major", "stay_major", "nights", "n_members",
                  "main_destination", "dest_state", "dest_state_code", "start_month")

# ties split by row order: MPCE heaps at round values, which would skew class sizes
.weighted_quintile <- function(x, w) {
  ok <- !is.na(x) & !is.na(w)
  o <- order(x[ok])
  share <- cumsum(w[ok][o]) / sum(w[ok])
  q <- rep(NA_integer_, length(x))
  q[which(ok)[o]] <- pmin(5L, floor(share * 5 - 1e-9) + 1L)
  factor(q, levels = 1:5, labels = c("Q1 (poorest)", "Q2", "Q3", "Q4", "Q5 (richest)"))
}

.amount_fields <- function(nms) {
  grep("_rs$|^acc_|^food_|^tr_|^shop_|^rec_|^health_|_total$", nms, value = TRUE)
}

.read_level <- function(path, level) {
  lines <- .read_lines(path, level)
  lay <- .extdata("dtes_layout.csv")
  lay <- lay[lay$level == level, ]
  width <- max(as.integer(lay$end))
  bad <- nchar(lines) != width
  if (any(bad)) {
    stop(sprintf("%d records in level %02d are not %d characters long.", sum(bad), level, width), call. = FALSE)
  }

  cols <- lapply(seq_len(nrow(lay)), function(i) {
    v <- trimws(substring(lines, as.integer(lay$start[i]), as.integer(lay$end[i])))
    v[v == ""] <- NA
    if (lay$type[i] == "num") as.numeric(v) else v
  })
  names(cols) <- lay$name
  out <- list2DF(cols)

  out$hh_id <- paste0(out$fsu, out$sss, out$hh_no)
  out$weight <- out$multiplier / 100
  out$state_code <- out$state
  if ("dest_state" %in% names(out)) out$dest_state_code <- out$dest_state
  out <- .label_codes(out)
  out[setdiff(names(out), .drop_fields)]
}

.read_lines <- function(path, level) {
  pattern <- sprintf("^sch211l%02d\\.txt$", level)
  if (dir.exists(path)) {
    files <- list.files(path, full.names = TRUE)
    file <- files[grepl(pattern, basename(files), ignore.case = TRUE)]
    if (length(file) != 1) stop(sprintf("sch211l%02d.TXT not found in %s", level, path), call. = FALSE)
    return(readLines(file))
  }
  files <- utils::unzip(path, list = TRUE)$Name
  file <- files[grepl(pattern, basename(files), ignore.case = TRUE)]
  if (length(file) != 1) stop(sprintf("sch211l%02d.TXT not found in %s", level, path), call. = FALSE)
  con <- unz(path, file)
  on.exit(close(con))
  readLines(con)
}

.label_codes <- function(df) {
  codes <- .extdata("dtes_codes.csv")
  for (col in names(df)) {
    var <- if (col %in% names(.code_alias)) .code_alias[[col]] else col
    lab <- codes[codes$var == var, ]
    if (!nrow(lab)) next
    # 0 means not applicable (non-package trip)
    if (startsWith(col, "pkg_")) df[[col]][df[[col]] %in% "0"] <- NA
    labelled <- lab$label[match(as.integer(df[[col]]), as.integer(lab$code))]
    unknown <- unique(df[[col]][!is.na(df[[col]]) & is.na(labelled)])
    if (length(unknown)) {
      warning(sprintf("`%s` has codes not in the NSO code list, set to NA: %s",
                      col, paste(utils::head(sort(unknown), 10), collapse = ", ")), call. = FALSE)
    }
    df[[col]] <- factor(labelled, levels = lab$label)
  }
  df
}

.label_hh_type <- function(code, sector) {
  codes <- .extdata("dtes_codes.csv")
  rural <- codes[codes$var == "hh_type_rural", ]
  urban <- codes[codes$var == "hh_type_urban", ]
  code <- as.integer(code)
  out <- ifelse(sector == "Rural",
                rural$label[match(code, as.integer(rural$code))],
                urban$label[match(code, as.integer(urban$code))])
  factor(out, levels = unique(c(rural$label, urban$label)))
}
