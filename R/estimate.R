#' Weighted estimates from a DTES table
#'
#' Computes survey-weighted estimates of one variable, optionally within
#' groups. For a categorical variable (factor or character) it returns the
#' percentage distribution across its categories; for a numeric variable it
#' returns the weighted mean.
#'
#' Rows with a missing value in `x`, `by` or the weight are dropped. NSO
#' advises using DTES for tourism indicators (shares, averages, ratios), not
#' for population counts of households, persons or trips, so no totals are
#' returned.
#'
#' @param data A data frame from [dtes_read()].
#' @param x Name of the variable to estimate.
#' @param by Optional character vector of grouping variables.
#' @param weight Name of the weight column.
#' @return A data frame with the `by` columns and either `x` and `pct`
#'   (categorical) or `mean` (numeric), plus `n`, the unweighted number of
#'   sample rows behind each estimate.
#' @export
#' @examples
#' df <- data.frame(
#'   mode = c("bus", "train", "bus", "air"),
#'   nights = c(2, 4, 1, 3),
#'   sector = c("Rural", "Rural", "Urban", "Urban"),
#'   weight = c(10, 5, 8, 2)
#' )
#' dtes_estimate(df, "mode")
#' dtes_estimate(df, "nights", by = "sector")
dtes_estimate <- function(data, x, by = NULL, weight = "weight") {
  .check_cols(data, c(x, by, weight))
  keep <- stats::complete.cases(data[c(x, by, weight)])
  d <- data[keep, c(by, x, weight), drop = FALSE]
  if (!nrow(d)) stop("No rows left after dropping missing values.", call. = FALSE)

  if (is.numeric(d[[x]])) {
    out <- .group_sum(d, by, list(sw = d[[x]] * d[[weight]], w = d[[weight]], n = 1L))
    out$mean <- out$sw / out$w
    return(.finish(out[c(by, "mean", "n")], by, "mean"))
  }

  out <- .group_sum(d, c(by, x), list(w = d[[weight]], n = 1L))
  total <- if (length(by)) stats::ave(out$w, .group_id(out[by]), FUN = sum) else sum(out$w)
  out$pct <- 100 * out$w / total
  .finish(out[c(by, x, "pct", "n")], by, "pct")
}

#' Where trip money goes
#'
#' Splits total trip expenditure into its components (package, accommodation,
#' food, transport, shopping, recreation and health, others) as a share of
#' all spending: the ratio of weighted sums, so trips that spend more count
#' for more. Also returns the weighted mean expenditure per trip.
#'
#' @param spending A `spending`, `spending_30d` or `sameday` table from
#'   [dtes_read()].
#' @param by Optional character vector of grouping variables.
#' @return A long data frame with the `by` columns, `component`, `pct`
#'   (share of total expenditure) and `mean_rs` (mean rupees per trip).
#' @export
#' @examples
#' \dontrun{
#' spend <- dtes_read("spending")
#' dtes_spend_shares(spend, by = "sector")
#' }
dtes_spend_shares <- function(spending, by = NULL) {
  components <- c(
    package = "package_rs", accommodation = "acc_total", food = "food_total",
    transport = "tr_total", shopping = "shop_total",
    recreation_and_health = "rec_health_total", recreation = "rec_total",
    health = "health_total", others = "other_rs"
  )
  # only sameday reports recreation and health separately
  if ("rec_health_total" %in% names(spending)) {
    components <- components[setdiff(names(components), c("recreation", "health"))]
  } else {
    components <- components[names(components) != "recreation_and_health"]
  }
  .check_cols(spending, c(components, "total_rs", "weight", by))

  d <- spending[stats::complete.cases(spending[by]), , drop = FALSE]
  w <- d$weight
  sums <- c(list(total = d$total_rs * w, w = w),
            lapply(stats::setNames(components, names(components)), function(v) d[[v]] * w))
  agg <- .group_sum(d, by, sums)
  out <- do.call(rbind, lapply(names(components), function(k) {
    data.frame(agg[by], component = k, pct = 100 * agg[[k]] / agg$total,
               mean_rs = agg[[k]] / agg$w, check.names = FALSE)
  }))
  .finish(out, by, "pct")
}

#' State-to-state travel flows
#'
#' Cross-tabulates overnight visitor-trips by home state and destination
#' state. Trips to a port of departure for an international journey are
#' excluded.
#'
#' @param trips A `trips` or `trips_30d` table from [dtes_read()].
#' @param by Optional character vector of grouping variables, such as
#'   `"leading_purpose"`.
#' @return A data frame with `origin`, `destination`, the `by` columns,
#'   `pct_of_origin` (share of the origin state's visitor-trips going to
#'   this destination), `pct_of_destination` (share of the destination's
#'   visitors coming from this origin) and `n`.
#' @export
#' @examples
#' \dontrun{
#' flows <- dtes_flows(dtes_read("trips"))
#' subset(flows, origin == "Bihar")
#' }
dtes_flows <- function(trips, by = NULL) {
  .check_cols(trips, c("state", "dest_state", "main_destination", "weight", by))
  port <- "final port of departure in Indian Territory for International trip"
  d <- trips[!trips$main_destination %in% port, , drop = FALSE]
  d$origin <- d$state
  d$destination <- d$dest_state
  d <- d[stats::complete.cases(d[c("origin", "destination", by)]), , drop = FALSE]

  out <- .group_sum(d, c("origin", "destination", by), list(w = d$weight, n = 1L))
  out$pct_of_origin <- 100 * out$w / stats::ave(out$w, .group_id(out[c("origin", by)]), FUN = sum)
  out$pct_of_destination <- 100 * out$w / stats::ave(out$w, .group_id(out[c("destination", by)]), FUN = sum)
  .finish(out[c("origin", "destination", by, "pct_of_origin", "pct_of_destination", "n")],
          c("origin", by), "pct_of_origin")
}

.group_sum <- function(data, groups, values) {
  values <- lapply(values, function(v) if (length(v) == 1L) rep(v, nrow(data)) else v)
  if (!length(groups)) return(as.data.frame(lapply(values, sum)))
  key <- .group_id(data[groups])
  sums <- rowsum(as.data.frame(values), key, reorder = TRUE)
  first <- data[match(rownames(sums), key), groups, drop = FALSE]
  out <- cbind(first, sums)
  rownames(out) <- NULL
  out
}

# integer codes, so labels containing separators can't merge groups
.group_id <- function(df) {
  do.call(paste, c(lapply(df, function(v) match(v, unique(v))), sep = "_"))
}

.finish <- function(out, by, value) {
  ord <- if (length(by)) do.call(order, c(unname(as.list(out[by])), list(-out[[value]]))) else order(-out[[value]])
  out <- out[ord, , drop = FALSE]
  rownames(out) <- NULL
  out
}

.check_cols <- function(data, cols) {
  missing <- setdiff(cols, names(data))
  if (length(missing)) {
    stop("Column(s) not found: ", paste(missing, collapse = ", "), call. = FALSE)
  }
}
