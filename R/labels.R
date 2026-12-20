.short <- c(
  "transport equipment,rental(hired transport): motorised" = "hired vehicle",
  "transport equipment,rental(hired transport): non-motorised" = "hired, non-motorised",
  "own transport: motorised" = "own vehicle",
  "own transport: non-motorised" = "own, non-motorised",
  "train(railways)" = "train",
  "holidaying,leisure and recreation" = "holiday and leisure",
  "social(including visiting friends and relatives,attending marriages, etc.)" = "social",
  "pilgrimage and religious activities" = "pilgrimage",
  "health and medical" = "health",
  "education and training" = "education",
  "destination within the district" = "within district",
  "destination outside the district but within the state" = "other district, same state",
  "destination outside the state but within the country" = "other state",
  "final port of departure in Indian Territory for International trip" = "port for international trip",
  "Dadra & Nagar Haveli and Daman & Diu" = "DNH & DD",
  "scheduled tribe(st)" = "ST",
  "scheduled caste(sc)" = "SC",
  "other backward class(obc)" = "OBC"
)

#' Shorten long NSO labels for charts
#'
#' Replaces the long NSO wording of travel modes, purposes, destinations,
#' social groups and one state name with short labels such as `"hired
#' vehicle"`, `"social"` or `"other state"`. Other values are left as they
#' are. Factor level order is kept.
#'
#' @param x A factor or character vector, or a data frame (every factor and
#'   character column is shortened).
#' @return `x` with shortened labels.
#' @export
#' @examples
#' short_labels(c("train(railways)", "bus", "health and medical"))
short_labels <- function(x) {
  if (is.data.frame(x)) {
    x[] <- lapply(x, function(v) if (is.factor(v) || is.character(v)) short_labels(v) else v)
    return(x)
  }
  swap <- function(v) ifelse(v %in% names(.short), .short[v], v)
  if (is.factor(x)) {
    levels(x) <- unname(swap(levels(x)))
    return(x)
  }
  unname(swap(x))
}
