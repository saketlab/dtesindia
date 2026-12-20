BHARATVIZ_GEO <- "https://geo.bharatviz.org/geojsons/districts"

# NSS label = bharatviz label, where they differ
.bharatviz_state <- c("Dadra & Nagar Haveli and Daman & Diu" = "DNHDD")

#' Attach map boundaries to estimates
#'
#' Joins state or district estimates to boundary polygons from
#' [bharatviz](https://bharatviz.org) (LGD boundaries served from
#' `geo.bharatviz.org`) and returns an `sf` object ready for
#' `ggplot2::geom_sf()`. Boundaries are downloaded once and cached.
#'
#' For `level = "state"`, `data` needs a `state` column holding the state
#' names produced by [dtes_read()]. For `level = "district"`, it needs
#' `state_code` and `district` (the NSS codes); names come from
#' [dtes_districts()]. NSO has not published district names for the 80th
#' round, so names are taken from the NSS 75th round (2017-18) list:
#' districts created since then cannot be mapped, and districts renamed since
#' then are matched through a checked list of one-to-one renames. Districts
#' that were split since then are not mapped. Unmatched districts are listed
#' in a message.
#'
#' @param data A data frame of estimates, for example from
#'   [dtes_estimate()].
#' @param level `"state"` or `"district"`.
#' @return An `sf` object with one row per boundary and estimate. Boundaries
#'   with no estimate are kept, with `NA` values, so the map has no holes.
#' @export
#' @examples
#' \dontrun{
#' trips <- dtes_read("trips")
#' rail <- subset(dtes_estimate(trips, "mode_major", by = "state"),
#'                mode_major == "train(railways)")
#' map <- attach_geometry(rail)
#' ggplot2::ggplot(map) + ggplot2::geom_sf(ggplot2::aes(fill = pct))
#' }
attach_geometry <- function(data, level = c("state", "district")) {
  level <- match.arg(level)
  geo <- .bharatviz_boundaries(level)

  if (level == "state") {
    .check_cols(data, "state")
    nm <- as.character(data$state)
    data$state_name <- ifelse(nm %in% names(.bharatviz_state), .bharatviz_state[nm], nm)
    .report_unmatched(unique(nm[!data$state_name %in% geo$state_name]), "state")
    geo$state_code <- NULL  # LGD codes, not NSS
    out <- merge(geo, data, by = "state_name", all.x = TRUE)
    return(out)
  }

  .check_cols(data, c("state_code", "district"))
  data$state_code <- sprintf("%02d", as.integer(as.character(data$state_code)))
  data$district <- sprintf("%02d", as.integer(as.character(data$district)))
  lookup <- dtes_districts()
  data <- merge(data, lookup, by = c("state_code", "district"), all.x = TRUE, sort = FALSE)
  states <- .state_names()
  nm <- as.character(states[data$state_code])
  data$state_name <- ifelse(nm %in% names(.bharatviz_state), .bharatviz_state[nm], nm)
  data$.key <- paste(data$state_name, .norm_name(data$lgd_name))
  geo$.key <- paste(geo$state_name, .norm_name(geo$district_name))
  unmatched <- !data$.key %in% geo$.key
  .report_unmatched(unique(ifelse(is.na(data$district_name[unmatched]),
                                  paste0(nm[unmatched], " district ", data$district[unmatched], " (no name)"),
                                  paste0(nm[unmatched], ": ", data$district_name[unmatched], " (no current boundary)"))),
                    "district")
  data[c("state_name", "district_name", "lgd_name")] <- NULL
  out <- merge(geo, data, by = ".key", all.x = TRUE)
  out$.key <- NULL
  out
}

#' NSS district codes and names
#'
#' Lists every (state, district) code that appears in DTES, with a district
#' name where one could be verified. Names come from the NSS 75th round
#' (2017-18) list of districts, and are used only when the same code appears
#' in DTES under the same NSS region. Districts created after 2017-18 have
#' `NA` as their name.
#'
#' `lgd_name` is the name of the same district in the current LGD boundaries
#' used by [attach_geometry()]: the 75th round name or a one-to-one rename
#' (for example Allahabad to Prayagraj). It is `NA` for districts that have
#' since been split.
#'
#' @return A data frame with `state_code`, `district`, `district_name` and
#'   `lgd_name`.
#' @export
#' @examples
#' head(dtes_districts())
dtes_districts <- function() {
  out <- .extdata("dtes_districts.csv")
  out[out == ""] <- NA
  out
}

.state_names <- function() {
  codes <- .extdata("dtes_codes.csv")
  codes <- codes[codes$var == "state", ]
  stats::setNames(codes$label, sprintf("%02d", as.integer(codes$code)))
}

.norm_name <- function(x) gsub("[^a-z]", "", gsub("&", "and", tolower(x)))

.report_unmatched <- function(x, what) {
  x <- x[!is.na(x)]
  if (length(x)) {
    message(sprintf("%d %s(s) without a matching boundary: %s", length(x), what,
                    paste(utils::head(sort(x), 20), collapse = "; ")),
            if (length(x) > 20) " ..." else "")
  }
}

.bharatviz_boundaries <- function(level) {
  file <- sprintf("India_LGD_%ss.geojson", level)
  dir <- tools::R_user_dir("dtesindia", "cache")
  dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  path <- file.path(dir, file)
  if (!file.exists(path)) {
    tmp <- tempfile(fileext = ".geojson")
    tryCatch(utils::download.file(file.path(BHARATVIZ_GEO, file), tmp, mode = "wb", quiet = TRUE),
             error = function(e) stop("Could not download ", file, " from geo.bharatviz.org: ",
                                      conditionMessage(e), call. = FALSE))
    file.copy(tmp, path)
  }
  sf::st_read(path, quiet = TRUE)
}
