# Builds dtes_districts.csv, with names from the NSS 75th round (2017-18); no 80th round list is published.
# Source: https://www.mospi.gov.in/sites/default/files/NSS75252E/Appendix-II.pdf
# A name is used only if its code has the same NSS region in DTES.
# Keep split districts out of lgd_aliases.csv: one-to-one renames only.
# Usage: Rscript data-raw/build_districts.R <Appendix-II.pdf> <sch211l01.TXT>

args <- commandArgs(trailingOnly = TRUE)
txt <- system2("pdftotext", c("-layout", shQuote(args[[1]]), "-"), stdout = TRUE)

region <- NA_character_
rows <- list()
for (line in txt) {
  r <- regmatches(line, regexec("^\\s*(?:\\d+\\.)?\\s+(?:[A-Za-z&. ]+?)?\\s*(\\d{3})\\s{2,}", line, perl = TRUE))[[1]]
  if (length(r) && as.integer(r[2]) >= 11) region <- r[2]
  d <- regmatches(line, regexec("\\s(\\d+)\\.\\s+(.+?)\\s+\\((\\d{2})\\)\\s*$", line, perl = TRUE))[[1]]
  if (length(d)) rows[[length(rows) + 1]] <- data.frame(
    state_code = substr(region, 1, 2), region75 = region, district = d[4], name = trimws(d[3]))
}
nss75 <- do.call(rbind, rows)
stopifnot("expected 672 districts in the NSS 75 list" = nrow(nss75) == 672,
          !anyDuplicated(nss75[c("state_code", "district")]))

x <- readLines(args[[2]])
seen <- unique(data.frame(state_code = substr(x, 13, 14), region = substr(x, 15, 17),
                          district = substr(x, 18, 19)))
out <- merge(seen, nss75, by = c("state_code", "district"), all.x = TRUE)
ok <- stats::ave(!is.na(out$region75) & out$region == out$region75,
                 out$state_code, out$district, FUN = any)
out$district_name <- ifelse(ok, out$name, NA_character_)
out <- unique(out[c("state_code", "district", "district_name")])

alias <- utils::read.csv("data-raw/lgd_aliases.csv", colClasses = "character")
stopifnot("alias source names must exist in the NSS 75 list" =
            all(paste(alias$state_code, alias$district_name) %in% paste(out$state_code, out$district_name)))
hit <- match(paste(out$state_code, out$district_name), paste(alias$state_code, alias$district_name))
out$lgd_name <- ifelse(is.na(hit), out$district_name, alias$lgd_name[hit])

geo <- sf::st_drop_geometry(sf::read_sf("https://geo.bharatviz.org/geojsons/districts/India_LGD_districts.geojson"))
codes <- utils::read.csv("inst/extdata/dtes_codes.csv")
codes <- codes[codes$var == "state", ]
st <- codes$label[match(as.integer(out$state_code), codes$code)]
st[st == "Dadra & Nagar Haveli and Daman & Diu"] <- "DNHDD"
norm <- function(x) gsub("[^a-z]", "", gsub("&", "and", tolower(x)))
found <- paste(st, norm(out$lgd_name)) %in% paste(geo$state_name, norm(geo$district_name))
stopifnot("every alias target must exist in the bharatviz boundaries" = all(found[!is.na(hit)]))
out$lgd_name[!found] <- NA
stopifnot(!anyDuplicated(out[c("state_code", "district")]))
out <- out[order(out$state_code, out$district), ]
write.csv(out, "inst/extdata/dtes_districts.csv", row.names = FALSE)
message(nrow(out), " districts; ", sum(!is.na(out$district_name)), " named from the NSS 75 list; ",
        sum(!is.na(out$lgd_name)), " matched to bharatviz boundaries.")
