# dtesindia

Read India's **Domestic Tourism Expenditure Survey** (DTES, NSS 80th round,
Schedule 21.1, July 2025 - June 2026) in R. dtesindia parses the
fixed-width unit-level files released by the National Statistics Office,
labels every code, and computes survey-weighted shares, averages, spending
breakdowns and state-to-state travel flows that you can map in one step.

## Installation

```r
# install.packages("remotes")
remotes::install_github("saketlab/dtesindia")
```

The data is not bundled. Download `DTES_data.zip` from the
[MoSPI microdata portal](https://microdata.gov.in/NADA/index.php/catalog/307)
and set `DTES_PATH`:

```r
Sys.setenv(DTES_PATH = "~/data/DTES_data.zip")
```

## Example

```r
library(dtesindia)

trips <- dtes_read("trips")              # overnight trips, last 365 days
dtes_estimate(trips, "mode_major")       # weighted % by main travel mode
dtes_estimate(trips, "nights", by = "leading_purpose")

dtes_spend_shares(dtes_read("spending")) # where trip money goes
dtes_flows(trips)                        # home state -> destination state

rail <- subset(dtes_estimate(trips, "mode_major", by = "state"),
               mode_major == "train(railways)")
ggplot2::ggplot(attach_geometry(rail)) + ggplot2::geom_sf(ggplot2::aes(fill = pct))
```

## Tables

| `dtes_read()` table | Contents | One row per |
|---|---|---|
| `households` | size, type, religion, social group, consumption, trip counts | household |
| `persons` | relation, gender, age, marital status | member |
| `trips` | holiday, health, shopping and pilgrimage trips, last 365 days | member per trip |
| `trips_30d` | business, social, education and other trips, last 30 days | member per trip |
| `spending`, `spending_30d` | itemised spending (Rs) for those trips | trip |
| `sameday` | same-day trips and their spending, last 30 days | trip |

## Notes on the data

- `weight` is the final weight `Multiplier / 100`, valid for estimates
  pooled over all sub-rounds.
- NSO advises using DTES for tourism indicators (shares, averages, spending
  patterns), not for counts of households, persons or trips, so
  `dtes_estimate()` returns shares and means only.
- The source data records the destination state only for trips that leave
  the home state; `dtes_read()` fills in the home state for the rest.
- NSO has not published district names for the 80th round. District codes
  are named from the NSS 75th round (2017-18) list where the code and NSS
  region still match (667 of 765), and linked to current boundaries through
  checked one-to-one renames (664). See `dtes_districts()`.
- Boundaries come from [bharatviz](https://bharatviz.org).
