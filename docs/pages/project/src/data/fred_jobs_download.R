library(package = "dplyr")
library(package = "fredr")
library(package = "here")
library(package = "purrr")
library(package = "tibble")

if (!nzchar(
  x = Sys.getenv(
    x = "FRED_API_KEY"
  )
)) {
  stop(
    "FRED_API_KEY environment variable is not set.",
    call. = FALSE
  )
}

fredr_set_key(
  key = Sys.getenv(
    x = "FRED_API_KEY"
  )
)

series_lookup <- tribble(
  ~series_id, ~sector,
  "USMINE",   "Mining and Logging",
  "USCONS",   "Construction",
  "MANEMP",   "Manufacturing",
  "USTPU",    "Trade, Transportation, and Utilities",
  "USINFO",   "Information",
  "USFIRE",   "Financial Activities",
  "USPBS",    "Professional and Business Services",
  "USEHS",    "Private Education and Health Services",
  "USLAH",    "Leisure and Hospitality",
  "USSERV",   "Other Services",
  "USGOVT",   "Government",
  "PAYEMS",   "Total Nonfarm"
)

fred_jobs_raw <- series_lookup$series_id |>
  map(
    .f = \(id) {
      fredr(
        series_id = id,
        observation_start = as.Date(
          x = "1980-01-01"
        ),
        frequency = "m"
      )
    }
  ) |>
  list_rbind() |>
  left_join(
    y = series_lookup,
    by = "series_id"
  )

out_path <- here(
  "pages",
  "project",
  "data",
  "fred_jobs_raw.Rds"
)

dir.create(
  path = dirname(
    path = out_path
  ),
  recursive = TRUE,
  showWarnings = FALSE
)

saveRDS(
  object = fred_jobs_raw,
  file = out_path
)

sector_check <- fred_jobs_raw |>
  summarize(
    sector_sum = sum(
      value[series_id != "PAYEMS"],
      na.rm = TRUE
    ),
    payems = value[series_id == "PAYEMS"][1],
    .by = date
  ) |>
  mutate(
    diff = sector_sum - payems
  )

sector_check |>
  summarize(
    n_months = n(),
    max_abs_diff = max(
      abs(
        x = diff
      ),
      na.rm = TRUE
    )
  ) |>
  print()
