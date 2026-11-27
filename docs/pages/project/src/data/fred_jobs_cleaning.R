library(package = "dplyr")
library(package = "here")

fred_jobs_raw <- readRDS(
  file = here(
    "pages",
    "project",
    "data",
    "fred_jobs_raw.Rds"
  )
)

payems_monthly <- fred_jobs_raw |>
  filter(
    series_id == "PAYEMS"
  ) |>
  select(
    date,
    total = value
  )

fred_jobs_cleaned <- fred_jobs_raw |>
  filter(
    series_id != "PAYEMS"
  ) |>
  select(
    date,
    series_id,
    sector,
    jobs = value
  ) |>
  left_join(
    y = payems_monthly,
    by = "date"
  ) |>
  mutate(
    share = jobs / total
  )

out_path <- here(
  "pages",
  "project",
  "data",
  "cleaned",
  "fred_jobs_cleaned.Rds"
)

dir.create(
  path = dirname(
    path = out_path
  ),
  recursive = TRUE,
  showWarnings = FALSE
)

saveRDS(
  object = fred_jobs_cleaned,
  file = out_path
)

fred_jobs_cleaned |>
  summarize(
    across(
      .cols = everything(),
      .fns = \(x) {
        sum(
          is.na(
            x = x
          )
        )
      }
    )
  ) |>
  print()

fred_jobs_cleaned |>
  summarize(
    share_sum = sum(
      share,
      na.rm = TRUE
    ),
    .by = date
  ) |>
  summarize(
    n_months = n(),
    max_abs_diff = max(
      abs(
        x = share_sum - 1
      ),
      na.rm = TRUE
    )
  ) |>
  print()
