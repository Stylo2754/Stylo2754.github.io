library(package = "dplyr")
library(package = "here")

jobs <- readRDS(
  file = here(
    "pages",
    "project",
    "data",
    "cleaned",
    "fred_jobs_cleaned.Rds"
  )
)

latest_date <- max(
  jobs$date,
  na.rm = TRUE
)

benchmark_dates <- c(
  as.Date(
    x = "1980-01-01"
  ),
  as.Date(
    x = "1990-01-01"
  ),
  as.Date(
    x = "2000-01-01"
  ),
  as.Date(
    x = "2010-01-01"
  ),
  as.Date(
    x = "2020-01-01"
  ),
  latest_date
)

decade_changes <- jobs |>
  filter(
    date %in% benchmark_dates
  ) |>
  arrange(
    series_id,
    date
  ) |>
  mutate(
    start_date = lag(
      x = date
    ),
    end_date = date,
    start_jobs = lag(
      x = jobs
    ),
    end_jobs = jobs,
    job_change = jobs - lag(
      x = jobs
    ),
    start_total = lag(
      x = total
    ),
    end_total = total,
    total_change = total - lag(
      x = total
    ),
    start_share = lag(
      x = share
    ),
    end_share = share,
    share_change = share - lag(
      x = share
    ),
    .by = c(series_id, sector)
  ) |>
  filter(
    !is.na(
      x = start_date
    )
  ) |>
  mutate(
    period = case_when(
      start_date == as.Date(x = "1980-01-01") ~ "1980s",
      start_date == as.Date(x = "1990-01-01") ~ "1990s",
      start_date == as.Date(x = "2000-01-01") ~ "2000s",
      start_date == as.Date(x = "2010-01-01") ~ "2010s",
      start_date == as.Date(x = "2020-01-01") ~ "2020s (partial)",
      .default = NA_character_
    ),
    period = factor(
      x = period,
      levels = c(
        "1980s",
        "1990s",
        "2000s",
        "2010s",
        "2020s (partial)"
      )
    )
  ) |>
  select(
    period,
    start_date,
    end_date,
    series_id,
    sector,
    start_jobs,
    end_jobs,
    job_change,
    start_total,
    end_total,
    total_change,
    start_share,
    end_share,
    share_change
  )

out_path <- here(
  "pages",
  "project",
  "data",
  "cleaned",
  "fred_jobs_decade_changes.Rds"
)

dir.create(
  path = dirname(
    path = out_path
  ),
  recursive = TRUE,
  showWarnings = FALSE
)

saveRDS(
  object = decade_changes,
  file = out_path
)

decade_changes |>
  summarize(
    sector_change_sum = sum(
      job_change,
      na.rm = TRUE
    ),
    total_change = first(
      x = total_change
    ),
    diff = sector_change_sum - total_change,
    .by = c(period, start_date, end_date)
  ) |>
  print()
