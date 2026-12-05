library(package = "dplyr")
library(package = "ggplot2")
library(package = "here")
library(package = "scales")
library(package = "ggrepel")

jobs <- readRDS(
  file = here(
    "pages",
    "project",
    "data",
    "cleaned",
    "fred_jobs_cleaned.Rds"
  )
)

decade_changes <- readRDS(
  file = here(
    "pages",
    "project",
    "data",
    "cleaned",
    "fred_jobs_decade_changes.Rds"
  )
)

figs_dir <- here(
  "pages",
  "project",
  "figs"
)

dir.create(
  path = figs_dir,
  recursive = TRUE,
  showWarnings = FALSE
)

jobs_share_plot <- ggplot(
  data = jobs,
  mapping = aes(
    x = date,
    y = share,
    fill = sector
  )
) +
  geom_area(
    color = "white",
    linewidth = 0.15
  ) +
  scale_x_date(
    expand = expansion(
      mult = c(0, 0)
    )
  ) +
  scale_y_continuous(
    labels = label_percent(),
    expand = expansion(
      mult = c(0, 0)
    )
  ) +
  scale_fill_brewer(
    palette = "Paired"
  ) +
  labs(
    title = "U.S. Nonfarm Payroll Employment Shares by Sector",
    subtitle = "Monthly, seasonally adjusted, 1980 to latest available month",
    x = NULL,
    y = "Share of Total Nonfarm Payrolls",
    fill = "Sector",
    caption = "Source: U.S. Bureau of Labor Statistics via FRED"
  ) +
  theme_minimal(
    base_size = 11
  ) +
  theme(
    plot.subtitle = element_text(margin = margin(b = 8)),
    plot.title = element_text(face = "bold"),
    axis.title = element_text(face = "bold"),
    legend.title = element_text(face = "bold"),
    strip.text = element_text(face = "bold"),
    legend.position = "right"
  )

ggsave(
  filename = here(
    "pages",
    "project",
    "figs",
    "jobs_share_area.png"
  ),
  plot = jobs_share_plot,
  width = 10,
  height = 6,
  dpi = 300,
  bg = "white"
)

decade_bars_data <- decade_changes |>
  mutate(
    direction = if_else(
      condition = job_change >= 0,
      true = "Gain",
      false = "Loss"
    ),
    sector = reorder(
      x = sector,
      X = job_change,
      FUN = sum
    )
  )

jobs_decade_plot <- ggplot(
  data = decade_bars_data,
  mapping = aes(
    x = job_change,
    y = sector,
    fill = direction
  )
) +
  geom_col() +
  geom_vline(
    xintercept = 0,
    color = "grey30",
    linewidth = 0.4
  ) +
  facet_wrap(
    facets = vars(period),
    ncol = 3
  ) +
  scale_x_continuous(
    labels = label_number(
      scale = 1e-3,
      suffix = "M"
    )
  ) +
  scale_fill_manual(
    values = c(
      "Gain" = "#2b83ba",
      "Loss" = "#d7191c"
    )
  ) +
  labs(
    title = "U.S. Payroll Job Gains and Losses by Sector and Decade",
    subtitle = "Change in seasonally adjusted employment between January benchmarks (2020s partial)",
    x = "Job Change (Millions)",
    y = NULL,
    fill = NULL,
    caption = "Source: U.S. Bureau of Labor Statistics via FRED"
  ) +
  theme_minimal(
    base_size = 11
  ) +
  theme(
    plot.subtitle = element_text(margin = margin(b = 8)),
    plot.title = element_text(face = "bold"),
    axis.title = element_text(face = "bold"),
    legend.title = element_text(face = "bold"),
    strip.text = element_text(face = "bold"),
    legend.position = "top",
    panel.grid.minor = element_blank()
  )

ggsave(
  filename = here(
    "pages",
    "project",
    "figs",
    "jobs_decade_bars.png"
  ),
  plot = jobs_decade_plot,
  width = 12,
  height = 7,
  dpi = 300,
  bg = "white"
)


heatmap_data <- decade_changes |>
  mutate(
    share_change_pp = share_change * 100,
    sector = reorder(
      x = sector,
      X = share_change_pp,
      FUN = sum
    )
  )

jobs_share_heatmap <- ggplot(
  data = heatmap_data,
  mapping = aes(
    x = period,
    y = sector,
    fill = share_change_pp
  )
) +
  geom_tile(
    color = "white",
    linewidth = 0.4
  ) +
  geom_text(
    mapping = aes(
      label = sprintf(
        fmt = "%+.1f",
        share_change_pp
      )
    ),
    size = 3.2,
    color = "grey15"
  ) +
  scale_fill_gradient2(
    low = "#d7191c",
    mid = "white",
    high = "#2b83ba",
    midpoint = 0,
    name = "Percentage\nPoints"
  ) +
  labs(
    title = "U.S. Payroll Employment Share Changes by Sector and Decade",
    subtitle = "Change in share of total nonfarm payrolls (percentage points, 2020s partial)",
    x = NULL,
    y = NULL,
    caption = "Source: U.S. Bureau of Labor Statistics via FRED"
  ) +
  theme_minimal(
    base_size = 11
  ) +
  theme(
    plot.subtitle = element_text(margin = margin(b = 8)),
    plot.title = element_text(face = "bold"),
    axis.title = element_text(face = "bold"),
    legend.title = element_text(face = "bold"),
    strip.text = element_text(face = "bold"),
    panel.grid = element_blank(),
    legend.position = "right"
  )

ggsave(
  filename = file.path(
    figs_dir,
    "jobs_share_heatmap.png"
  ),
  plot = jobs_share_heatmap,
  width = 10,
  height = 6.5,
  dpi = 300,
  bg = "white"
)

key_sectors <- c(
  "Private Education and Health Services",
  "Professional and Business Services",
  "Manufacturing",
  "Trade, Transportation, and Utilities"
)

sector_lines_data <- jobs |>
  filter(
    sector %in% key_sectors
  )

jobs_sector_lines <- ggplot(
  data = sector_lines_data,
  mapping = aes(
    x = date,
    y = jobs,
    color = sector
  )
) +
  geom_line(
    linewidth = 0.9
  ) +
  scale_x_date(
    expand = expansion(
      mult = c(0.01, 0.02)
    )
  ) +
  scale_y_continuous(
    labels = label_number(
      scale = 1e-3,
      suffix = "M"
    )
  ) +
  scale_color_brewer(
    palette = "Dark2"
  ) +
  labs(
    title = "U.S. Payroll Employment in Four Major Sectors Since 1980",
    subtitle = "Monthly, seasonally adjusted employment levels (millions)",
    x = NULL,
    y = "Payroll Jobs (Millions)",
    color = "Sector",
    caption = "Source: U.S. Bureau of Labor Statistics via FRED"
  ) +
  theme_minimal(
    base_size = 11
  ) +
  theme(
    plot.subtitle = element_text(margin = margin(b = 8)),
    plot.title = element_text(face = "bold"),
    axis.title = element_text(face = "bold"),
    legend.title = element_text(face = "bold"),
    strip.text = element_text(face = "bold"),
    legend.position = "bottom",
    panel.grid.minor = element_blank()
  ) +
  guides(
    color = guide_legend(
      nrow = 2
    )
  )

ggsave(
  filename = file.path(
    figs_dir,
    "jobs_sector_lines.png"
  ),
  plot = jobs_sector_lines,
  width = 10,
  height = 6,
  dpi = 300,
  bg = "white"
)


latest_date <- max(
  jobs$date,
  na.rm = TRUE
)

snapshot_dates <- c(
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

snapshot_data <- jobs |>
  filter(
    date %in% snapshot_dates
  ) |>
  arrange(
    date
  ) |>
  mutate(
    snapshot_label = format(
      x = date,
      format = "%b %Y"
    ),
    snapshot_label = factor(
      x = snapshot_label,
      levels = unique(
        x = snapshot_label
      )
    )
  )

jobs_mix_snapshots <- ggplot(
  data = snapshot_data,
  mapping = aes(
    x = snapshot_label,
    y = share,
    fill = sector
  )
) +
  geom_col(
    position = "fill",
    color = "white",
    linewidth = 0.25,
    width = 0.7
  ) +
  scale_y_continuous(
    labels = label_percent(),
    expand = expansion(
      mult = c(0, 0)
    )
  ) +
  scale_fill_brewer(
    palette = "Paired"
  ) +
  labs(
    title = "U.S. Nonfarm Payroll Employment Mix Across Benchmark Dates",
    subtitle = "Sector shares of total seasonally adjusted payrolls, Jan 1980 to latest month",
    x = NULL,
    y = "Share of Total Nonfarm Payrolls",
    fill = "Sector",
    caption = "Source: U.S. Bureau of Labor Statistics via FRED"
  ) +
  theme_minimal(
    base_size = 11
  ) +
  theme(
    plot.subtitle = element_text(margin = margin(b = 8)),
    plot.title = element_text(face = "bold"),
    axis.title = element_text(face = "bold"),
    legend.title = element_text(face = "bold"),
    strip.text = element_text(face = "bold"),
    legend.position = "right",
    panel.grid.major.x = element_blank()
  )

ggsave(
  filename = file.path(
    figs_dir,
    "jobs_mix_snapshots.png"
  ),
  plot = jobs_mix_snapshots,
  width = 10,
  height = 6,
  dpi = 300,
  bg = "white"
)

waterfall_sectors <- decade_changes |>
  filter(
    period == "2000s"
  ) |>
  arrange(
    desc(
      x = job_change
    )
  ) |>
  mutate(
    sector = as.character(
      x = sector
    ),
    end = cumsum(
      x = job_change
    ),
    start = lag(
      x = end,
      default = 0
    ),
    type = if_else(
      condition = job_change >= 0,
      true = "Gain",
      false = "Loss"
    )
  ) |>
  select(
    sector,
    job_change,
    start,
    end,
    type
  )

waterfall_net <- waterfall_sectors |>
  summarize(
    sector = "Net Change",
    job_change = sum(
      job_change,
      na.rm = TRUE
    ),
    start = 0,
    end = job_change,
    type = "Net"
  )

waterfall_data <- bind_rows(
  waterfall_sectors,
  waterfall_net
) |>
  mutate(
    id = row_number(),
    xmin = id - 0.38,
    xmax = id + 0.38,
    ymin = pmin(
      start,
      end
    ),
    ymax = pmax(
      start,
      end
    ),
    label_y = if_else(
      condition = job_change >= 0,
      true = ymax,
      false = ymin
    ),
    label_vjust = if_else(
      condition = job_change >= 0,
      true = -0.35,
      false = 1.35
    ),
    label_text = sprintf(
      fmt = "%+.2fM",
      job_change / 1000
    ),
    type = factor(
      x = type,
      levels = c(
        "Gain",
        "Loss",
        "Net"
      )
    )
  )

waterfall_connectors <- waterfall_data |>
  filter(
    id < n()
  ) |>
  mutate(
    x_start = xmax,
    x_end = id + 1 - 0.38
  )

waterfall_labels <- recode_values(
  x = waterfall_data$sector,
  "Mining and Logging" ~ "Mining",
  "Construction" ~ "Construction",
  "Manufacturing" ~ "Manufacturing",
  "Trade, Transportation, and Utilities" ~ "Trade & Transp.",
  "Information" ~ "Information",
  "Financial Activities" ~ "Financial",
  "Professional and Business Services" ~ "Prof. & Bus.",
  "Private Education and Health Services" ~ "Ed. & Health",
  "Leisure and Hospitality" ~ "Leisure & Hosp.",
  "Other Services" ~ "Other Services",
  "Government" ~ "Government",
  "Net Change" ~ "Net Change",
  default = waterfall_data$sector
)

jobs_2000s_waterfall <- ggplot(
  data = waterfall_data
) +
  geom_hline(
    yintercept = 0,
    color = "grey30",
    linewidth = 0.4
  ) +
  geom_segment(
    data = waterfall_connectors,
    mapping = aes(
      x = x_start,
      xend = x_end,
      y = end,
      yend = end
    ),
    color = "grey60",
    linetype = "dashed",
    linewidth = 0.35
  ) +
  geom_rect(
    mapping = aes(
      xmin = xmin,
      xmax = xmax,
      ymin = ymin,
      ymax = ymax,
      fill = type
    )
  ) +
  geom_text(
    mapping = aes(
      x = id,
      y = label_y,
      label = label_text,
      vjust = label_vjust
    ),
    size = 3,
    color = "grey20"
  ) +
  scale_x_continuous(
    breaks = waterfall_data$id,
    labels = waterfall_labels,
    expand = expansion(
      mult = c(0.03, 0.03)
    )
  ) +
  scale_y_continuous(
    labels = label_number(
      scale = 1e-3,
      suffix = "M"
    ),
    expand = expansion(
      mult = c(0.15, 0.15)
    )
  ) +
  scale_fill_manual(
    values = c(
      "Gain" = "#2b83ba",
      "Loss" = "#d7191c",
      "Net" = "#4d4d4d"
    )
  ) +
  coord_cartesian(
    clip = "off"
  ) +
  labs(
    title = "How Sector Gains and Losses Summed to 2000s Net Job Change",
    subtitle = "Seasonally adjusted U.S. nonfarm payroll change, Jan 2000 to Jan 2010 (millions)",
    x = NULL,
    y = "Payroll Job Change (Millions)",
    fill = NULL,
    caption = "Source: U.S. Bureau of Labor Statistics via FRED"
  ) +
  theme_minimal(
    base_size = 11
  ) +
  theme(
    plot.subtitle = element_text(margin = margin(b = 8)),
    plot.title = element_text(face = "bold"),
    axis.title = element_text(face = "bold"),
    legend.title = element_text(face = "bold"),
    strip.text = element_text(face = "bold"),
    legend.position = "top",
    panel.grid.major.x = element_blank(),
    panel.grid.minor = element_blank(),
    axis.text.x = element_text(
      angle = 30,
      hjust = 1
    ),
    plot.margin = margin(
      t = 10,
      r = 15,
      b = 15,
      l = 10
    )
  )

ggsave(
  filename = file.path(
    figs_dir,
    "jobs_2000s_waterfall.png"
  ),
  plot = jobs_2000s_waterfall,
  width = 11,
  height = 6.5,
  dpi = 300,
  bg = "white"
)

start_date_1980 <- as.Date(
  x = "1980-01-01"
)

latest_date <- max(
  jobs$date,
  na.rm = TRUE
)

latest_label <- format(
  x = latest_date,
  format = "%b %Y"
)

start_latest_wide <- jobs |>
  filter(
    date %in% c(
      start_date_1980,
      latest_date
    )
  ) |>
  summarize(
    share_1980 = share[date == start_date_1980][1],
    share_latest = share[date == latest_date][1],
    jobs_1980 = jobs[date == start_date_1980][1],
    jobs_latest = jobs[date == latest_date][1],
    job_change = jobs_latest - jobs_1980,
    .by = c(series_id, sector)
  ) |>
  mutate(
    sector = reorder(
      x = sector,
      X = share_latest
    )
  )

dumbbell_points <- jobs |>
  filter(
    date %in% c(
      start_date_1980,
      latest_date
    )
  ) |>
  mutate(
    date_label = if_else(
      condition = date == start_date_1980,
      true = "Jan 1980",
      false = latest_label
    ),
    date_label = factor(
      x = date_label,
      levels = c(
        "Jan 1980",
        latest_label
      )
    ),
    sector = factor(
      x = sector,
      levels = levels(
        x = start_latest_wide$sector
      )
    )
  )

jobs_share_dumbbell <- ggplot() +
  geom_segment(
    data = start_latest_wide,
    mapping = aes(
      x = share_1980,
      xend = share_latest,
      y = sector,
      yend = sector
    ),
    color = "grey70",
    linewidth = 1.2
  ) +
  geom_point(
    data = dumbbell_points,
    mapping = aes(
      x = share,
      y = sector,
      color = date_label
    ),
    size = 3.5
  ) +
  scale_x_continuous(
    labels = label_percent(
      accuracy = 1
    ),
    expand = expansion(
      mult = c(0.02, 0.06)
    )
  ) +
  scale_color_manual(
    values = setNames(
      object = c(
        "#8c8c8c",
        "#2b83ba"
      ),
      nm = c(
        "Jan 1980",
        latest_label
      )
    )
  ) +
  labs(
    title = "Shift in U.S. Nonfarm Payroll Shares by Sector",
    subtitle = paste(
      "Comparing Jan 1980 and",
      latest_label,
      "(seasonally adjusted)"
    ),
    x = "Share of Total Nonfarm Payrolls",
    y = NULL,
    color = NULL,
    caption = "Source: U.S. Bureau of Labor Statistics via FRED"
  ) +
  theme_minimal(
    base_size = 11
  ) +
  theme(
    plot.subtitle = element_text(margin = margin(b = 8)),
    plot.title = element_text(face = "bold"),
    axis.title = element_text(face = "bold"),
    legend.title = element_text(face = "bold"),
    strip.text = element_text(face = "bold"),
    legend.position = "top",
    panel.grid.minor = element_blank()
  )

ggsave(
  filename = file.path(
    figs_dir,
    "jobs_share_dumbbell.png"
  ),
  plot = jobs_share_dumbbell,
  width = 10,
  height = 6.5,
  dpi = 300,
  bg = "white"
)

scatter_data <- start_latest_wide |>
  mutate(
    label_hjust = case_when(
      share_1980 > 0.17 ~ 1,
      share_1980 < 0.04 ~ 0,
      .default = 0.5
    ),
    label_vjust = if_else(
      condition = as.character(x = sector) == "Construction",
      true = 1.6,
      false = -0.7
    )
  )

jobs_start_size_scatter <- ggplot(
  data = scatter_data,
  mapping = aes(
    x = share_1980,
    y = job_change
  )
) +
  geom_hline(
    yintercept = 0,
    color = "grey40",
    linetype = "dashed",
    linewidth = 0.4
  ) +
  geom_point(
    size = 3.2,
    color = "#2b83ba"
  ) +
  geom_text_repel(
    mapping = aes(
      label = sector
    ),
    size = 3.1,
    color = "grey20",
    box.padding = 0.45,
    point.padding = 0.3,
    segment.color = NA,
    max.overlaps = Inf,
    seed = 42
  ) +
  scale_x_continuous(
    labels = label_percent(
      accuracy = 1
    ),
    expand = expansion(
      mult = c(0.06, 0.08)
    )
  ) +
  scale_y_continuous(
    labels = label_number(
      scale = 1e-3,
      suffix = "M"
    ),
    expand = expansion(
      mult = c(0.1, 0.12)
    )
  ) +
  labs(
    title = "Initial Sector Size vs. Long-Run Payroll Job Change",
    subtitle = paste(
      "Jan 1980 share of total nonfarm payrolls vs. net job change through",
      latest_label
    ),
    x = "Jan 1980 Share of Total Nonfarm Payrolls",
    y = "Net Job Change (Millions)",
    caption = "Source: U.S. Bureau of Labor Statistics via FRED"
  ) +
  theme_minimal(
    base_size = 11
  ) +
  theme(
    plot.subtitle = element_text(margin = margin(b = 8)),
    plot.title = element_text(face = "bold"),
    axis.title = element_text(face = "bold"),
    legend.title = element_text(face = "bold"),
    strip.text = element_text(face = "bold"),
    panel.grid.minor = element_blank()
  )

ggsave(
  filename = file.path(
    figs_dir,
    "jobs_start_size_scatter.png"
  ),
  plot = jobs_start_size_scatter,
  width = 10.5,
  height = 6.5,
  dpi = 300,
  bg = "white"
)

rank_data <- decade_changes |>
  mutate(
    rank = min_rank(
      x = desc(
        x = job_change
      )
    ),
    .by = period
  ) |>
  filter(
    any(
      rank <= 3
    ),
    .by = sector
  )

jobs_growth_ranks <- ggplot(
  data = rank_data,
  mapping = aes(
    x = period,
    y = rank,
    group = sector,
    color = sector
  )
) +
  geom_line(
    linewidth = 1.2
  ) +
  geom_point(
    size = 6
  ) +
  geom_text(
    mapping = aes(
      label = rank
    ),
    color = "white",
    size = 3,
    fontface = "bold"
  ) +
  scale_y_reverse(
    breaks = seq(
      from = 1,
      to = max(
        rank_data$rank,
        na.rm = TRUE
      ),
      by = 1
    )
  ) +
  scale_color_brewer(
    palette = "Dark2"
  ) +
  labs(
    title = "Sector Rankings by Payroll Job Change Across Decades",
    subtitle = "Sectors that ranked in the top three for job growth in any period (1 = highest)",
    x = NULL,
    y = "Rank",
    color = "Sector",
    caption = "Source: U.S. Bureau of Labor Statistics via FRED"
  ) +
  theme_minimal(
    base_size = 11
  ) +
  theme(
    plot.subtitle = element_text(margin = margin(b = 8)),
    plot.title = element_text(face = "bold"),
    axis.title = element_text(face = "bold"),
    legend.title = element_text(face = "bold"),
    strip.text = element_text(face = "bold"),
    legend.position = "bottom",
    panel.grid.minor = element_blank()
  ) +
  guides(
    color = guide_legend(
      nrow = 3
    )
  )

ggsave(
  filename = file.path(
    figs_dir,
    "jobs_growth_ranks.png"
  ),
  plot = jobs_growth_ranks,
  width = 10.5,
  height = 6.5,
  dpi = 300,
  bg = "white"
)

annual_heatmap_sectors <- c(
  "Private Education and Health Services",
  "Professional and Business Services",
  "Manufacturing",
  "Trade, Transportation, and Utilities"
)

annual_changes <- jobs |>
  filter(
    sector %in% annual_heatmap_sectors,
    format(
      x = date,
      format = "%m"
    ) == "01"
  ) |>
  arrange(
    sector,
    date
  ) |>
  mutate(
    year = as.integer(
      x = format(
        x = date,
        format = "%Y"
      )
    ),
    annual_change = jobs - lag(
      x = jobs
    ),
    .by = sector
  ) |>
  filter(
    !is.na(
      x = annual_change
    )
  ) |>
  mutate(
    sector = factor(
      x = sector,
      levels = rev(
        x = annual_heatmap_sectors
      )
    )
  )

jobs_annual_changes <- ggplot(
  data = annual_changes,
  mapping = aes(
    x = year,
    y = sector,
    fill = annual_change
  )
) +
  geom_tile(
    color = "white",
    linewidth = 0.25
  ) +
  scale_x_continuous(
    breaks = seq(
      from = 1985,
      to = max(
        annual_changes$year,
        na.rm = TRUE
      ),
      by = 5
    ),
    expand = expansion(
      mult = c(0.01, 0.01)
    )
  ) +
  scale_fill_gradient2(
    low = "#d7191c",
    mid = "white",
    high = "#2b83ba",
    midpoint = 0,
    labels = label_number(
      scale = 1e-3,
      suffix = "M"
    ),
    name = "Job Change"
  ) +
  labs(
    title = "Annual January-to-January Payroll Job Changes in Major Sectors",
    subtitle = "Seasonally adjusted change from prior January (millions)",
    x = "Year (Ending January)",
    y = NULL,
    caption = "Source: U.S. Bureau of Labor Statistics via FRED"
  ) +
  theme_minimal(
    base_size = 11
  ) +
  theme(
    plot.subtitle = element_text(margin = margin(b = 8)),
    plot.title = element_text(face = "bold"),
    axis.title = element_text(face = "bold"),
    legend.title = element_text(face = "bold"),
    strip.text = element_text(face = "bold"),
    panel.grid = element_blank(),
    legend.position = "right"
  )

ggsave(
  filename = file.path(
    figs_dir,
    "jobs_annual_changes.png"
  ),
  plot = jobs_annual_changes,
  width = 11.5,
  height = 5,
  dpi = 300,
  bg = "white"
)
