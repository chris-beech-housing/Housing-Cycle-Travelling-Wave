# Re-start R session to ensure only the necessary libraries are attached
library(tidyverse)
library(slider)
library(patchwork)

options(scipen = 100)

setwd("/Users/chrisbeech/Documents/UK housing analysis")

## Read back data

price_paid_data <-
  read_csv("Data/pp-stampduty.csv")

## Truncate for the Land Registry lag, as in Main analysis.R: drop the month
## of the last Date of Transfer, which is largely unregistered. Applied here,
## so that month doesn't enter the moving averages of the median, and to the
## credit data below, so they end in the same month as the paper's data, and
## later Bank of England months don't enter their moving averages either.
last_complete <- floor_date(max(price_paid_data$`Date of Transfer`), "month")
price_paid_data <- price_paid_data |>
  filter(`Date of Transfer` < last_complete)

## Calculate the median, number of Land Registry transactions, and moving average of the median

monthly_median <-
  price_paid_data |>
  mutate(Date = floor_date(`Date of Transfer`, "month")) |>
  group_by(Date) |>
  summarise(
    median_price = median(Price_inc_Stamp_Duty),
    `Land Registry transactions` = n()
  ) |>
  mutate(
    `12-MA median price` = slide_dbl(
      median_price,
      mean,
      .before = 5,
      .after = 6,
      .complete = FALSE # we use FALSE here to have a value up to the latest month
    ),
    `2x12-MA median price` = slide_dbl(
      `12-MA median price`,
      mean,
      .before = 1,
      .after = 0,
      .complete = FALSE # we use FALSE here to have a value up to the latest month
    )
  ) |>
  ungroup()

## Credit data

# Bank of England database series, monthly, not seasonally adjusted:
# LPMB3C2 Monthly values of total sterling approvals for house purchase to individuals (in sterling millions)
# LPMVTVU Monthly number of total sterling approvals for house purchase to individuals
# LPMB3XF Monthly value of monetary financial institutions' sterling gross approvals for house purchase to individuals (in sterling millions)
# LPMB3ZF Monthly number of monetary financial institutions' sterling gross approvals for house purchase to individuals
# LPMBV86 Monthly value of total sterling gross approvals for house purchase to individuals (in sterling millions)
# LPMBV87 Monthly number of total sterling gross approvals for house purchase to individuals
# One CSV per series in Data/BoE credit, named by its code and saved as the
# database gives it (downloaded 2026-12-06, data to October 2026). To update,
# save each code again from this address, with LPMVTVU replaced by the code:
# https://www.bankofengland.co.uk/boeapps/database/_iadb-fromshowcolumns.asp?csv.x=yes&Datefrom=01/Jan/1963&Dateto=now&SeriesCodes=LPMVTVU&CSVF=TT&UsingCodes=Y&VPD=Y&VFD=N
credit_codes <- c("LPMB3C2", "LPMVTVU", "LPMB3XF", "LPMB3ZF", "LPMBV86", "LPMBV87")

## Read one series. Each file opens with three lines of titles (SERIES,
## DESCRIPTION; the code and its description; a blank line), then DATE and a
## column named by the code, oldest month first, dated to its last day. Months
## are dated to their first day, like the Price Paid Data. select() stops with
## an error if the file holds a different series.
read_boe_credit <- function(code, dir = "Data/BoE credit") {
  read_csv(file.path(dir, str_glue("{code}.csv")), skip = 3, col_types = "cd") |>
    select(Date = DATE, all_of(code)) |>
    mutate(Date = floor_date(dmy(Date), "month"))
}

# Help to Buy data from: https://www.gov.uk/government/statistics/help-to-buy-equity-loan-scheme-data-to-31-may-2023
# Data has been compiled into a csv file for simplicity
help_to_buy <-
  read_csv("Data/Help to Buy.csv") |>
  mutate(Date = floor_date(as_date(my(Date)), "month")) |>
  rename(htb = Value) |>
  arrange(Date)

# Combine the above
credit <-
  credit_codes |>
  map(read_boe_credit) |>
  c(list(help_to_buy)) |>
  reduce(\(x, y) full_join(x, y, join_by(Date))) |>
  filter(Date < last_complete) |>
  arrange(Date)

rm(help_to_buy)

## Calculate variables of interest

credit <-
  credit |>
  mutate(across(everything(), \(x) replace_na(x, 0))) |>
  mutate(across(c(LPMB3C2, LPMB3XF, LPMBV86), \(x) x * 1000000)) |>
  mutate(
    LPMB3C2_cumulative = cumsum(LPMB3C2),
    LPMB3XF_cumulative = cumsum(LPMB3XF),
    LPMBV86_cumulative = cumsum(LPMBV86)
  ) |>
  mutate(
    LPMB3C2_LPMVTVU = (LPMB3C2 + htb) / LPMVTVU,
    LPMB3XF_LPMB3ZF = (LPMB3XF + htb) / LPMB3ZF,
    LPMBV86_LPMBV87 = (LPMBV86 + htb) / LPMBV87
  ) |>
  mutate(across(where(is.numeric), \(x) replace(x, x == 0, NA_real_))) |>
  mutate(across(everything(), \(x) replace(x, is.nan(x), NA_real_))) |>
  mutate(
    `12-MA LPMB3C2 / LPMVTVU` = slide_dbl(
      LPMB3C2_LPMVTVU,
      mean,
      .before = 5,
      .after = 6,
      .complete = FALSE # we use FALSE here to have a value up to the latest month
    ),
    `12-MA LPMB3XF / LPMB3ZF` = slide_dbl(
      LPMB3XF_LPMB3ZF,
      mean,
      .before = 5,
      .after = 6,
      .complete = FALSE # we use FALSE here to have a value up to the latest month
    ),
    `12-MA LPMBV86 / LPMBV87` = slide_dbl(
      LPMBV86_LPMBV87,
      mean,
      .before = 5,
      .after = 6,
      .complete = FALSE # we use FALSE here to have a value up to the latest month
    ),
    `2x12-MA LPMB3C2 / LPMVTVU` = slide_dbl(
      `12-MA LPMB3C2 / LPMVTVU`,
      mean,
      .before = 1,
      .after = 0,
      .complete = FALSE # we use FALSE here to have a value up to the latest month
    ),
    `2x12-MA LPMB3XF / LPMB3ZF` = slide_dbl(
      `12-MA LPMB3XF / LPMB3ZF`,
      mean,
      .before = 1,
      .after = 0,
      .complete = FALSE # we use FALSE here to have a value up to the latest month
    ),
    `2x12-MA LPMBV86 / LPMBV87` = slide_dbl(
      `12-MA LPMBV86 / LPMBV87`,
      mean,
      .before = 1,
      .after = 0,
      .complete = FALSE # we use FALSE here to have a value up to the latest month
    )
  )

## Join the credit and house price data, and calculate the median and credit growth

credit_house_prices <-
  left_join(credit, monthly_median, join_by(Date)) |>
  mutate(
    `2x12-MA median price delta from previous month` = `2x12-MA median price` -
      lag(`2x12-MA median price`),
    `2x12-MA LPMB3C2 / LPMVTVU delta from previous month` = `2x12-MA LPMB3C2 / LPMVTVU` -
      lag(`2x12-MA LPMB3C2 / LPMVTVU`),
    `2x12-MA median price delta from previous year` = `2x12-MA median price` -
      lag(`2x12-MA median price`, n = 12),
    `2x12-MA LPMB3C2 / LPMVTVU delta from previous year` = `2x12-MA LPMB3C2 / LPMVTVU` -
      lag(`2x12-MA LPMB3C2 / LPMVTVU`, n = 12)
  )

## The lead of credit over prices: the correlation of the monthly change in
## the 2x12-MA median price with the monthly change in 2x12-MA credit per
## approval k months earlier, for k = 0..max_lag. Both series use the same
## centred 2x12 average, so the smoothing doesn't shift one against the other.
## Credit is lagged on the full, unbroken monthly series; only then are the
## months dropped in which the two move together (exclude: the first and last
## month of the crash and recovery, inclusive) and those whose change rests on
## a partial average. The 2x12 average at t spans t - 6 to t + 6, so its change
## from t - 1 spans t - 7 to t + 6; .complete = FALSE leaves partial averages
## at the ends of each series' data, which are dropped. Dropping before
## lagging would pair months across the gap.
## Returns a tibble of k, r and n (the number of complete pairs). The lead is
## the k with the largest r.
credit_lead <- function(data, max_lag = 12, exclude) {
  exclude <- as_date(exclude)
  stopifnot(
    "exclude must be two dates, the first and last excluded month" = length(
      exclude
    ) ==
      2 &&
      exclude[1] <= exclude[2],
    "Date must be an unbroken monthly series" = identical(
      data$Date,
      seq(min(data$Date), by = "month", length.out = nrow(data))
    )
  )

  # TRUE where the change at t rests on two complete 2x12 averages
  complete_change <- \(raw) {
    slide_lgl(raw, \(w) !anyNA(w), .before = 7, .after = 6, .complete = TRUE) |>
      replace_na(FALSE)
  }

  d <- data |>
    transmute(
      Date,
      x = `2x12-MA LPMB3C2 / LPMVTVU delta from previous month`,
      y = `2x12-MA median price delta from previous month`,
      x_complete = complete_change(LPMB3C2_LPMVTVU),
      y_complete = complete_change(median_price)
    )

  map(0:max_lag, \(k) {
    d |>
      mutate(
        x_lagged = lag(x, k),
        x_complete = lag(x_complete, k, default = FALSE)
      ) |>
      filter(
        x_complete,
        y_complete,
        !between(Date, exclude[1], exclude[2])
      ) |>
      summarise(
        k = k,
        r = cor(x_lagged, y, use = "complete.obs"),
        n = sum(complete.cases(x_lagged, y))
      )
  }) |>
    list_rbind()
}

# The crash: the months in which the monthly change in either series is
# negative, credit from November 2007 to January 2009 and prices from
# December 2007 to February 2009. The lead (credit_vs_median_prices and
# competitive_reallocation in the paper) is the k with the largest r.
crash <- as_date(c("2007-11-01", "2009-02-01"))
credit_lead_values <- credit_lead(credit_house_prices, exclude = crash)
print(credit_lead_values, n = Inf)

# Sensitivity: the lead with each end of the excluded period moved by up to
# three months, 49 periods
credit_lead_shifts <-
  tidyr::crossing(start_shift = -3:3, end_shift = -3:3) |>
  mutate(
    lead = map2(start_shift, end_shift, \(s, e) {
      credit_house_prices |>
        credit_lead(exclude = crash %m+% months(c(s, e))) |>
        slice_max(r, n = 1)
    })
  ) |>
  unnest(lead)

credit_lead_shifts |>
  summarise(n_periods = n(), r_min = min(r), r_max = max(r), .by = k) |>
  print()

## Graphs

years_sequence <- seq(
  as_date("1995-01-01"),
  as_date("2025-01-01"),
  by = "5 years"
)

# Moving average median price and moving average total credit per approval
per_approval <-
  credit_house_prices |>
  pivot_longer(
    cols = c(
      `2x12-MA median price`,
      `2x12-MA LPMB3C2 / LPMVTVU`,
      `2x12-MA LPMB3XF / LPMB3ZF`,
      `2x12-MA LPMBV86 / LPMBV87`
    ),
    names_to = "Variable",
    values_to = "Pounds"
  ) |>
  mutate(
    Variable = factor(
      Variable,
      levels = c(
        "2x12-MA median price",
        "2x12-MA LPMB3C2 / LPMVTVU",
        "2x12-MA LPMBV86 / LPMBV87",
        "2x12-MA LPMB3XF / LPMB3ZF"
      )
    )
  ) |>
  ggplot(aes(x = Date, y = Pounds, colour = Variable)) +
  geom_path() +
  scale_x_date(breaks = years_sequence, date_labels = "%Y") +
  scale_y_continuous(labels = scales::label_comma()) +
  labs(
    # title = "Moving average median price and moving average total credit per approval",
    x = "",
    y = "Median price / total credit per approval (£)",
    colour = NULL
  ) +
  theme_minimal() +
  theme(
    panel.grid.minor.x = element_blank(),
    legend.position = "bottom",
    legend.direction = "horizontal",
    legend.box = "horizontal"
  )

# Cumulative credit
cumulative <-
  credit_house_prices |>
  ggplot(aes(x = Date, y = LPMB3C2_cumulative)) +
  geom_path() +
  scale_x_date(breaks = years_sequence, date_labels = "%Y") +
  scale_y_continuous(labels = \(x) x / 1e12) +
  labs(
    # title = "LPMB3C2 cumulative credit",
    x = "",
    y = "LPMB3C2 (£ trillions)"
  ) +
  theme_minimal() +
  theme(panel.grid.minor.x = element_blank())

# Median price versus total credit per approval
model <- lm(median_price ~ LPMB3C2_LPMVTVU, data = credit_house_prices)
r_squared <- summary(model)$r.squared

per_approval_points <-
  credit_house_prices |>
  ggplot(aes(x = LPMB3C2_LPMVTVU, y = median_price)) +
  geom_point(alpha = 0.5) +
  # geom_smooth(method = "lm", se = FALSE, colour = "blue") +
  scale_x_continuous(labels = scales::label_comma()) +
  scale_y_continuous(labels = scales::label_comma()) +
  labs(
    # title = "Median price versus total credit per approval",
    # subtitle = paste("R-squared:", round(r_squared, 3)),
    x = "LPMB3C2 / LPMVTVU",
    y = "Median Price (£)",
    colour = NULL
  ) +
  theme_minimal() +
  theme(
    legend.position = "bottom",
    legend.direction = "horizontal",
    legend.box = "horizontal"
  ) +
  guides(alpha = "none", size = "none")

per_approval_path <-
  credit_house_prices |>
  ggplot(aes(x = `2x12-MA LPMB3C2 / LPMVTVU`, y = `2x12-MA median price`)) +
  geom_path() +
  scale_x_continuous(labels = scales::label_comma()) +
  scale_y_continuous(labels = scales::label_comma()) +
  labs(
    # title = "Moving average median price versus moving average total credit per approval",
    x = "LPMB3C2 / LPMVTVU",
    y = "Median Price (£)",
    colour = NULL
  ) +
  theme_minimal() +
  theme(
    legend.position = "bottom",
    legend.direction = "horizontal",
    legend.box = "horizontal"
  )

# Median price monthly delta versus credit per transaction monthly delta
monthly_delta <-
  credit_house_prices |>
  pivot_longer(
    cols = c(
      "2x12-MA median price delta from previous month",
      "2x12-MA LPMB3C2 / LPMVTVU delta from previous month"
    ),
    names_to = "Variable",
    values_to = "Counts"
  ) |>
  mutate(
    Variable = factor(
      Variable,
      levels = c(
        "2x12-MA median price delta from previous month",
        "2x12-MA LPMB3C2 / LPMVTVU delta from previous month"
      )
    )
  ) |>
  ggplot(aes(x = Date, y = Counts, colour = Variable)) +
  geom_path() +
  scale_x_date(breaks = years_sequence, date_labels = "%Y") +
  scale_y_continuous(labels = scales::label_comma()) +
  labs(
    # title = "Median price monthly delta versus credit per transaction monthly delta",
    x = "",
    y = "Difference (£)",
    colour = NULL
  ) +
  theme_minimal() +
  theme(
    panel.grid.minor.x = element_blank(),
    legend.position = "bottom",
    legend.direction = "horizontal",
    legend.box = "horizontal"
  ) +
  guides(colour = guide_legend(nrow = 1))

# Median price yearly delta versus credit per transaction yearly delta
yearly_delta <-
  credit_house_prices |>
  pivot_longer(
    cols = c(
      "2x12-MA median price delta from previous year",
      "2x12-MA LPMB3C2 / LPMVTVU delta from previous year"
    ),
    names_to = "Variable",
    values_to = "Counts"
  ) |>
  mutate(
    Variable = factor(
      Variable,
      levels = c(
        "2x12-MA median price delta from previous year",
        "2x12-MA LPMB3C2 / LPMVTVU delta from previous year"
      )
    )
  ) |>
  ggplot(aes(x = Date, y = Counts, colour = Variable)) +
  geom_path() +
  scale_x_date(breaks = years_sequence, date_labels = "%Y") +
  scale_y_continuous(labels = scales::label_comma()) +
  labs(
    # title = "Median price yearly delta versus credit per transaction yearly delta",
    x = "",
    y = "Difference (£)",
    colour = NULL
  ) +
  theme_minimal() +
  theme(
    panel.grid.minor.x = element_blank(),
    legend.position = "bottom",
    legend.direction = "horizontal",
    legend.box = "horizontal"
  ) +
  guides(colour = guide_legend(nrow = 1))

# Land Registry transactions versus number of credit approvals
transactions <-
  credit_house_prices |>
  dplyr::select(Date, LPMVTVU, `Land Registry transactions`) |>
  mutate(Difference = `Land Registry transactions` - LPMVTVU) |>
  pivot_longer(
    cols = c(LPMVTVU, `Land Registry transactions`, Difference),
    names_to = "Variable",
    values_to = "Counts"
  ) |>
  mutate(
    Variable = factor(
      Variable,
      levels = c("Land Registry transactions", "LPMVTVU", "Difference")
    )
  ) |>
  ggplot(aes(x = Date, y = Counts, colour = Variable)) +
  geom_path() +
  scale_x_date(breaks = years_sequence, date_labels = "%Y") +
  scale_y_continuous(labels = scales::label_comma()) +
  labs(
    # title = "Land Registry transactions versus number of credit approvals",
    x = "",
    y = "Count",
    colour = NULL
  ) +
  theme_minimal() +
  theme(
    panel.grid.minor.x = element_blank(),
    legend.position = "bottom",
    legend.direction = "horizontal",
    legend.box = "horizontal"
  ) +
  guides(colour = guide_legend(nrow = 1))

## Saved figures: 2400 x 1736 px at res 192, as in Main analysis.R.
## Set graph_dir to NULL to stop saving.
graph_dir <- "Graphs/Credit"
graph_px <- c(width = 2400, height = 1736)
graph_res <- 192

## Save a ggplot/patchwork to graph_dir at graph_px, then print it
save_plot <- function(p, file) {
  # Legend entries at the 11 pt of the legend and axis titles, as in Main
  # analysis.R
  p <- p & theme(legend.text = element_text(size = rel(1)))
  if (!is.null(graph_dir)) {
    ggsave(
      file.path(graph_dir, file),
      p,
      width = graph_px[["width"]] / graph_res,
      height = graph_px[["height"]] / graph_res,
      units = "in",
      dpi = graph_res,
      bg = "white"
    )
  }
  print(p)
}

## Save plots

# per_approval / cumulative
save_plot(per_approval / cumulative, "Credit per approval.png")

# per_approval_points / per_approval_path
save_plot(per_approval_points / per_approval_path, "Credit correlations.png")

# monthly_delta / yearly_delta
save_plot(monthly_delta / yearly_delta, "Credit deltas.png")

# Land Registry transactions
save_plot(
  transactions,
  "Land Registry transactions versus number of credit approvals.png"
)
