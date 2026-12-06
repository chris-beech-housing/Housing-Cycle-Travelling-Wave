# Re-start R session to ensure only the necessary libraries are attached
library(tidyverse)
library(jsonlite)

options(scipen = 100)

setwd("/Users/chrisbeech/Documents/UK housing analysis")

## Import and convert data
price_paid_data <-
  read_csv("Data/pp-subset.csv") # or pp-psqm, or pp-repeat

# Convert JSON arrays to lists and precompute what each regime needs
convert_json_columns <- function(df, regime_prefix) {
  df |>
    mutate(
      thresholds = map(thresholds, fromJSON),
      tax_rates = map(tax_rates, fromJSON),
      regime_id = paste0(regime_prefix, row_number()),
      # Slab system (whole price taxed at one rate) before 4 Dec 2014
      slab = start_date < as_date("2014-12-04"),
      # Cumulative stamp duty due at each threshold under the brackets system
      cum_tax = map2(
        thresholds,
        tax_rates,
        \(t, r) cumsum(c(0, diff(t) * head(r, -1) / 100))
      )
    )
}

England_Wales_Stamp_Duty <-
  read_csv("Data/England and Wales Stamp Duty.csv") |>
  convert_json_columns("EW")

Wales_only_Stamp_Duty <-
  read_csv("Data/Wales Stamp Duty.csv") |>
  convert_json_columns("W")

## Create country subsets

# Filter for England and Wales data
eng_wales_data <-
  price_paid_data |>
  filter(
    (Country %in% c("E", "W") & `Date of Transfer` < "2018-04-01") |
      (Country == "E" & `Date of Transfer` >= "2018-04-01")
  )

# Filter for Wales data
wales_data <-
  price_paid_data |>
  filter(Country == "W" & `Date of Transfer` >= "2018-04-01")

## Add the Stamp Duty thresholds and rates

# Join helper
join_stamp_duty <- function(data, stamp_duty_df) {
  left_join(
    data,
    stamp_duty_df,
    by = join_by(between(`Date of Transfer`, start_date, end_date))
  ) |>
    select(-start_date, -end_date)
}

# Apply joins
eng_wales_data <-
  eng_wales_data |>
  join_stamp_duty(England_Wales_Stamp_Duty)

wales_data <-
  wales_data |>
  join_stamp_duty(Wales_only_Stamp_Duty)

# Combine the data
price_paid_data <-
  bind_rows(
    eng_wales_data,
    wales_data
  )

## Tidy up the Environment
rm(eng_wales_data)
rm(England_Wales_Stamp_Duty)

rm(wales_data)
rm(Wales_only_Stamp_Duty)

## Functions

# Calculate the Stamp Duty for a vector of prices under a single regime
calculate_stamp_duty <- function(price, thresholds, tax_rates, cum_tax, slab) {
  # Band index i such that thresholds[i] < price <= thresholds[i + 1]
  i <- findInterval(price, thresholds, left.open = TRUE)
  i[i == 0] <- 1 # price <= 0 falls in the 0% band

  stamp_duty <-
    if (slab) {
      # Whole price taxed at the highest band the price falls into
      price * tax_rates[i] / 100
    } else {
      # Tax on all lower bands plus the portion within the top band
      cum_tax[i] + (price - thresholds[i]) * tax_rates[i] / 100
    }

  # Round down as per HMRC
  floor(stamp_duty)
}

## Main workflow
price_paid_data <-
  price_paid_data |>
  group_by(regime_id) |>
  mutate(
    `Stamp Duty` = calculate_stamp_duty(
      Price,
      thresholds[[1]],
      tax_rates[[1]],
      cum_tax[[1]],
      slab[1]
    )
  ) |>
  ungroup() |>
  select(-c(thresholds, tax_rates, cum_tax, slab, regime_id)) |>
  mutate(Price_inc_Stamp_Duty = Price + `Stamp Duty`) |>
  filter(!(is.na(Price_inc_Stamp_Duty)))

## Export

# Option 1) Price paid data
price_paid_data |>
  select(
    `Date of Transfer`,
    `Local Authority`,
    Region,
    `Property Type`,
    Price_inc_Stamp_Duty
  ) |>
  write_csv("Data/pp-stampduty.csv")

# Option 2) Price per square metre data. After the paper's five columns, the
# price paid, floor area, rooms, new build and 2021 Output Area Classification
# for the hedonic model of the Bank of England replication
price_paid_data |>
  mutate(Price_inc_Stamp_Duty = Price_inc_Stamp_Duty / tfarea) |>
  select(
    `Date of Transfer`,
    `Local Authority`,
    Region,
    `Property Type`,
    Price_inc_Stamp_Duty,
    Price,
    tfarea,
    numberrooms,
    `Old/New`,
    oac21ind
  ) |>
  write_csv("Data/pp-stampduty-psqm.csv")

# Repeat sales file
price_paid_data |>
  write_csv("Data/pp-repeat.csv")
