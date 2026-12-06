# Re-start R session to ensure only the necessary libraries are attached
library(tidyverse)
library(sf)
library(slider)
library(scales)
library(ggrepel)
library(patchwork)
library(fitdistrplus)
library(broom)
library(av)

options(scipen = 100)

setwd("/Users/chrisbeech/Documents/UK housing analysis")

## Read back data

ppd <- read_csv("Data/pp-stampduty.csv")
## The paper's five columns, and Old/New for the late registration of new
## builds (new_build_lag(), §8.1); the file also carries the characteristics
## used by the Bank of England replication scripts
psqm <- read_csv(
  "Data/pp-stampduty-psqm.csv",
  col_select = c(`Date of Transfer`, `Local Authority`, Region, `Property Type`, Price_inc_Stamp_Duty, `Old/New`)
)

## Truncate for the Land Registry lag: transfers are registered weeks to months
## after they happen, so the latest months of the PPD are incomplete. Drop the
## month of the last Date of Transfer in the data and keep the rest, partial
## averages at the end included.
last_complete <- floor_date(max(ppd$`Date of Transfer`), "month")
ppd <- ppd |> filter(`Date of Transfer` < last_complete)
psqm <- psqm |> filter(`Date of Transfer` < last_complete)

## Local Authority shapefile
## Source: https://geoportal.statistics.gov.uk/datasets/f3528c2d6d454edab74f2648cc6a45f6_0/
## st_simplify reduces geometry complexity for faster rendering (dTolerance in metres)
uk_shapefile <-
  st_read(
    "Data/Local_Authority_Districts_May_2024_Boundaries_UK_BGC_-5850961694214429102/LAD_MAY_2024_UK_BGC.shp",
    quiet = TRUE
  ) |>
  filter(str_starts(LAD24CD, "E") | str_starts(LAD24CD, "W")) |>
  st_simplify(preserveTopology = TRUE, dTolerance = 500)

## Display constants for the growth heat map and its colour bar
log_return_bound <- log(1.3) # ±30% — clamp for heatmap display and colorbar extremes
log_return_tick <- log(1.15) # ±15% — inner colorbar tick marker
kappa_r2 <- 0.8 # R^2 threshold reported for the kappa grid windows

## The wave peak measures, named and coloured alike in every figure
peak_labels <- c(
  zstar = "Fastest-growing 10%",
  ridge_tilt = "Ridge + tilt",
  tracked = "Tracked peak",
  untracked = "Untracked peak"
)
# The fastest-growing 10% black; the ridge + tilt peak blue; the ridge peaks in dark red (tracked)
# and orange (untracked). On the ridge field (plot_ridge_field()) the tracked
# peak is drawn black instead.
peak_colours <- c(
  zstar = "black",
  ridge_tilt = "#2166AC",
  tracked = "#A50F15",
  untracked = "#E66101"
)
## The kappa grid's measures, named from peak_labels: the columns of
## fig:kappa_grid, in order, and the measure column of its printed tables.
## The fastest-growing 10% comes from both runs (zstar_10 from the decile run,
## zstar_317 from the 317 run), the tracked peak from the 317 run only: with
## its censored months at their peak (tracked, the main measure), and without
## them (tracked_interior, labelled uncensored).
grid_measures <- c(
  zstar_10 = paste0(peak_labels[["zstar"]], ", deciles"),
  zstar_317 = paste0(peak_labels[["zstar"]], ", 317 quantiles"),
  tracked = peak_labels[["tracked"]],
  tracked_interior = paste0(peak_labels[["tracked"]], ", uncensored")
)

## Base windows: the main traversal of each cycle, 73 months each. Shared by the
## kappa fits, the ridge gate accounting and the directional test.
base_windows <- list(
  `1` = as_date(c("1999-08-01", "2005-08-01")),
  `2` = as_date(c("2013-12-01", "2019-12-01"))
)

## The trough of the 2008 correction, where the second cycle starts (§2): the
## first month in which any decile's smoothed annual log return was positive
## again. The ridge track, the relative price index and the slope's cycle
## means restart there. paper_values_deciles() checks it against the data
## (cycle_trough()).
trough_month <- as_date("2009-08-01")

## Saved figures: every figure is 2400 x 1736 px (1.38:1) at graph_res, so
## the text sizes set by theme_paper() below are the same in every figure.
## Set graph_dir and graph_dir_geographic to NULL to stop saving.
graph_dir <- "Graphs/Main analysis"
graph_dir_geographic <- "Graphs/Geographic"
graph_px <- c(width = 2400, height = 1736) # portrait maps: the same, rotated
graph_res <- 192

## Text on every figure: axis titles, legend titles and entries, panel labels
## and column titles at theme_minimal()'s base size, 11 pt; axis text at 0.8
## of it, 8.8 pt, and data labels (geom_text) at the same 8.8 pt. All figures
## are saved at one size and resolution (graph_px, graph_res), so these hold
## in the paper. theme_paper() is theme_minimal() with the panel labels
## (strips), plot titles and legend entries, smaller or larger by default,
## set to 11 pt.
label_size <- 8.8 / .pt

theme_paper <- function() {
  theme_minimal() +
    theme(
      strip.text = element_text(
        size = rel(1),
        colour = "black",
        margin = margin(4.4, 4.4, 4.4, 4.4)
      ),
      plot.title = element_text(size = rel(1), hjust = 0.5),
      legend.text = element_text(size = rel(1))
    )
}

## The 2x2 figures: rows Local Authority (top) and quantile (bottom), binned
## into deciles in a decile run; columns price (left) and price per square
## metre (right)
row_titles_2x2 <- function(n_quantiles) {
  if (n_quantiles <= 10) {
    c(LA = "Local Authority decile", Q = "Decile")
  } else {
    c(LA = "Local Authority", Q = "Quantile")
  }
}
column_titles_2x2 <- c(ppd = "Price", psqm = "Price per square metre")

## A 2x2 patchwork labelled like the faceted 2x2 heat maps: the column titles
## above the top panels and, when row_titles is given, one label per row on
## the left, as the y-axis title of the left panel: the row title alone, or
## followed by y_title ("Quantile, count"). The right panels have none.
## plots: four ggplots, top row first, price on the left.
labelled_2x2 <- function(plots, row_titles = NULL, y_title = NULL, guides = NULL) {
  plots[[1]] <- plots[[1]] + labs(title = column_titles_2x2[["ppd"]])
  plots[[2]] <- plots[[2]] + labs(title = column_titles_2x2[["psqm"]])
  if (!is.null(row_titles)) {
    row_labels <- if (is.null(y_title)) {
      unname(row_titles)
    } else {
      paste0(row_titles, ", ", y_title)
    }
    plots[[1]] <- plots[[1]] + labs(y = row_labels[[1]])
    plots[[3]] <- plots[[3]] + labs(y = row_labels[[2]])
    plots[[2]] <- plots[[2]] + theme(axis.title.y = element_blank())
    plots[[4]] <- plots[[4]] + theme(axis.title.y = element_blank())
  }
  wrap_plots(plots, nrow = 2, guides = guides)
}

## Year ticks every five years on date axes: 2000, 2005, ..., as on the heat
## maps. scale_x_date(date_breaks = "5 years") counts from the start of each
## plot's data instead, giving 2001, 2006, ...
five_year_axis <- function(...) {
  scale_x_date(
    breaks = as_date(paste0(seq(2000, 2025, 5), "-01-01")),
    date_labels = "%Y",
    ...
  )
}

## Function to calculate median, log return, and growth rank
## Parameters
##   filter_col / filter_val : optional single-category subset
##   group_by_var            : "quantile" | "Local Authority"
##   n_quantiles             : price ntiles when group_by_var == "quantile"
##   ma_type                 : "symmetric" (centred 2x12-MA) | "predictive" (trailing)
create_monthly_median <- function(
  data,
  filter_col = NULL,
  filter_val = NULL,
  group_by_var = NULL,
  n_quantiles = NULL,
  ma_type = "symmetric"
) {
  # Apply filter if specified
  if (!is.null(filter_col) && !is.null(filter_val)) {
    data <- data |> filter(.data[[filter_col]] == filter_val)
  }

  # Order and optionally bin Local Authorities
  if (group_by_var == "Local Authority") {
    # Order Local Authorities based on most recent year
    max_date <- max(data$`Date of Transfer`)
    one_year_ago <- max_date - years(1)

    ordered_levels <- data |>
      filter(`Date of Transfer` >= one_year_ago) |>
      group_by(.data[[group_by_var]]) |>
      summarise(
        median_price = median(Price_inc_Stamp_Duty),
        .groups = "drop"
      ) |>
      arrange(median_price) |>
      pull(.data[[group_by_var]])

    data <- data |>
      mutate(
        !!group_by_var := factor(.data[[group_by_var]], levels = ordered_levels)
      )

    # Only bin into ntiles if n_quantiles differs from the number of distinct Local Authorities
    n_la <- n_distinct(data[[group_by_var]])
    if (!is.null(n_quantiles) && n_quantiles != n_la) {
      data <- data |>
        mutate(
          !!group_by_var := ntile(
            as.numeric(.data[[group_by_var]]),
            n_quantiles
          )
        )
    }
  }

  # Calculate base metrics
  if (group_by_var == "quantile") {
    # Create quantiles based on price
    result <- data |>
      mutate(Date = floor_date(`Date of Transfer`, "month")) |>
      arrange(Date) |>
      group_by(Date) |>
      mutate(quantile = ntile(Price_inc_Stamp_Duty, n_quantiles)) |>
      ungroup() |>
      group_by(quantile, Date) |>
      summarise(
        median_price = median(Price_inc_Stamp_Duty),
        .groups = "drop"
      ) |>
      group_by(quantile) |>
      mutate(log_return = log(median_price / lag(median_price, n = 12))) |>
      ungroup()
  } else {
    # Group by existing variable (i.e. Local Authority)
    result <- data |>
      mutate(Date = floor_date(`Date of Transfer`, "month")) |>
      arrange(Date) |>
      group_by(.data[[group_by_var]], Date) |>
      summarise(
        median_price = median(Price_inc_Stamp_Duty),
        .groups = "drop"
      ) |>
      group_by(.data[[group_by_var]]) |>
      mutate(log_return = log(median_price / lag(median_price, n = 12))) |>
      ungroup()
  }

  # Apply moving average based on type
  if (ma_type == "symmetric") {
    # 2x12-MA (symmetric)
    result <- result |>
      group_by(.data[[group_by_var]]) |>
      mutate(
        `12-MA_log_return` = slide_dbl(
          log_return,
          mean,
          .before = 5,
          .after = 6,
          .complete = FALSE
        ),
        `2x12-MA_log_return` = slide_dbl(
          `12-MA_log_return`,
          mean,
          .before = 1,
          .after = 0,
          .complete = FALSE
        )
      ) |>
      ungroup()
  } else if (ma_type == "predictive") {
    # Predictive: rolling average of the last 11 months (plus current)
    result <- result |>
      group_by(.data[[group_by_var]]) |>
      mutate(
        `12-MA_log_return` = slide_dbl(
          log_return,
          mean,
          .before = 11,
          .after = 0,
          .complete = FALSE
        ),
        `2x12-MA_log_return` = slide_dbl(
          `12-MA_log_return`,
          mean,
          .before = 0,
          .after = 0,
          .complete = FALSE
        )
      ) |>
      ungroup()
  }

  # Calculate growth rank based on the smoothed return
  result <- result |>
    group_by(Date) |>
    # Un-comment this line to re-order the Local Authorities each month
    # and ensure static = FALSE in the function call
    # mutate(`Local Authority` = row_number(median_price)) |>
    # Change this line to just log_return for unsmoothed plots
    mutate(growth_rank = row_number(desc(`2x12-MA_log_return`))) |>
    ungroup()

  return(result)
}

## Cullen and Frey plot: kurtosis vs square of skewness, with reference distributions
cullen_frey <- function(
  data,
  column,
  group_by,
  add_labels = FALSE,
  xlim = NULL,
  ylim = NULL,
  plot_title = NULL,
  point_alpha = 1,
  use_custom_colors = (group_by == "Year")
) {
  # Calculate moments for the specified column grouped by the grouping variable
  moments <-
    data |>
    filter(is.finite(.data[[column]])) |>
    group_by(.data[[group_by]]) |>
    group_split() |>
    map(\(x) descdist(x[[column]], graph = FALSE))

  skewness <- map_dbl(moments, "skewness")
  skewness_squared <- skewness^2
  kurtosis <- map_dbl(moments, "kurtosis")

  results_df <- tibble(
    skewness_squared = skewness_squared,
    kurtosis = kurtosis,
    group = unique(data[[group_by]])
  )

  # Reference distribution curves (algorithms from fitdistrplus::descdist)
  sequence <- seq(-8, 8, 0.01)

  gamma_df <- tibble(
    skewness_squared = 4 / exp(sequence),
    kurtosis = 3 + 6 / exp(sequence)
  )

  lognormal_df <- tibble(
    skewness_squared = (exp(exp(sequence)^2) + 2)^2 *
      (exp(exp(sequence)^2) - 1),
    kurtosis = exp(exp(sequence)^2)^4 +
      2 * exp(exp(sequence)^2)^3 +
      3 * exp(exp(sequence)^2)^2 -
      3
  )

  normal_df <- tibble(skewness_squared = 0, kurtosis = 3)
  logistic_df <- tibble(skewness_squared = 0, kurtosis = 4.2)

  # Setup custom colors if needed (for Year plots)
  if (use_custom_colors) {
    categories <- c(
      "Gamma",
      "Local Authority",
      "Logistic",
      "Lognormal",
      "Normal"
    )
    default_hue <- hue_pal()(length(categories))
    custom_colours <- set_names(default_hue, categories)
    group_colour <- custom_colours["Local Authority"]
    custom_colours <- custom_colours[names(custom_colours) != "Local Authority"]
    custom_colours[group_by] <- group_colour
  }

  # Base Cullen and Frey plot
  p <-
    ggplot() +
    geom_line(
      data = gamma_df,
      aes(x = skewness_squared, y = kurtosis, colour = "Gamma")
    ) +
    geom_line(
      data = lognormal_df,
      aes(x = skewness_squared, y = kurtosis, colour = "Lognormal")
    ) +
    geom_point(
      data = normal_df,
      aes(x = skewness_squared, y = kurtosis, colour = "Normal", size = 1)
    ) +
    geom_point(
      data = logistic_df,
      aes(x = skewness_squared, y = kurtosis, colour = "Logistic", size = 1)
    ) +
    geom_point(
      data = results_df,
      aes(
        x = skewness_squared,
        y = kurtosis,
        colour = group_by,
        alpha = point_alpha
      )
    ) +
    scale_y_reverse() +
    labs(x = "Square of skewness", y = "Kurtosis", colour = NULL) +
    theme_paper() +
    theme(
      legend.position = "bottom",
      legend.direction = "horizontal",
      legend.box = "horizontal"
    ) +
    guides(size = "none", alpha = "none")

  if (add_labels) {
    p <- p +
      geom_text_repel(
        data = results_df,
        aes(x = skewness_squared, y = kurtosis, label = group),
        size = label_size,
        seed = 1
      )
  }

  if (use_custom_colors) {
    p <- p +
      scale_colour_manual(
        values = custom_colours,
        breaks = c("Normal", "Logistic", "Gamma", "Lognormal", group_by)
      )
  } else {
    p <- p +
      scale_colour_discrete(
        breaks = c("Normal", "Logistic", "Gamma", "Lognormal", group_by)
      )
  }

  if (!is.null(xlim) && !is.null(ylim)) {
    p <- p + coord_cartesian(xlim = xlim, ylim = ylim, clip = "on")
  }
  if (!is.null(plot_title)) {
    p <- p + labs(title = plot_title)
  }

  return(p)
}

## Kappa helpers: fit linear model to log-odds wave peak z*(t) per cycle
fit_kappa <- function(data) {
  df <- data |>
    filter(!is.na(z_star), is.finite(z_star)) |>
    mutate(t_years = as.numeric(Date - min(Date)) / 365.25)

  fit <- lm(z_star ~ t_years, data = df)

  kappa <- coef(fit)[2]
  # x-intercept: extrapolated date at which z* = 0 (wave crosses the distribution centre)
  t0_years <- -coef(fit)[1] / kappa
  t0_date <- min(df$Date) + t0_years * 365.25

  tibble(
    kappa = kappa,
    intercept = coef(fit)[1],
    t0 = t0_date,
    r_squared = summary(fit)$r.squared,
    n_obs = nrow(df)
  )
}

## Base-window membership of each date: 1, 2 or NA
label_cycle <- function(date, windows = base_windows) {
  case_when(
    date >= windows[[1]][1] & date <= windows[[1]][2] ~ 1L,
    date >= windows[[2]][1] & date <= windows[[2]][2] ~ 2L,
    .default = NA_integer_
  )
}

## Per-cycle drift over the base windows: dμ/dt by OLS on t_years, over the
## months with both log-logistic parameters fitted.
## parameters: run_log_logistic()$parameters_df
fit_mu_dot <- function(parameters, windows = base_windows) {
  parameters |>
    dplyr::select(Date, ln_mu, slope) |>
    mutate(cycle = label_cycle(Date, windows)) |>
    filter(!is.na(cycle), !is.na(ln_mu), !is.na(slope)) |>
    group_by(cycle) |>
    group_modify(\(d, key) {
      d <- d |> mutate(t_years = as.numeric(Date - min(Date)) / 365.25)
      fit_mu <- lm(ln_mu ~ t_years, data = d)
      tibble(
        mu_dot = coef(fit_mu)[2],
        n_obs = nrow(d)
      )
    }) |>
    ungroup()
}

## Peak series in the form the kappa code expects, one row per month: Date,
## z_star (the peak's log-odds), interior (FALSE where the peak is censored: at
## the edge of the retained range, or by the ridge checks of
## run_ridge_masked()), cycle (base windows), and ln_mu and slope from the
## monthly log-logistic fit (parameters, optional).
## peak_series() takes a run_ridge_masked() result: tracked, it is the wave
## peak of the main text. zstar_series() takes run_kappa()$wave_peak, the
## fastest-growing-10% measure kept as a robustness check; it is bounded at
## |z| <= 2.93 at 317 quantiles (2.94 at deciles) rather than censored, so
## every month counts as interior.
peak_series <- function(
  ridge_result,
  parameters = NULL,
  windows = base_windows
) {
  ridge_result$peak_df |>
    transmute(Date, z_star = z_peak, interior = uncensored) |>
    add_cycle_and_scale(parameters, windows)
}

zstar_series <- function(wave_peak, parameters = NULL, windows = base_windows) {
  wave_peak |>
    transmute(Date, z_star, interior = TRUE) |>
    add_cycle_and_scale(parameters, windows)
}

add_cycle_and_scale <- function(peaks, parameters, windows) {
  peaks <- peaks |> mutate(cycle = label_cycle(Date, windows))
  if (is.null(parameters)) {
    return(peaks |> mutate(ln_mu = NA_real_, slope = NA_real_))
  }
  peaks |>
    left_join(parameters |> dplyr::select(Date, ln_mu, slope), by = "Date")
}

## Label wave_peak rows with cycle membership, then fit kappa per cycle.
## Returns a tibble with one row per cycle.
label_and_fit <- function(wp, c1_start, c1_end, c2_start, c2_end) {
  wp |>
    mutate(
      cycle = case_when(
        Date >= c1_start & Date <= c1_end ~ 1L,
        Date >= c2_start & Date <= c2_end ~ 2L,
        TRUE ~ NA_integer_
      )
    ) |>
    filter(!is.na(cycle)) |>
    group_by(cycle) |>
    group_modify(~ fit_kappa(.x)) |>
    ungroup()
}

## Per-window helper for the grid: the drift, the OLS slope of ln_mu on
## t_years over the months with both log-logistic parameters fitted (NA with
## fewer than 3), whose median over all windows is in tab:kappa_grid. The grid
## summary captures window-selection variance, not sampling uncertainty.
window_mu_dot <- function(wp_window) {
  d <- wp_window |>
    filter(!is.na(slope), !is.na(ln_mu)) |>
    mutate(t_years = as.numeric(Date - min(Date)) / 365.25)
  if (nrow(d) < 3) {
    return(NA_real_)
  }
  unname(coef(lm(ln_mu ~ t_years, data = d))[2])
}

## Grid search helper: kappa fits for one pair of cycle windows of equal
## length, with each window's drift. kappa is the descent rate, the negative
## of the fitted slope, so a window in which the peak moves up the
## distribution gives a negative value. interior_only drops months whose peak
## is censored (at the edge or by the ridge checks) before the kappa fit; the
## drift doesn't depend on it.
## Returns a single-row tibble; the kappa columns are NA where either window
## has fewer than min_months months to fit.
try_kappa <- function(
  wp,
  c1_start,
  c2_start,
  len_months,
  interior_only = FALSE,
  min_months = 24
) {
  c1_end <- c1_start %m+% months(len_months)
  c2_end <- c2_start %m+% months(len_months)

  wp1 <- wp |> filter(Date >= c1_start, Date <= c1_end)
  wp2 <- wp |> filter(Date >= c2_start, Date <= c2_end)

  wp_fit <- wp |> filter(is.finite(z_star))
  if (interior_only) {
    wp_fit <- wp_fit |> filter(interior)
  }
  n1 <- sum(wp_fit$Date >= c1_start & wp_fit$Date <= c1_end)
  n2 <- sum(wp_fit$Date >= c2_start & wp_fit$Date <= c2_end)

  fits <- if (n1 >= min_months && n2 >= min_months) {
    label_and_fit(wp_fit, c1_start, c1_end, c2_start, c2_end)
  } else {
    tibble(
      cycle = 1:2,
      kappa = NA_real_,
      intercept = NA_real_,
      r_squared = NA_real_
    )
  }

  tibble(
    c1_start,
    c1_end,
    c2_start,
    c2_end,
    len_months,
    kappa_1 = -fits$kappa[fits$cycle == 1],
    kappa_2 = -fits$kappa[fits$cycle == 2],
    r_sq_1 = fits$r_squared[fits$cycle == 1],
    r_sq_2 = fits$r_squared[fits$cycle == 2],
    r_sq_min = pmin(r_sq_1, r_sq_2),
    intercept_1 = fits$intercept[fits$cycle == 1],
    intercept_2 = fits$intercept[fits$cycle == 2],
    mu_dot_1 = window_mu_dot(wp1),
    mu_dot_2 = window_mu_dot(wp2)
  )
}

## Static analysis function: mean/sd and PCA — depends only on raw log_return,
## so results are identical regardless of ma_type; call once per dataset/grouping
## Returns list(mean_sd = <ggplot>, pca = <ggplot>) for assembly into 2x2 combined plots
analyse_static <- function(
  data,
  monthly_median,
  group_by_var,
  price_xlim = NULL
) {
  ## Price pdf histogram by year
  data_prepared <-
    data |>
    mutate(
      Year = year(`Date of Transfer`),
      log_price = log(Price_inc_Stamp_Duty)
    )

  price_pdf_plot <-
    data_prepared |>
    filter(
      Price_inc_Stamp_Duty < if (!is.null(price_xlim)) price_xlim else exp(14.5)
    ) |>
    ggplot(aes(x = Price_inc_Stamp_Duty)) +
    geom_histogram(bins = 1000) +
    facet_wrap(~Year, ncol = 4, scales = "free") +
    scale_x_continuous(labels = \(x) x / 1e6) +
    scale_y_continuous(labels = \(x) x / 1e3) +
    labs(x = "Price (millions)", y = "Count (thousands)") +
    theme_paper()

  ## Log-price Cullen and Frey by year
  cullen_frey_year_plot <-
    cullen_frey(
      data = data_prepared,
      column = "log_price",
      group_by = "Year",
      add_labels = TRUE,
      xlim = c(0, 0.5),
      ylim = c(6.75, 2.75),
      use_custom_colors = TRUE
    )

  ## Mean and standard deviation of median price log_return

  mean_sd <-
    monthly_median |>
    filter(!is.na(log_return)) |>
    group_by(.data[[group_by_var]]) |>
    summarise(Mean = mean(log_return), `Standard Deviation` = sd(log_return))

  if (group_by_var == "Local Authority") {
    mean_sd$`Local Authority` <- as.numeric(mean_sd$`Local Authority`) # Convert to a number, else theme_minimal() doesn't work
  }

  mean_sd_plot <-
    mean_sd |>
    pivot_longer(
      cols = c(Mean, `Standard Deviation`),
      names_to = "variable",
      values_to = "Summary statistics"
    ) |>
    ggplot(aes(
      x = `Summary statistics`,
      y = .data[[group_by_var]],
      colour = variable
    )) +
    geom_point(size = 1) +
    coord_cartesian(clip = 'off') +
    labs(
      # title = "Mean and standard deviation of the log return of the median price, by Local Authority",
      # title = "Mean and standard deviation of the log return of the median price, by quantile",
      x = NULL,
      y = NULL,
      colour = NULL
    ) +
    theme_paper() +
    theme(
      axis.text.y = if (group_by_var == "Local Authority") {
        element_blank()
      } else {
        element_text()
      },
      axis.ticks.y = if (group_by_var == "Local Authority") {
        element_blank()
      } else {
        element_line()
      },
      legend.position = "bottom",
      legend.direction = "horizontal",
      legend.box = "horizontal"
    )

  ## Principal Component Analysis K-Means Clustering

  # Scale the data
  cluster_data_scaled <-
    monthly_median |>
    arrange(.data[[group_by_var]]) |>
    filter(!is.na(log_return)) |>
    dplyr::select(all_of(group_by_var), Date, log_return) |>
    pivot_wider(names_from = Date, values_from = log_return) |>
    column_to_rownames(group_by_var) |>
    as.matrix() |>
    scale()

  # K-Means Clustering, seeded so the PCA figure is reproducible: with 4
  # centres, a few quantiles at the cluster boundaries otherwise change
  # cluster from run to run. with_seed() leaves the global random state alone.
  kmeans_result <- withr::with_seed(
    123,
    kmeans(
      cluster_data_scaled,
      centers = if (group_by_var == "Local Authority") 2 else 4
    )
  ) # use the whole data set to preserve all original features

  # Principal Components Analysis
  pca_result <- prcomp(cluster_data_scaled)

  # Re-label clusters consistently by ranking by mean PC1 score,
  # so cluster colours are stable across datasets (ppd vs psqm).
  # PC1 sign can flip between datasets, so anchor it: ensure PC1 correlates
  # positively with row index (cheap → expensive order in cluster_data_scaled).
  pc1_scores <- pca_result$x[, 1]
  if (cor(pc1_scores, seq_along(pc1_scores)) < 0) {
    pc1_scores <- -pc1_scores
  }
  cluster_means <- tibble(cluster = kmeans_result$cluster, pc1 = pc1_scores) |>
    group_by(cluster) |>
    summarise(mean_pc1 = mean(pc1), .groups = "drop") |>
    mutate(rank_order = rank(-mean_pc1))
  rank_lookup <- set_names(cluster_means$rank_order, cluster_means$cluster)
  kmeans_result$cluster <- as.integer(rank_lookup[as.character(
    kmeans_result$cluster
  )])

  # Prepare and plot. The plot uses the anchored PC1, so the most expensive
  # rows are at the top, and PC2 is anchored too, so that the sideways U opens
  # to the right in every panel: both ends of the price ordering (the arms)
  # have positive PC2. Without this, either sign can flip with the data.
  pc2_scores <- pca_result$x[, 2]
  position <- seq_along(pc2_scores)
  if (cor(pc2_scores, (position - mean(position))^2) < 0) {
    pc2_scores <- -pc2_scores
  }
  pca_scores <- as_tibble(pca_result$x, rownames = group_by_var) |>
    mutate(PC1 = pc1_scores, PC2 = pc2_scores)

  pca_plot <-
    pca_scores |>
    ggplot(aes(
      x = PC2,
      y = PC1,
      label = .data[[group_by_var]],
      colour = factor(
        kmeans_result$cluster,
        levels = sort(unique(kmeans_result$cluster))
      )
    )) +
    geom_point() +
    geom_text_repel(
      data = pca_scores,
      aes(x = PC2, y = PC1, label = .data[[group_by_var]]),
      size = label_size,
      seed = 1
    ) +
    coord_cartesian(clip = 'off') +
    # labs(
    #   title = "Principal Component Analysis, K-Means Clustering, by Local Authority"
    #   title = "Principal Component Analysis K-Means Clustering, by quantile"
    # ) +
    labs(x = NULL, y = NULL) +
    theme_paper() +
    theme(legend.position = "none")

  # Three clusters, Local Authorities only (fig:North_South_prime_London of
  # the Geographic SM): the best of 100 seeded starts, which separates prime
  # London; a single start finds that split only about one time in six. Drawn
  # as pca_plot, with the clusters ranked by mean PC1 and the axes titled.
  pca_k3 <- NULL
  if (group_by_var == "Local Authority") {
    kmeans_3 <- withr::with_seed(
      123,
      kmeans(cluster_data_scaled, centers = 3, nstart = 100)
    )
    k3_rank <- rank(-tapply(pc1_scores, kmeans_3$cluster, mean))
    pca_k3 <-
      pca_scores |>
      mutate(cluster = factor(k3_rank[as.character(kmeans_3$cluster)])) |>
      ggplot(aes(
        x = PC2,
        y = PC1,
        label = .data[[group_by_var]],
        colour = cluster
      )) +
      geom_point() +
      geom_text_repel(size = label_size, seed = 1) +
      coord_cartesian(clip = 'off') +
      labs(x = "PC2", y = "PC1") +
      theme_paper() +
      theme(legend.position = "none")
  }

  ## Local Authority maps (LA only, ppd only — slow, uses pre-simplified shapefile)
  map_median_price <- NULL
  map_kmeans <- NULL
  map_hclust <- NULL
  hclust_membership <- NULL

  if (group_by_var == "Local Authority") {
    # Derive most recent year median price from monthly_median
    la_median_price <-
      monthly_median |>
      filter(Date == max(Date)) |>
      dplyr::select(`Local Authority`, median_price)

    # Median price map
    sf_median <-
      uk_shapefile |>
      left_join(la_median_price, by = c("LAD24NM" = "Local Authority")) |>
      filter(!is.na(median_price))

    map_median_price <-
      sf_median |>
      ggplot() +
      geom_sf(aes(fill = log(median_price)), colour = NA) +
      scale_fill_distiller(palette = "RdBu") +
      theme_paper() +
      theme(legend.position = "none")

    # K-Means cluster map
    kmeans_la <-
      tibble(
        `Local Authority` = rownames(cluster_data_scaled),
        kmeans = factor(
          kmeans_result$cluster,
          levels = sort(unique(kmeans_result$cluster))
        )
      )

    sf_kmeans <-
      uk_shapefile |>
      left_join(kmeans_la, by = c("LAD24NM" = "Local Authority")) |>
      filter(!is.na(kmeans))

    map_kmeans <-
      sf_kmeans |>
      ggplot() +
      geom_sf(aes(fill = kmeans), colour = NA) +
      scale_fill_hue() +
      theme_paper() +
      theme(legend.position = "none")

    ## Hierarchical Agglomerative Clustering (Ward D2) on the same scaled matrix
    ## Cut at several levels to show how the branches split as k increases.
    ## Clusters are re-labelled by mean PC1 at each k (same ranking as k-means
    ## above) so cluster 1 is the high-PC1 group in every facet.
    hclust_result <- hclust(dist(cluster_data_scaled), method = "ward.D2")

    hclust_multi_cuts <-
      map(2:7, function(num_clusters) {
        cut_clusters <- cutree(hclust_result, k = num_clusters)

        cut_means <- tibble(cluster = cut_clusters, pc1 = pc1_scores) |>
          group_by(cluster) |>
          summarise(mean_pc1 = mean(pc1), .groups = "drop") |>
          mutate(rank_order = rank(-mean_pc1))
        cut_lookup <- set_names(cut_means$rank_order, cut_means$cluster)

        tibble(
          `Local Authority` = rownames(cluster_data_scaled),
          k = num_clusters,
          cluster = as.integer(cut_lookup[as.character(cut_clusters)])
        )
      }) |>
      list_rbind()

    sf_hclust <-
      uk_shapefile |>
      dplyr::select(LAD24NM, geometry) |>
      left_join(hclust_multi_cuts, by = c("LAD24NM" = "Local Authority")) |>
      filter(!is.na(cluster)) |>
      mutate(k_label = factor(paste0("k = ", k), levels = paste0("k = ", 2:7)))

    map_hclust <-
      sf_hclust |>
      ggplot() +
      geom_sf(aes(fill = factor(cluster)), colour = NA) +
      scale_fill_hue() +
      facet_wrap(~k_label) +
      theme_paper() +
      theme(legend.position = "none")

    ## Which Local Authorities are in each cluster, at each k?
    hclust_membership <-
      hclust_multi_cuts |>
      group_by(k, cluster) |>
      summarise(
        n_local_authorities = n(),
        local_authorities = paste(sort(`Local Authority`), collapse = ", "),
        .groups = "drop"
      ) |>
      arrange(k, cluster)
  }

  # Spearman rank correlation vs first month (LA only)
  if (group_by_var == "Local Authority") {
    spearman_plot <-
      monthly_median |>
      group_by(Date) |>
      mutate(monthly_rank = row_number(median_price)) |>
      ungroup() |>
      left_join(
        monthly_median |>
          filter(Date == min(Date)) |>
          group_by(Date) |>
          mutate(first_month_rank = row_number(median_price)) |>
          ungroup() |>
          dplyr::select(`Local Authority`, first_month_rank),
        by = "Local Authority"
      ) |>
      group_by(Date) |>
      summarise(
        spearman_rho = cor(
          monthly_rank,
          first_month_rank,
          method = "spearman",
          use = "complete.obs"
        )
      ) |>
      ungroup() |>
      ggplot(aes(x = Date, y = spearman_rho)) +
      geom_line() +
      geom_hline(yintercept = 1, linetype = "dashed", colour = "grey50") +
      labs(x = NULL, y = "Spearman's rho") +
      theme_paper()

    # First vs last month rank scatter
    rank_scatter_plot <-
      monthly_median |>
      group_by(Date) |>
      mutate(rank = row_number(median_price)) |>
      ungroup() |>
      filter(Date == min(Date) | Date == max(Date)) |>
      mutate(period = if_else(Date == min(Date), "first", "last")) |>
      dplyr::select(`Local Authority`, period, rank) |>
      pivot_wider(names_from = period, values_from = rank) |>
      mutate(abs_change = abs(last - first)) |>
      ggplot(aes(x = first, y = last, colour = abs_change)) +
      geom_point(alpha = 0.7, size = 2) +
      geom_abline(
        slope = 1,
        intercept = 0,
        linetype = "dashed",
        colour = "grey50"
      ) +
      scale_colour_viridis_c(name = "Rank change") +
      labs(
        x = paste("Rank in", format(min(monthly_median$Date), "%b %Y")),
        y = paste("Rank in", format(max(monthly_median$Date), "%b %Y"))
      ) +
      theme_paper()
  } else {
    spearman_plot <- NULL
    rank_scatter_plot <- NULL
  }

  list(
    price_pdf = price_pdf_plot,
    cullen_frey_year = cullen_frey_year_plot,
    mean_sd = mean_sd_plot,
    pca = pca_plot,
    pca_k3 = pca_k3,
    map_median_price = map_median_price,
    map_kmeans = map_kmeans,
    map_hclust = map_hclust,
    hclust_membership = hclust_membership,
    spearman = spearman_plot,
    rank_scatter = rank_scatter_plot
  )
}

## LA-only static analysis: two Cullen-Frey plots (price by LA, log return by LA)
## Returns list(cullen_frey_price, cullen_frey_log_return) for 2x2 assembly
analyse_static_la <- function(data, monthly_median) {
  # Price distribution by Local Authority (most recent year)
  cullen_frey_price_plot <-
    cullen_frey(
      data = data |> filter(`Date of Transfer` >= "2025-01-01"),
      column = "Price_inc_Stamp_Duty",
      group_by = "Local Authority",
      add_labels = FALSE,
      xlim = c(0, 40),
      ylim = c(80, 0),
      point_alpha = 0.5,
      use_custom_colors = FALSE
    )

  # Log return distribution by Local Authority
  cullen_frey_log_return_plot <-
    cullen_frey(
      data = monthly_median |> filter(!is.na(log_return)),
      column = "log_return",
      group_by = "Local Authority",
      add_labels = FALSE,
      xlim = c(0, 2),
      ylim = c(8, 2),
      point_alpha = 0.5,
      use_custom_colors = FALSE
    )

  list(
    cullen_frey_price = cullen_frey_price_plot,
    cullen_frey_log_return = cullen_frey_log_return_plot
  )
}

## Spearman 2x2: rho time series (top) + rank scatter (bottom), ppd left / psqm right
plot_combined_spearman <- function(plots_LA) {
  p_ppd <- plots_LA$ppd$spearman
  p_psqm <- plots_LA$psqm$spearman
  s_ppd <- plots_LA$ppd$rank_scatter
  s_psqm <- plots_LA$psqm$rank_scatter

  # Shared y-range for Spearman rho row
  ymin <- min(
    layer_data(p_ppd, 1)$y,
    layer_data(p_psqm, 1)$y,
    na.rm = TRUE
  )
  shared_ylim <- coord_cartesian(ylim = c(ymin, 1))

  right_panel_theme <- theme(
    axis.title.y = element_blank(),
    axis.text.y = element_blank(),
    axis.ticks.y = element_blank()
  )

  labelled_2x2(
    list(
      p_ppd + shared_ylim,
      p_psqm + shared_ylim + right_panel_theme,
      s_ppd,
      s_psqm + theme(axis.title.y = element_blank())
    ),
    guides = "collect"
  ) &
    theme(legend.position = "none")
}

## Combined 2x2 static plot functions (patchwork)
## Panel order: LA/ppd top-left, LA/psqm top-right, Q/ppd bottom-left, Q/psqm bottom-right

plot_combined_kappa <- function(plots, n_quantiles) {
  all_plots <- list(
    plots$LA$ppd$kappa,
    plots$LA$psqm$kappa,
    plots$Q$ppd$kappa,
    plots$Q$psqm$kappa
  )
  all_x <- map(all_plots, \(p) layer_data(p, 1)$x) |> list_c()
  shared_xlim <- coord_cartesian(xlim = as_date(range(all_x, na.rm = TRUE)))

  labelled_2x2(
    list(
      plots$LA$ppd$kappa + shared_xlim,
      plots$LA$psqm$kappa + shared_xlim,
      plots$Q$ppd$kappa + shared_xlim,
      plots$Q$psqm$kappa + shared_xlim
    ),
    row_titles_2x2(n_quantiles),
    y_title = "log-odds",
    guides = "collect"
  )
}

# The row titles stand for the y axis (Local Authority or quantile)
plot_combined_mean_sd <- function(plots, n_quantiles) {
  labelled_2x2(
    list(
      plots$LA$ppd$mean_sd,
      plots$LA$psqm$mean_sd,
      plots$Q$ppd$mean_sd,
      plots$Q$psqm$mean_sd
    ),
    row_titles_2x2(n_quantiles),
    guides = "collect"
  ) &
    theme(legend.position = "bottom")
}

# PC1 with the row title on the left of each row, PC2 under each column
plot_combined_pca <- function(plots, n_quantiles) {
  labelled_2x2(
    list(
      plots$LA$ppd$pca,
      plots$LA$psqm$pca,
      plots$Q$ppd$pca + labs(x = "PC2"),
      plots$Q$psqm$pca + labs(x = "PC2")
    ),
    row_titles_2x2(n_quantiles),
    y_title = "PC1"
  ) &
    theme(legend.position = "none")
}


## 2x2 combined LA-only static plots: rows = the distribution of prices (top)
## and of annual log returns (bottom) by LA; columns = ppd (left) | psqm (right)
plot_combined_la_static_2x2 <- function(plots_la_static) {
  labelled_2x2(
    list(
      plots_la_static$ppd$cullen_frey_price,
      plots_la_static$psqm$cullen_frey_price,
      plots_la_static$ppd$cullen_frey_log_return,
      plots_la_static$psqm$cullen_frey_log_return
    ),
    row_titles = c("Prices", "Log returns"),
    y_title = "kurtosis",
    guides = "collect"
  ) &
    theme(legend.position = "bottom")
}

# Log return histogram (2x2: LA/ppd, LA/psqm, Q/ppd, Q/psqm)
# Shared symmetric x-axis so zero aligns across all panels
plot_combined_log_return_hist <- function(plots, n_quantiles) {
  all_medians <- list(
    plots$LA$ppd$monthly_median,
    plots$LA$psqm$monthly_median,
    plots$Q$ppd$monthly_median,
    plots$Q$psqm$monthly_median
  )
  max_abs <- max(map_dbl(all_medians, \(mm) {
    max(abs(mm$log_return), na.rm = TRUE)
  }))

  make_hist <- function(monthly_median, xlim) {
    lr <- monthly_median$log_return[!is.na(monthly_median$log_return)]
    desc <- descdist(lr, graph = FALSE)
    label <- paste0(
      "Skewness: ",
      round(desc$skewness, 2),
      "\nKurtosis: ",
      round(desc$kurtosis, 2)
    )

    ggplot(monthly_median, aes(x = log_return)) +
      geom_histogram(bins = 500) +
      annotate(
        "text",
        x = xlim,
        y = Inf,
        label = label,
        hjust = 1,
        vjust = 1.5,
        size = label_size
      ) +
      scale_x_continuous(labels = label_comma()) +
      scale_y_continuous(labels = label_comma()) +
      coord_cartesian(xlim = c(-xlim, xlim)) +
      labs(x = "Log return", y = "Count") +
      theme_paper()
  }

  labelled_2x2(
    list(
      make_hist(plots$LA$ppd$monthly_median, max_abs),
      make_hist(plots$LA$psqm$monthly_median, max_abs),
      make_hist(plots$Q$ppd$monthly_median, max_abs),
      make_hist(plots$Q$psqm$monthly_median, max_abs)
    ),
    row_titles_2x2(n_quantiles),
    y_title = "count"
  )
}

## Direction of growth-rank leadership in each base window, one row per cycle
## (tab:leadership_direction_values). Local Authorities are converted to their
## numeric position in the price ordering, which leadership_direction() needs.
## The ordering is set per window, by median price over the 12 months before
## the window starts: only prices known when it opens, so the ordering doesn't
## absorb the growth being tested, and doesn't move when the data are extended.
## The heat maps keep the single latest-year ordering of
## create_monthly_median(), since they span the whole sample.
## data: the transactions behind monthly_median, for the Local Authority
## ordering; unused for quantiles.
run_leadership_direction <- function(monthly_median, group_by_var, data = NULL) {
  if (group_by_var == "Local Authority") {
    stopifnot(
      "Local Authorities must not be binned into ntiles" = is.factor(
        monthly_median$`Local Authority`
      )
    )
  }

  base_windows |>
    map(\(window) {
      if (group_by_var == "Local Authority") {
        position <- data |>
          filter(
            `Date of Transfer` >= window[1] %m-% months(12),
            `Date of Transfer` < window[1]
          ) |>
          group_by(`Local Authority`) |>
          summarise(
            median_price = median(Price_inc_Stamp_Duty),
            .groups = "drop"
          ) |>
          mutate(position = rank(median_price, ties.method = "first"))
        monthly_median <- monthly_median |>
          mutate(
            `Local Authority` = position$position[
              match(as.character(`Local Authority`), position$`Local Authority`)
            ]
          )
      }
      leadership_direction(monthly_median, group_by_var, window)
    }) |>
    list_rbind(names_to = "cycle")
}

## Direction of growth-rank leadership: advection or diffusion?
## Diffusion is local too, so locality alone does not establish advection.
## The distinction is directional: a symmetric process moves growth-rank
## leadership up and down the price ordering with equal frequency.
## For each growth rank we take the segment holding it in successive months and
## record the signed displacement in the price ordering. Segments holding
## adjacent ranks are themselves price-adjacent, so individual transitions are
## not independent; we aggregate to one mean displacement per month and count
## the months in which it is downward. The base windows were chosen as downward
## traversals, so 50% is a lower benchmark rather than a null.
## id_col must be numeric in price order (Local Authority is converted in
## run_leadership_direction()). Returns a one-row tibble for the given window.
leadership_direction <- function(
  monthly_median,
  id_col = "quantile",
  window = base_windows[[1]],
  top_frac = 0.1
) {
  d <- monthly_median |>
    filter(
      !is.na(growth_rank),
      Date >= as.Date(window[1]),
      Date <= as.Date(window[2])
    )

  k <- ceiling(n_distinct(d[[id_col]]) * top_frac)

  monthly <- d |>
    filter(growth_rank <= k) |>
    dplyr::select(id = all_of(id_col), Date, growth_rank) |>
    arrange(growth_rank, Date) |>
    group_by(growth_rank) |>
    mutate(
      displacement = lead(id) - id,
      gap = as.numeric(lead(Date) - Date)
    ) |>
    ungroup() |>
    filter(!is.na(displacement), gap > 0, gap < 45) |>
    group_by(Date) |>
    summarise(
      mean_disp = mean(displacement),
      .groups = "drop"
    ) |>
    filter(mean_disp != 0)

  n_down <- sum(monthly$mean_disp < 0)

  tibble(
    window = paste(window, collapse = " to "),
    n_months = nrow(monthly),
    prop_down = n_down / nrow(monthly),
    median_disp = median(monthly$mean_disp)
  )
}

## ---- Heat maps ----
## Every heat map shares one look, set by the ridge field figure: tiles edge
## to edge on a regular monthly grid, no grid lines, years every five and a
## colour bar at the bottom. The 2x2s are labelled by heatmap_grid(): rows
## (Local Authority, quantile) on the left, columns (price, price per square
## metre) at the top; stacked heat maps label each panel on the left. Signed quantities (growth, the ridge) use ColorBrewer's
## RdBu, white at zero; growth ranks use plotly.js's RdBu, blue through grey
## to red, since a rank has no natural middle for white to mark.

# plotly.js's "RdBu" colour stops, for the growth-rank heat maps
plotly_rdbu <- c("#050AAC", "#6A89F7", "#BEBEBE", "#DCAA84", "#E6915A", "#B20A1C")
plotly_rdbu_values <- c(0, 0.35, 0.5, 0.6, 0.7, 1)

# Month as decimal years, centred on the month: a regular grid, so
# geom_raster() draws every tile edge to edge (Dates are unevenly spaced)
month_x <- function(date) year(date) + (month(date) - 0.5) / 12

heatmap_theme <- function() {
  theme_paper() +
    theme(
      panel.grid = element_blank(),
      axis.text.y = element_blank(),
      axis.title.x = element_blank(),
      strip.text = element_blank(),
      legend.position = "bottom",
      legend.key.width = unit(2.5, "cm"),
      legend.key.height = unit(0.25, "cm"),
      legend.title = element_text(vjust = 0.9),
      panel.spacing = unit(0.8, "lines")
    )
}

# The 2x2 layout of the faceted heat maps: rows Local Authority (top) and
# quantile (bottom), each labelled on the left as its y-axis title; columns
# price (left) and price per square metre (right), titled at the top
heatmap_grid <- function(n_quantiles) {
  list(
    facet_grid(
      rows = vars(grouping),
      cols = vars(dataset),
      scales = "free_y",
      switch = "y",
      labeller = labeller(
        grouping = row_titles_2x2(n_quantiles),
        dataset = column_titles_2x2
      )
    ),
    labs(y = NULL),
    theme(
      strip.placement = "outside",
      # Margins set explicitly: heatmap_theme() blanks strip.text, so the
      # titles inherit none and their descenders would be clipped
      strip.text.x = element_text(size = 11, margin = margin(4.4, 4.4, 4.4, 4.4)),
      strip.text.y.left = element_text(
        angle = 90,
        size = 11,
        margin = margin(4.4, 4.4, 4.4, 4.4)
      )
    )
  )
}

year_axis <- function(breaks = seq(2000, 2025, 5)) {
  scale_x_continuous(breaks = breaks, expand = c(0, 0))
}

# Growth rank 1 is the fastest-growing (red); the colour bar runs from the
# slowest (blue, left) to the fastest (red, right)
rank_fill <- function(n_quantiles) {
  scale_fill_gradientn(
    colours = plotly_rdbu,
    values = plotly_rdbu_values,
    transform = "reverse",
    breaks = if (n_quantiles <= 10) seq_len(n_quantiles) else seq(50, 300, 50),
    name = "Growth rank"
  )
}

# The four monthly medians of a run stacked in panel order, with each row's
# position in the price ordering (id, 1 = lowest-priced) and month (x)
heatmap_panels <- function(plots) {
  list(
    `LA ppd` = plots$LA$ppd$monthly_median,
    `LA psqm` = plots$LA$psqm$monthly_median,
    `Q ppd` = plots$Q$ppd$monthly_median,
    `Q psqm` = plots$Q$psqm$monthly_median
  ) |>
    imap(\(mm, panel) {
      id_col <- if (str_starts(panel, "LA")) "Local Authority" else "quantile"
      tibble(
        panel,
        grouping = word(panel, 1),
        dataset = word(panel, 2),
        Date = mm$Date,
        id = as.numeric(mm[[id_col]]),
        median_price = mm$median_price,
        log_return = mm$log_return,
        g = mm$`2x12-MA_log_return`
      )
    }) |>
    list_rbind() |>
    mutate(panel = fct_inorder(panel), x = month_x(Date))
}

## Growth (2x2): the 2x12-MA annual log return, clamped at ±30% to increase
## the contrast
plot_combined_growth <- function(plots, n_quantiles = 317) {
  heatmap_panels(plots) |>
    filter(!is.na(g)) |>
    mutate(g = pmin(pmax(g, -log_return_bound), log_return_bound)) |>
    ggplot(aes(x, id, fill = g)) +
    geom_raster() +
    year_axis() +
    scale_y_continuous(expand = c(0, 0)) +
    scale_fill_distiller(
      palette = "RdBu",
      direction = -1,
      limits = c(-log_return_bound, log_return_bound),
      breaks = c(
        -log_return_bound,
        -log_return_tick,
        0,
        log_return_tick,
        log_return_bound
      ),
      labels = c("-30%", "-15%", "0%", "15%", "30%"),
      name = "Log return"
    ) +
    heatmap_theme() +
    heatmap_grid(n_quantiles)
}

## Growth rank (2x2) of the 2x12-MA annual log return, ranked within each
## month. smoothed = FALSE ranks the annual log return itself ("growth rank -
## no smoothing"); reorder_la = TRUE re-orders the Local Authorities by median
## price every month, so that areas that gentrify move up the ordering
## ("growth rank - LA reorder")
plot_combined_rank <- function(
  plots,
  n_quantiles,
  smoothed = TRUE,
  reorder_la = FALSE
) {
  d <- heatmap_panels(plots)
  if (reorder_la) {
    d <- d |>
      group_by(panel, Date) |>
      mutate(
        id = if_else(
          str_starts(as.character(panel), "LA"),
          as.numeric(row_number(median_price)),
          id
        )
      ) |>
      ungroup()
  }

  d |>
    mutate(value = if (smoothed) g else log_return) |>
    filter(!is.na(value)) |>
    group_by(panel, Date) |>
    mutate(rank = row_number(desc(value))) |>
    ungroup() |>
    ggplot(aes(x, id, fill = rank)) +
    geom_raster() +
    year_axis() +
    scale_y_continuous(expand = c(0, 0)) +
    rank_fill(n_quantiles) +
    heatmap_theme() +
    heatmap_grid(n_quantiles)
}

## Annual log return of each row (top) and its growth rank (bottom), for one
## monthly median. Line colours are ggplot's default hue by row, as in the
## relative price index figure (1 = lowest-priced)
plot_log_return_rank <- function(
  monthly_median,
  n_quantiles,
  group_by_var = "quantile"
) {
  d <- monthly_median |>
    filter(!is.na(`2x12-MA_log_return`)) |>
    mutate(id = as.numeric(.data[[group_by_var]]), x = month_x(Date))
  x_limits <- range(d$x) + c(-0.5, 0.5) / 12
  rows_title <- case_when(
    group_by_var == "Local Authority" ~ "Local Authority",
    n_quantiles <= 10 ~ "Growth rank by decile",
    .default = "Quantile"
  )

  lines <- ggplot(d, aes(x, `2x12-MA_log_return`, colour = factor(id))) +
    geom_hline(yintercept = 0, linewidth = 0.3, colour = "grey50") +
    geom_line(linewidth = 0.6) +
    year_axis() +
    coord_cartesian(xlim = x_limits) +
    labs(x = NULL, y = "Annual log return", colour = "(1 = lowest decile)") +
    guides(colour = guide_legend(nrow = 1)) +
    theme_paper() +
    theme(axis.text.x = element_blank(), panel.grid.minor = element_blank())

  ranks <- ggplot(d, aes(x, id, fill = growth_rank)) +
    geom_raster() +
    year_axis() +
    scale_y_continuous(expand = c(0, 0)) +
    coord_cartesian(xlim = x_limits) +
    rank_fill(n_quantiles) +
    labs(y = rows_title) +
    heatmap_theme()

  (lines / ranks) +
    plot_layout(guides = "collect") &
    theme(legend.position = "bottom", legend.box = "vertical")
}

## Region and Property Type heat maps (quantile grouping)

# Regions in descending order of median price, and the subset of the main
# text's first-cycle figure
regions <- c(
  "London",
  "South East",
  "East of England",
  "South West",
  "West Midlands",
  "East Midlands",
  "Yorkshire and The Humber",
  "North West",
  "Wales",
  "North East"
)
regions_subset <- c(
  "London",
  "South East",
  "East Midlands",
  "North West",
  "North East"
)

property_types <- c("D", "S", "T", "F")

# Panel labels for the heat maps, short enough to sit vertically beside a
# tenth-height panel: compass directions abbreviated
category_labels <- c(
  London = "London",
  `South East` = "SE",
  `East of England` = "E England",
  `South West` = "SW",
  `West Midlands` = "W Mids",
  `East Midlands` = "E Mids",
  `Yorkshire and The Humber` = "Yorkshire",
  `North West` = "NW",
  Wales = "Wales",
  `North East` = "NE",
  D = "Detached",
  S = "Semi-detached",
  T = "Terraced",
  F = "Flats/maisonettes"
)

# Monthly medians within each category of filter_col ("Region" or
# "Property Type"), stacked, with category a factor in the given order
category_medians <- function(
  data,
  categories,
  filter_col,
  n_quantiles,
  ma_type = "symmetric"
) {
  categories |>
    set_names() |>
    map(\(category) {
      create_monthly_median(
        data,
        filter_col = filter_col,
        filter_val = category,
        group_by_var = "quantile",
        n_quantiles = n_quantiles,
        ma_type = ma_type
      )
    }) |>
    list_rbind(names_to = "category") |>
    mutate(category = factor(category, levels = categories))
}

# Growth rank within each category, one stacked panel per category in the
# order of its factor levels (top to bottom), each labelled on the left with
# its labels entry (by default the short category_labels) in place of a
# y-axis title; before (a date, exclusive) trims the period
plot_category_rank <- function(
  category_mm,
  n_quantiles,
  before = NULL,
  breaks = seq(2000, 2025, 5),
  labels = category_labels
) {
  d <- category_mm |> filter(!is.na(growth_rank))
  if (!is.null(before)) {
    d <- d |> filter(Date < before)
  }

  d |>
    mutate(x = month_x(Date)) |>
    ggplot(aes(x, quantile, fill = growth_rank)) +
    geom_raster() +
    facet_wrap(
      ~category,
      ncol = 1,
      scales = "free_y",
      strip.position = "left",
      labeller = as_labeller(labels)
    ) +
    year_axis(breaks) +
    scale_y_continuous(expand = c(0, 0)) +
    rank_fill(n_quantiles) +
    labs(y = NULL) +
    heatmap_theme() +
    theme(
      panel.spacing = unit(0.3, "lines"),
      strip.placement = "outside",
      strip.text.y.left = element_text(
        angle = 90,
        size = 11,
        margin = margin(4.4, 4.4, 4.4, 4.4)
      ),
      # Room on the right for a year label at the very end of the axis
      plot.margin = margin(5.5, 18, 5.5, 5.5)
    )
}

## Per-dataset analysis function
## static = TRUE produces mean/sd and PCA plots (only needed once, not repeated across ma_type runs)
## leadership = TRUE computes the direction of growth-rank leadership in the
## base windows (317 only in the paper)
## The heat maps are drawn in run_all() from the returned monthly_median
run_analysis <- function(
  data,
  group_by_var,
  n_quantiles = NULL,
  ma_type = "symmetric",
  static = TRUE,
  leadership = TRUE,
  price_xlim = NULL
) {
  monthly_median <-
    create_monthly_median(
      data,
      group_by_var = group_by_var,
      n_quantiles = n_quantiles,
      ma_type = ma_type
    )

  static_plots <- if (static) {
    analyse_static(data, monthly_median, group_by_var, price_xlim = price_xlim)
  } else {
    list(
      price_pdf = NULL,
      cullen_frey_year = NULL,
      mean_sd = NULL,
      pca = NULL,
      pca_k3 = NULL,
      map_median_price = NULL,
      map_kmeans = NULL,
      map_hclust = NULL,
      hclust_membership = NULL,
      spearman = NULL,
      rank_scatter = NULL
    )
  }

  leadership_direction <- if (leadership) {
    run_leadership_direction(
      monthly_median,
      group_by_var = group_by_var,
      data = data
    )
  }

  list(
    leadership_direction = leadership_direction,
    price_pdf = static_plots$price_pdf,
    cullen_frey_year = static_plots$cullen_frey_year,
    mean_sd = static_plots$mean_sd,
    pca = static_plots$pca,
    pca_k3 = static_plots$pca_k3,
    map_median_price = static_plots$map_median_price,
    map_kmeans = static_plots$map_kmeans,
    map_hclust = static_plots$map_hclust,
    hclust_membership = static_plots$hclust_membership,
    spearman = static_plots$spearman,
    rank_scatter = static_plots$rank_scatter,
    monthly_median = monthly_median
  )
}

## Log-logistic analysis function (quantile only)
## Fits a log-logistic model (log-price ~ log-odds) per month and plots results
## Accepts a pre-computed monthly_median to avoid recomputing create_monthly_median
## Returns list(log_odds = <ggplot>, parameters = <ggplot>) for assembly into 2x2
run_log_logistic <- function(monthly_median) {
  # Log-odds versus log-price
  monthly_median <-
    monthly_median |>
    mutate(
      Q = max(quantile),
      p = (quantile - 0.5) / Q,
      log_odds = qlogis(p),
      log_price = log(median_price)
    )

  selected_dates <- as_date(c(
    "2007-08-01",
    "2008-07-01",
    "2010-01-01",
    "2020-01-01"
  ))

  log_odds_plot <-
    monthly_median |>
    filter(Date %in% selected_dates) |>
    ggplot(aes(x = log_odds, y = log_price, colour = factor(Date))) +
    geom_point(size = 1) +
    geom_smooth(method = "lm", se = FALSE, linewidth = 1) +
    labs(
      # title = "Log-Price versus Log-Odds",
      x = "Log-odds",
      y = "Log-price",
      colour = NULL
    ) +
    theme_paper() +
    theme(legend.position = "bottom")

  # Parameters
  parameters <-
    monthly_median |>
    group_by(Date) |>
    summarise(
      model = list(lm(log_price ~ log_odds)),
      .groups = "drop"
    ) |>
    mutate(coefs = map(model, tidy), stats = map(model, glance)) |>
    unnest(stats) |>
    dplyr::select(Date, coefs, r.squared, adj.r.squared) |>
    unnest(coefs) |>
    dplyr::select(Date, term, estimate, std.error, r.squared, adj.r.squared) |>
    pivot_wider(names_from = term, values_from = c(estimate, std.error)) |>
    rename(
      ln_mu = `estimate_(Intercept)`,
      slope = estimate_log_odds,
      slope_se = std.error_log_odds
    ) |>
    mutate(
      mu = exp(ln_mu),
      slope_upper = slope + 2 * slope_se,
      slope_lower = slope - 2 * slope_se
    ) |>
    arrange(Date) |>
    drop_na()

  parameters_plot <-
    parameters |>
    ggplot(aes(x = Date, y = slope)) +
    geom_line() +
    geom_ribbon(
      aes(ymin = slope_lower, ymax = slope_upper),
      alpha = 0.5,
      fill = "grey"
    ) +
    geom_point(
      data = parameters |> filter(Date %in% selected_dates),
      aes(colour = factor(Date)),
      size = 2
    ) +
    labs(x = NULL, y = "Slope") +
    theme_paper() +
    guides(colour = "none")

  list(
    log_odds = log_odds_plot,
    parameters = parameters_plot,
    parameters_df = parameters
  )
}

## The growth ridge: masked-detrend estimator (317 quantiles)
## The ridge is the departure of the smoothed growth field from its
## instantaneous logistic (linear-in-z) fit. A fit to the whole distribution
## absorbs part of a passing ridge into its intercept and slope, so
## run_ridge_masked() refits the linear trend in z on the points away from the
## current peak, re-centring on the peak each time, and smooths the residual
## across quantiles (Nadaraya-Watson, Epanechnikov kernel): the ridge is
## measured against its flanks. This is the ridge of the paper: its field and
## profiles (plot_ridge_field(), plot_ridge_profiles()), and, tracked, its
## peak, the wave peak from which kappa is estimated (peak_series()). It is
## infeasible at decile resolution (see the guard in Ridge animation.R). Its
## ridge_df is trimmed to |z| <= z_max_abs (at z_max_abs = 5, quantiles 3-315:
## 313 of 317), so run_decile_capital_trace() takes the monthly median instead.

# Epanechnikov kernel. Used by the ridge estimator.
rw_kern <- function(u) ifelse(abs(u) <= 1, 0.75 * (1 - u^2), 0)

rw_nw_smooth <- function(x, y, h, grid) {
  vapply(
    grid,
    function(x0) {
      w <- rw_kern((x - x0) / h)
      sw <- sum(w)
      if (sw < 1e-8) NA_real_ else sum(w * y) / sw
    },
    numeric(1)
  )
}

## Half-maximum crossings either side of the peak; a side that never crosses
## inside the finite range is flagged as an edge (censored).
rw_half_crossings <- function(grid, e_hat, fin, i_pk) {
  i_lo <- min(fin)
  i_hi <- max(fin)
  peak <- e_hat[i_pk]
  edge_left <- edge_right <- TRUE
  z_l <- z_r <- NA_real_
  if (is.finite(peak) && peak > 0) {
    j <- i_pk
    while (j > i_lo && is.finite(e_hat[j - 1]) && e_hat[j - 1] > peak / 2) {
      j <- j - 1
    }
    if (j > i_lo && is.finite(e_hat[j - 1])) {
      f1 <- e_hat[j - 1]
      f2 <- e_hat[j]
      z_l <- grid[j - 1] + (peak / 2 - f1) / (f2 - f1) * (grid[j] - grid[j - 1])
      edge_left <- FALSE
    }
    j <- i_pk
    while (j < i_hi && is.finite(e_hat[j + 1]) && e_hat[j + 1] > peak / 2) {
      j <- j + 1
    }
    if (j < i_hi && is.finite(e_hat[j + 1])) {
      f1 <- e_hat[j]
      f2 <- e_hat[j + 1]
      z_r <- grid[j] + (peak / 2 - f1) / (f2 - f1) * (grid[j + 1] - grid[j])
      edge_right <- FALSE
    }
  }
  list(z_l = z_l, z_r = z_r, edge_left = edge_left, edge_right = edge_right)
}

## One month's masked detrend, smoothed profile, and width measures.
## z_prev restricts the peak search to a continuity window around the previous
## month's peak (NA = global search). Returns NULL if a smoothed profile
## cannot be formed; otherwise list(row = one-row tibble of measures and
## gates, detail = everything needed to draw the month).
ridge_month_fit <- function(
  z,
  g,
  bandwidth_z = 0.6,
  mask_halfwidth = 1.5, # initial / minimum mask half-width
  mask_mult = 2, # mask adapts to mask_mult x half-width at half max
  mask_max = 2.5, # cap on the adapted mask half-width
  detrend_iter = 4,
  n_grid = 200,
  z_prev = NA_real_,
  track_halfwidth = 1.2
) {
  n <- length(z)
  grid <- seq(min(z), max(z), length.out = n_grid)

  find_peak <- function(e_hat, fin) {
    cand <- fin
    if (is.finite(z_prev)) {
      cand2 <- fin[abs(grid[fin] - z_prev) <= track_halfwidth]
      if (length(cand2) >= 3) cand <- cand2
    }
    cand[which.max(e_hat[cand])]
  }

  # Masked linear detrend with an adaptive mask: estimate the drift +
  # reshaping line away from the bump; re-centre and re-size the mask on the
  # detected peak and repeat.
  mask <- rep(FALSE, n)
  a <- mean(g)
  b <- 0
  mh <- mask_halfwidth
  n_below <- n_above <- n
  for (it in seq_len(detrend_iter + 1)) {
    keep <- !mask
    if (any(mask)) {
      n_below <- sum(keep & z < min(z[mask]))
      n_above <- sum(keep & z > max(z[mask]))
    }
    if (sum(keep) < 4) {
      break
    }
    sdz <- sd(z[keep])
    if (!is.finite(sdz) || sdz == 0) {
      break
    }
    fit <- lm.fit(cbind(1, z[keep]), g[keep])
    a <- fit$coefficients[1]
    b <- fit$coefficients[2]
    e <- g - a - b * z
    e_hat <- rw_nw_smooth(z, e, bandwidth_z, grid)
    fin <- which(is.finite(e_hat))
    if (length(fin) < 10) {
      break
    }
    i_pk <- find_peak(e_hat, fin)
    cr <- rw_half_crossings(grid, e_hat, fin, i_pk)
    if (!cr$edge_left && !cr$edge_right) {
      hw <- (cr$z_r - cr$z_l) / 2
      mh <- min(mask_max, max(mask_halfwidth, mask_mult * hw))
    }
    mask <- abs(z - grid[i_pk]) <= mh
  }

  e <- g - a - b * z
  e_hat <- rw_nw_smooth(z, e, bandwidth_z, grid)
  fin <- which(is.finite(e_hat))
  if (length(fin) < 10) {
    return(NULL)
  }
  i_lo <- min(fin)
  i_hi <- max(fin)
  i_pk <- find_peak(e_hat, fin)
  peak <- e_hat[i_pk]
  z_pk <- grid[i_pk]

  # Per-point noise around the smoothed profile, the kernel-smoothing standard
  # error at the peak, and the noise-based SNR that is gated on. The structure
  # ratio (peak over the profile's MAD) is kept for reference.
  e_fit <- approx(grid[fin], e_hat[fin], xout = z, rule = 1)$y
  noise_sd <- sd(e - e_fit, na.rm = TRUE)
  w_pk <- rw_kern((z - z_pk) / bandwidth_z)
  n_eff <- if (sum(w_pk) > 0) sum(w_pk)^2 / sum(w_pk^2) else 1
  se_peak <- noise_sd / sqrt(max(1, n_eff))
  snr <- peak / se_peak
  peak_to_structure <- peak / stats::mad(e_hat[fin], na.rm = TRUE)

  peak_interior <-
    (z_pk > grid[i_lo] + bandwidth_z) && (z_pk < grid[i_hi] - bandwidth_z)

  cr <- rw_half_crossings(grid, e_hat, fin, i_pk)
  fwhm <- if (cr$edge_left || cr$edge_right) NA_real_ else cr$z_r - cr$z_l

  # Second moment of the positive lobe (region above 5% of peak around it);
  # censored if the region touches the end of the analysis window.
  thr <- 0.05 * peak
  jl <- i_pk
  while (jl > i_lo && is.finite(e_hat[jl - 1]) && e_hat[jl - 1] > thr) {
    jl <- jl - 1
  }
  jr <- i_pk
  while (jr < i_hi && is.finite(e_hat[jr + 1]) && e_hat[jr + 1] > thr) {
    jr <- jr + 1
  }
  mom_censored <- (jl == i_lo) || (jr == i_hi)
  sigma_mom <- NA_real_
  if (!mom_censored && peak > 0) {
    w <- pmax(e_hat[jl:jr], 0)
    zz <- grid[jl:jr]
    zc <- sum(w * zz) / sum(w)
    sigma_mom <- sqrt(sum(w * (zz - zc)^2) / sum(w))
  }

  list(
    row = tibble(
      z_peak = z_pk,
      amplitude = peak,
      snr = snr,
      peak_to_structure = peak_to_structure,
      fwhm = fwhm,
      sigma_fwhm = fwhm / (2 * sqrt(2 * log(2))), # Gaussian equivalent
      sigma_mom = sigma_mom,
      noise_sd = noise_sd,
      mask_halfwidth_used = mh,
      n_below = n_below,
      n_above = n_above,
      peak_interior = peak_interior,
      edge_left = cr$edge_left,
      edge_right = cr$edge_right,
      mom_censored = mom_censored
    ),
    detail = list(
      z = z,
      g = g,
      e = e,
      mask = mask,
      a = a,
      b = b,
      grid = grid[fin],
      e_hat = e_hat[fin],
      peak = peak,
      z_peak = z_pk,
      half = peak / 2,
      z_l = cr$z_l,
      z_r = cr$z_r
    )
  )
}

## Per-month ridge field r(q,t) via the masked detrend above, and its peak.
## Quantile grouping only, and 317-quantile in practice.
##
## track_peak restricts each month's peak search to a continuity window around
## the previous month's peak, which is what holds the estimator on the primary
## descending bump once the superposed second wave appears from ~2004.
##
## A month is censored when its peak lies within one bandwidth of the edge of
## the analysis window (peak_interior FALSE), or when it fails the ridge checks
## (ridge_ok FALSE): the peak must rise above the trend, and the quantiles
## within one bandwidth of it must be, on average, among the fastest-growing
## rank_max. Measured against the trend fitted to its flanks, a bend in the
## growth profile can read as a peak (fig:london_shoulder). uncensored combines
## the two, for the figures and the uncensored statistics; the main fits keep
## every month, censored ones at their peak.
##
## Returns:
##   ridge_df    one row per (Date, quantile) inside the analysis window
##   growth_df   the same months untrimmed; settings$Q comes from it
##   profiles_df one row per (Date, grid point): the smoothed profile
##   peak_df     one row per Date: peak position, width, gates, `usable`,
##               rank_at_peak, ridge_ok and uncensored
##   status      per-cycle and whole-span counts of months failing each gate
##   settings    the estimator settings, read by Ridge animation.R
run_ridge_masked <- function(
  monthly_median,
  z_max_abs = 5, # analysis window |z| <= z_max_abs
  bandwidth_z = 0.6, # NW bandwidth for the monthly profile, log-odds units
  mask_halfwidth = 1.5, # initial / minimum bump-mask half-width
  mask_mult = 2, # mask adapts to mask_mult x half-width at half max
  mask_max = 2.5, # cap on the adapted mask half-width
  detrend_iter = 4, # mask-and-refit iterations after the initial fit
  track_peak = FALSE, # see the note above; off = independent months
  track_halfwidth = 1.2,
  track_restarts = c(as_date("1995-01-01"), trough_month), # reset the track
  min_side_points = 4, # unmasked points required each side of the mask
  snr_gate = 5, # peak vs kernel-smoothing standard error at the peak
  rank_max = 0.6, # ridge check: the peak among the fastest-growing 60%
  min_points_month = 8, # skip months with fewer cross-sectional points
  n_grid = 200,
  cycle_windows = base_windows # for the gate-accounting table only
) {
  # Untrimmed growth field at each quantile's log-odds; months need at least
  # four quantiles
  growth_df <-
    monthly_median |>
    ungroup() |>
    filter(!is.na(`2x12-MA_log_return`)) |>
    mutate(
      Q = max(quantile),
      q = (quantile - 0.5) / Q,
      log_odds = qlogis(q),
      z = log_odds,
      g = `2x12-MA_log_return`
    ) |>
    group_by(Date) |>
    filter(n() >= 4) |>
    ungroup()

  # The analysis window. At 317 quantiles the outermost quantile lies 1.1 in
  # log-odds from its neighbour, more than the kernel bandwidth, so without the
  # window the smoothed profile there would rest on a single quantile.
  # z_max_abs = 5 keeps quantiles 3-315 (313 of 317).
  dat <- growth_df |> filter(is.finite(z), is.finite(g), abs(z) <= z_max_abs)

  # Panel resolution from the untrimmed field: the analysis window drops the
  # outermost quantiles (z_max_abs = 5 keeps quantiles 3-315, 313 of 317), so
  # Q is 317 while max(ridge_df$quantile) is 315
  Q <- max(growth_df$quantile)

  dates <- sort(unique(dat$Date))
  restarts <- sort(as_date(track_restarts))
  win_idx <- findInterval(dates, restarts)

  rows <- list()
  profs <- list()
  ridges <- list()
  z_prev <- NA_real_
  for (i in seq_along(dates)) {
    dte <- dates[i]
    if (i == 1 || win_idx[i] != win_idx[i - 1]) {
      z_prev <- NA_real_
    }
    d <- dat |> filter(Date == dte) |> arrange(quantile)
    if (nrow(d) < min_points_month) {
      next
    }
    out <- ridge_month_fit(
      d$z,
      d$g,
      bandwidth_z = bandwidth_z,
      mask_halfwidth = mask_halfwidth,
      mask_mult = mask_mult,
      mask_max = mask_max,
      detrend_iter = detrend_iter,
      n_grid = n_grid,
      z_prev = if (isTRUE(track_peak)) z_prev else NA_real_,
      track_halfwidth = track_halfwidth
    )
    if (is.null(out)) {
      next
    }
    dt <- out$detail
    ridges[[length(ridges) + 1]] <- tibble(
      Date = dte,
      quantile = d$quantile,
      growth_rank = d$growth_rank,
      z = dt$z,
      log_odds = dt$z, # same as z
      `2x12-MA_log_return` = d$`2x12-MA_log_return`,
      g = dt$g,
      ridge = dt$e, # masked-detrend residual at the data points
      mask = dt$mask
    )
    profs[[length(profs) + 1]] <- tibble(
      Date = dte,
      z_grid = dt$grid,
      e_hat = dt$e_hat
    )
    # For the ridge checks: the mean growth rank of the quantiles within one
    # bandwidth of the peak, as a share of the Q quantiles (small is fast)
    near_peak <- abs(d$z - out$row$z_peak) <= bandwidth_z
    rows[[length(rows) + 1]] <- bind_cols(
      tibble(Date = dte),
      out$row,
      tibble(rank_at_peak = mean(d$growth_rank[near_peak]) / Q)
    )
    if (is.finite(out$row$z_peak)) z_prev <- out$row$z_peak
  }
  if (length(rows) == 0) {
    stop("No monthly ridge profiles could be formed - check the input table.")
  }

  ridge_df <- bind_rows(ridges)
  profiles_df <- bind_rows(profs)

  # A month is usable when the whole bump is visible in the interior with a
  # trend fitted from both sides.
  peak_df <- bind_rows(rows) |>
    mutate(
      sides_ok = n_below >= min_side_points & n_above >= min_side_points,
      usable = peak_interior &
        !edge_left &
        !edge_right &
        sides_ok &
        snr >= snr_gate &
        is.finite(sigma_fwhm),
      # The ridge checks, and the censoring they share with the edge (see the
      # note above)
      ridge_ok = amplitude > 0 & rank_at_peak <= rank_max,
      uncensored = peak_interior & ridge_ok
    ) |>
    arrange(Date)

  # Gate accounting over the FULL span, not just the cycle windows: read this
  # first. The three edge-related counts moving together is the expected tail
  # censoring — the same months, with the bump only partly visible against the
  # window edge, whose long duration is the q(1-q) geometry of the quantile
  # mapping —
  # not a fault. A stretch losing its INTERIOR months to low_snr would be.
  status <- peak_df |>
    mutate(
      cycle = case_when(
        Date >= cycle_windows[[1]][1] & Date <= cycle_windows[[1]][2] ~ "1",
        Date >= cycle_windows[[2]][1] & Date <= cycle_windows[[2]][2] ~ "2",
        TRUE ~ "outside"
      )
    ) |>
    (\(d) bind_rows(d, mutate(d, cycle = "all")))() |>
    group_by(cycle) |>
    summarise(
      months = n(),
      usable = sum(usable),
      usable_pct = round(100 * sum(usable) / n(), 1),
      peak_at_edge = sum(!peak_interior),
      failed_ridge_check = sum(peak_interior & !ridge_ok),
      fwhm_censored = sum(edge_left | edge_right),
      low_snr = sum(snr < snr_gate, na.rm = TRUE),
      one_sided_detrend = sum(!sides_ok),
      .groups = "drop"
    )

  list(
    ridge_df = ridge_df,
    growth_df = growth_df,
    profiles_df = profiles_df,
    peak_df = peak_df,
    status = status,
    settings = list(
      Q = Q,
      z_max_abs = z_max_abs,
      bandwidth_z = bandwidth_z,
      mask_halfwidth = mask_halfwidth,
      mask_mult = mask_mult,
      mask_max = mask_max,
      detrend_iter = detrend_iter,
      snr_gate = snr_gate,
      rank_max = rank_max,
      track_peak = track_peak,
      track_halfwidth = track_halfwidth,
      track_restarts = restarts
    )
  )
}

## The ridge + tilt peak: each month's maximum of the growth field itself,
## kernel-smoothed as in run_ridge_masked() (same window, kernel, bandwidth and
## grid) but without the masked detrend, so it is the peak of the ridge plus the
## reshaping (tilt) term. The growth leader of Travelling wave animation.R:
## subtracting the value-weighted mean there does not move the maximum.
## Untracked. Returns one row per Date: z_peak, and peak_interior as in
## run_ridge_masked() (more than one bandwidth inside the grid). Drawn in
## fig:317_peak_measures.
ridge_tilt_peak <- function(
  monthly_median,
  z_max_abs = 5,
  bandwidth_z = 0.6,
  min_points_month = 8,
  n_grid = 200
) {
  monthly_median |>
    ungroup() |>
    filter(!is.na(`2x12-MA_log_return`)) |>
    mutate(
      z = qlogis((quantile - 0.5) / max(quantile)),
      g = `2x12-MA_log_return`
    ) |>
    filter(is.finite(z), is.finite(g), abs(z) <= z_max_abs) |>
    group_by(Date) |>
    filter(n() >= min_points_month) |>
    group_modify(\(d, key) {
      grid <- seq(min(d$z), max(d$z), length.out = n_grid)
      g_hat <- rw_nw_smooth(d$z, d$g, bandwidth_z, grid)
      fin <- which(is.finite(g_hat))
      z_pk <- grid[fin[which.max(g_hat[fin])]]
      tibble(
        z_peak = z_pk,
        peak_interior = z_pk > grid[min(fin)] + bandwidth_z &&
          z_pk < grid[max(fin)] - bandwidth_z
      )
    }) |>
    ungroup()
}

## The ridge peak against the fastest-growing 10%, per track (untracked and
## tracked, 317 quantiles): months, censored months, and the correlation with
## the fastest-growing 10% over interior (uncensored) months, over the full
## span and each base window. The fastest-growing 10% is run_kappa()'s mean
## position of the fastest-growing 10% of quantiles (its z_star column), so it
## is bounded at |z| <= 2.93 at 317 quantiles, and the correlations measure
## co-movement rather than level. wave_peak is run_kappa()$wave_peak on the
## same 317-quantile monthly_median. Quoted in the §8.3 text; the
## tracks are drawn in fig:317_peak_measures (plot_peak_measures()).
ridge_peak_comparison <- function(ridge_tracked, ridge_untracked, wave_peak) {
  cor_on <- function(d) {
    d <- filter(d, uncensored, is.finite(z_star), is.finite(z_peak))
    if (nrow(d) < 3) NA_real_ else cor(d$z_star, d$z_peak)
  }
  peak_tracks(ridge_tracked, ridge_untracked) |>
    left_join(dplyr::select(wave_peak, Date, z_star, cycle), by = "Date") |>
    group_by(series) |>
    group_modify(\(d, key) {
      tibble(
        months = nrow(d),
        censored_months = sum(!d$uncensored),
        cor_full = cor_on(d),
        cor_cycle_1 = cor_on(filter(d, cycle == 1L)),
        cor_cycle_2 = cor_on(filter(d, cycle == 2L))
      )
    }) |>
    ungroup()
}

## The bend that the ridge estimator reads as a peak at the end of the data
## (fig:london_shoulder): one month's growth profile, all regions and excluding
## London, each with the tracked estimator's trend fitted to its flanks
## (dashed: all regions; dotted: excluding London), the all-regions ridge peak,
## and the highest growth excluding London. Falling growth in London's top tail
## bends the profile, and the bend lies above the trend fitted to its flanks;
## with or without London, growth itself peaks near the lower edge, where the
## wave had reached. The ridge checks of run_ridge_masked() censor the month.
## ridge_result and ridge_ex_london are run_ridge_masked(track_peak =
## TRUE), on psqm and on psqm without London. month defaults to the last month
## of the ridge.
plot_london_shoulder <- function(
  ridge_result,
  ridge_ex_london,
  month = max(ridge_result$peak_df$Date)
) {
  lab_all <- "All regions"
  lab_ex_london <- "Excluding London"

  all <- ridge_result$ridge_df |> filter(Date == month) |> arrange(z)
  ex_london <- ridge_ex_london$ridge_df |> filter(Date == month) |> arrange(z)

  # The trends a + b z at the data points, and the all-regions ridge peak
  trend <- all |> transmute(z, g = g - ridge)
  trend_ex_london <- ex_london |> transmute(z, g = g - ridge)
  z_pk <- ridge_result$peak_df$z_peak[ridge_result$peak_df$Date == month]
  g_pk <- approx(all$z, all$g, z_pk)$y
  t_pk <- approx(trend$z, trend$g, z_pk)$y

  # The highest growth excluding London, and its trend; labelled above and to
  # the left, clear of the dashed trend
  hi <- slice_max(ex_london, g, n = 1, with_ties = FALSE)
  t_hi <- approx(trend_ex_london$z, trend_ex_london$g, hi$z)$y
  dy <- diff(range(all$g, ex_london$g))

  points <- bind_rows(
    mutate(all, series = lab_all),
    mutate(ex_london, series = lab_ex_london)
  ) |>
    mutate(series = factor(series, levels = c(lab_all, lab_ex_london)))

  ggplot(points, aes(z, g)) +
    geom_hline(yintercept = 0, colour = "grey60", linewidth = 0.3) +
    geom_line(data = trend, linetype = "dashed", colour = "grey20") +
    geom_line(data = trend_ex_london, linetype = "dotted", colour = "grey20") +
    annotate(
      "segment",
      x = z_pk,
      xend = z_pk,
      y = t_pk,
      yend = g_pk,
      colour = "black",
      linewidth = 0.8,
      arrow = arrow(length = unit(0.08, "in"), ends = "both")
    ) +
    annotate(
      "text",
      x = z_pk - 0.15,
      y = g_pk - 0.22 * (g_pk - t_pk),
      hjust = 1,
      label = "measured as ridge peak",
      size = label_size,
      colour = "black"
    ) +
    annotate(
      "segment",
      x = hi$z,
      xend = hi$z,
      y = t_hi,
      yend = hi$g,
      colour = "black",
      linewidth = 0.8,
      arrow = arrow(length = unit(0.08, "in"), ends = "both")
    ) +
    annotate(
      "text",
      x = hi$z - 0.15,
      y = hi$g + 0.02 * dy,
      hjust = 1,
      vjust = 0,
      label = "highest growth",
      size = label_size,
      colour = "black"
    ) +
    geom_point(aes(colour = series), size = 0.9) +
    guides(colour = guide_legend(override.aes = list(size = 2.5))) +
    labs(x = "Log-odds", y = "Annual log return", colour = NULL) +
    theme_paper() +
    theme(legend.position = "bottom")
}

# The relative price index by decile (fig:relative_price_index): each
# decile's share of value relative to its share at the start of the cycle,
# f/f0 = exp(C) of Table 1. Each quantile's cumulative growth, cumsum(g) / 12,
# where g is the unsmoothed annual log return, is the log of its growth factor
# since t0. The quantiles start at shares of value, f0 proportional to their
# price at t0 (equal numbers of transactions), and f = f0 * exp(cumsum(g) / 12),
# normalised. Normalising f absorbs the replicator's value-weighted mean
# growth, g_bar, so no mean is subtracted. Each decile's index is its summed f over its summed
# f0, so the value-weighted (t0 shares) mean across deciles is 1. The cumulative
# integral restarts at restart_dates (default trough_month, where the log returns
# turn positive again after the correction), because we take t0 within a cycle:
# integrating through the correction otherwise carries its deposit as a
# permanent level offset in every later month. Pass NULL for one unbroken
# series.
# monthly_median: create_monthly_median() output, quantile grouping.
run_decile_capital_trace <- function(
  monthly_median,
  restart_dates = trough_month,
  n_deciles = 10
) {
  growth_df <- monthly_median |> filter(!is.na(log_return))
  Q <- max(growth_df$quantile)
  breaks <- c(
    as_date("1995-01-01"),
    sort(restart_dates),
    as_date("2030-01-01")
  )

  # Cumulative growth by quantile since the window start, and its price there
  trace_df <- growth_df |>
    mutate(window = cut(Date, breaks = breaks, labels = FALSE)) |>
    group_by(quantile, window) |>
    arrange(Date, .by_group = TRUE) |>
    mutate(
      cum_growth = cumsum(log_return) / 12,
      price0 = first(median_price)
    ) |>
    ungroup() |>
    # Shares of value now (f) and at the window start (f0)
    group_by(Date) |>
    mutate(
      f = price0 * exp(cum_growth) / sum(price0 * exp(cum_growth)),
      f0 = price0 / sum(price0)
    ) |>
    ungroup() |>
    mutate(decile = ceiling(quantile * n_deciles / Q)) |>
    group_by(Date, decile) |>
    summarise(
      window = first(window),
      share = sum(f),
      share0 = sum(f0),
      .groups = "drop"
    ) |>
    mutate(rel_density = share / share0)

  trace_plot <- trace_df |>
    ggplot(aes(x = Date, y = rel_density, colour = factor(decile))) +
    geom_hline(yintercept = 1, linetype = "dashed", colour = "grey50") +
    geom_line(aes(group = interaction(decile, window))) +
    five_year_axis() +
    labs(
      x = NULL,
      y = "Relative price index (value-weighted mean = 1)",
      colour = "(1 = lowest decile)"
    ) +
    theme_paper() +
    theme(
      legend.position = "bottom",
      legend.direction = "horizontal",
      legend.box = "horizontal"
    ) +
    guides(
      colour = guide_legend(nrow = 1),
      size = "none",
      alpha = "none"
    )

  list(trace_plot = trace_plot, trace_df = trace_df)
}

## The 2008 correction by group: the low of the smoothed annual log return
## between from and to, and its month, and the first month in which it was
## negative. §5.2 quotes the decile run's.
correction_2008 <- function(
  monthly_median,
  from = as_date("2007-01-01"),
  to = as_date("2009-12-01")
) {
  monthly_median |>
    filter(Date >= from, Date <= to, !is.na(`2x12-MA_log_return`)) |>
    group_by(quantile) |>
    summarise(
      low = min(`2x12-MA_log_return`),
      low_month = Date[which.min(`2x12-MA_log_return`)],
      first_negative = min(Date[`2x12-MA_log_return` < 0]),
      .groups = "drop"
    )
}

## The trough after a correction: the first month in which any group's
## smoothed annual log return was positive again after the correction began
## (the first month from `from` in which every group's was negative), the
## groups positive then and the highest return. §2 dates the second cycle from
## the decile run's; the code restarts the cycle at trough_month, set near the
## top, and paper_values_deciles() prints whether the two agree. If an update
## to the data moves the trough, change trough_month (and the paper).
cycle_trough <- function(monthly_median, from = as_date("2007-01-01")) {
  by_month <- monthly_median |>
    filter(Date >= from, !is.na(`2x12-MA_log_return`)) |>
    group_by(Date) |>
    summarise(
      all_negative = all(`2x12-MA_log_return` < 0),
      n_positive = sum(`2x12-MA_log_return` > 0),
      groups_positive = paste(
        quantile[`2x12-MA_log_return` > 0],
        collapse = ", "
      ),
      high = max(`2x12-MA_log_return`),
      .groups = "drop"
    )
  if (!any(by_month$all_negative)) {
    return(tibble(correction_from = as_date(NA), trough = as_date(NA)))
  }
  correction_from <- min(by_month$Date[by_month$all_negative])
  by_month |>
    filter(Date > correction_from, n_positive > 0) |>
    slice_min(Date, n = 1) |>
    transmute(
      correction_from = correction_from,
      trough = Date,
      groups_positive,
      high
    )
}

## A fall in every group: the first and last of the months between from and to
## in which every group's smoothed annual log return was negative, their
## number, and the deepest low over them, with its group and month. §5.1
## quotes the decile run's for 2023.
fall_all_negative <- function(
  monthly_median,
  from = as_date("2023-01-01"),
  to = as_date("2024-12-01")
) {
  falls <- monthly_median |>
    filter(Date >= from, Date <= to, !is.na(`2x12-MA_log_return`)) |>
    group_by(Date) |>
    summarise(
      all_negative = all(`2x12-MA_log_return` < 0),
      low = min(`2x12-MA_log_return`),
      low_group = quantile[which.min(`2x12-MA_log_return`)],
      .groups = "drop"
    ) |>
    filter(all_negative)
  # At 317 quantiles no month in 2023 has every group negative
  if (nrow(falls) == 0) {
    return(tibble(months = 0L))
  }
  falls |>
    summarise(
      first_month = min(Date),
      last_month = max(Date),
      months = n(),
      low_month = Date[which.min(low)],
      low_group = low_group[which.min(low)],
      low = min(low)
    )
}

## Late registration of new builds (§8.1): Land Registry registers new-build
## sales later than other sales, so they are nearly missing from the latest
## months. Their share of sales in the latest year of data and over
## base_years; and, against the same groups without new builds, the shortfall
## of the latest month's smoothed annual log return in the lowest n_low groups
## (in percentage points), whether the lowest group grows fastest with and
## without them, the first month of the final run of months in which the
## growth ranks differ, and the groups whose ranks change from then on.
## data: the transactions behind monthly_median, with Old/New ("Y" = new build).
## monthly_median: create_monthly_median() output, quantile grouping.
new_build_lag <- function(
  data,
  monthly_median,
  n_quantiles,
  ma_type = "symmetric",
  base_years = 2018:2022,
  n_low = 3
) {
  latest_month <- max(monthly_median$Date)
  new_share <- function(years) {
    data |>
      filter(year(`Date of Transfer`) %in% years) |>
      summarise(share = mean(`Old/New` == "Y")) |>
      pull(share)
  }

  without_new <- create_monthly_median(
    data,
    filter_col = "Old/New",
    filter_val = "N",
    group_by_var = "quantile",
    n_quantiles = n_quantiles,
    ma_type = ma_type
  )
  compared <- monthly_median |>
    dplyr::select(quantile, Date, with = `2x12-MA_log_return`, rank_with = growth_rank) |>
    inner_join(
      without_new |>
        dplyr::select(quantile, Date, without = `2x12-MA_log_return`, rank_without = growth_rank),
      join_by(quantile, Date)
    ) |>
    filter(!is.na(with), !is.na(without))

  by_month <- compared |>
    summarise(differs = any(rank_with != rank_without), .by = Date)
  last_same <- max(by_month$Date[!by_month$differs])
  differs_from <- first(sort(by_month$Date[by_month$Date > last_same]), default = as_date(NA))

  latest <- compared |> filter(Date == latest_month)
  shortfall <- latest |>
    filter(quantile <= n_low) |>
    mutate(shortfall = (without - with) * 100) |>
    pull(shortfall)
  lowest <- latest |> filter(quantile == 1)

  tibble(
    latest_year = year(latest_month),
    new_share_latest_year = new_share(year(latest_month)),
    new_share_base_years = new_share(base_years),
    latest_month = latest_month,
    shortfall_lowest_groups_from = min(shortfall),
    shortfall_lowest_groups_to = max(shortfall),
    lowest_fastest_with = lowest$rank_with == 1,
    lowest_fastest_without = lowest$rank_without == 1,
    ranks_differ_from = differs_from,
    groups_moved = compared |>
      filter(Date >= differs_from, rank_with != rank_without) |>
      distinct(quantile) |>
      arrange(quantile) |>
      pull(quantile) |>
      str_flatten_comma()
  )
}

## Kappa from the fastest-growing 10%: its mean quantile position and log-odds
## each month (columns q_star and z_star), with linear fits per cycle
run_kappa <- function(monthly_median, group_by_var) {
  wave_peak_base <- monthly_median |>
    filter(!is.na(`2x12-MA_log_return`)) |>
    group_by(Date)

  if (group_by_var == "quantile") {
    wave_peak <- wave_peak_base |>
      summarise(
        n_groups = max(quantile),
        q_star = mean(quantile[growth_rank <= ceiling(n_groups * 0.1)] - 0.5) /
          n_groups,
        .groups = "drop"
      )
  } else {
    wave_peak <- wave_peak_base |>
      mutate(position = row_number(median_price)) |>
      summarise(
        n_groups = n_distinct(`Local Authority`),
        q_star = mean(position[growth_rank <= ceiling(n_groups * 0.1)] - 0.5) /
          n_groups,
        .groups = "drop"
      )
  }

  wave_peak <- wave_peak |>
    mutate(
      z_star = log(q_star / (1 - q_star)),
      cycle = label_cycle(Date)
    )

  statistics <- peak_statistics(wave_peak)

  kappa_plot <- wave_peak |>
    filter(!is.na(cycle), q_star < 1) |>
    ggplot(aes(x = Date, y = z_star, colour = paste("Cycle", cycle))) +
    # The legend shows the fitted lines only
    geom_point(alpha = 0.4, size = 1, show.legend = FALSE) +
    geom_smooth(method = "lm", se = FALSE, linewidth = 0.8) +
    labs(x = NULL, y = "Log-odds", colour = NULL) +
    theme_paper() +
    theme(legend.position = "bottom")

  list(
    kappa = kappa_plot,
    kappa_estimates = statistics$kappa_estimates,
    tau_results = statistics$tau_results,
    wave_peak = wave_peak
  )
}

## Base-window statistics of a peak series with a cycle column (run_kappa()'s
## wave_peak, or peak_series()): kappa per cycle (OLS slope; negative for a
## descending peak) and Kendall's tau between the peak position and time, a
## descriptive measure of within-cycle monotonicity.
peak_statistics <- function(series) {
  in_windows <- series |> filter(!is.na(cycle), is.finite(z_star))

  kappa_estimates <- in_windows |>
    group_by(cycle) |>
    group_modify(~ fit_kappa(.x)) |>
    ungroup()

  tau_results <- in_windows |>
    group_by(cycle) |>
    summarise(
      tau = cor(as.numeric(Date), z_star, method = "kendall"),
      .groups = "drop"
    )

  list(
    kappa_estimates = kappa_estimates,
    tau_results = tau_results
  )
}

## Kappa over a grid of windows: start ±12 months × length ±6 months around the
## base windows, applied identically to both cycles (325 window pairs).
## wave_peak: a peak series from peak_series() (the tracked ridge peak of the
## main text) or zstar_series(); interior_only drops censored months before
## each kappa fit.
## Returns list(
##   kappa_segments = <one row per window pair, from try_kappa()>,
##   wave_peak_trajectories = <per cycle: over all fitted windows, the share
##     with R^2 >= kappa_r2 and the minimum and maximum R^2; over the windows
##     with R^2 >= kappa_r2 in both cycles, their number and the kappa median
##     and IQR>,
##   paired_comparison = <one row: the window pairs in which kappa_2 < kappa_1,
##     of all fitted pairs and of those with R^2 >= kappa_r2 in both cycles>)
run_kappa_detailed <- function(
  wave_peak,
  interior_only = FALSE,
  windows = base_windows
) {
  base_len_months <- as.integer(
    interval(windows[[1]][1], windows[[1]][2]) %/% months(1)
  )

  kappa_segments <-
    tidyr::crossing(
      delta_start = -12L:12L,
      delta_len = -6L:6L
    ) |>
    pmap(\(delta_start, delta_len) {
      try_kappa(
        wp = wave_peak,
        c1_start = windows[[1]][1] %m+% months(delta_start),
        c2_start = windows[[2]][1] %m+% months(delta_start),
        len_months = base_len_months + delta_len,
        interior_only = interior_only
      ) |>
        mutate(delta_start, delta_len, .before = 1)
    }) |>
    list_rbind()

  # The pass rate and R^2 range over every fitted window; kappa's median and
  # IQR over the windows that pass in both cycles
  wave_peak_trajectories <- kappa_segments |>
    kappa_grid_long() |>
    group_by(cycle) |>
    summarise(
      n_windows = n(),
      pass_r2 = mean(r_sq >= kappa_r2),
      min_r2 = min(r_sq),
      max_r2 = max(r_sq),
      n_windows_r2 = sum(r_sq_min >= kappa_r2),
      med = median(kappa[r_sq_min >= kappa_r2]),
      q25 = quantile(kappa[r_sq_min >= kappa_r2], 0.25),
      q75 = quantile(kappa[r_sq_min >= kappa_r2], 0.75),
      .groups = "drop"
    )

  # Both cycles in a row share delta_start and delta_len, so each row is one
  # paired comparison. kappa is the descent rate, so kappa_2 < kappa_1 means
  # the second cycle descends more slowly.
  paired_comparison <- kappa_segments |>
    filter(!is.na(kappa_1), !is.na(kappa_2)) |>
    mutate(r2_ok = r_sq_1 >= kappa_r2 & r_sq_2 >= kappa_r2) |>
    summarise(
      n_pairs = n(),
      n_lower = sum(kappa_2 < kappa_1),
      share = n_lower / n_pairs,
      n_pairs_r2 = sum(r2_ok),
      n_lower_r2 = sum(r2_ok & kappa_2 < kappa_1)
    )

  list(
    kappa_segments = kappa_segments,
    wave_peak_trajectories = wave_peak_trajectories,
    paired_comparison = paired_comparison
  )
}

## kappa_segments in long form: one row per window pair and cycle, fitted
## windows only
kappa_grid_long <- function(kappa_segments) {
  kappa_segments |>
    pivot_longer(
      cols = c(kappa_1, kappa_2, r_sq_1, r_sq_2),
      names_to = c(".value", "cycle"),
      names_pattern = "^(kappa|r_sq)_(1|2)$"
    ) |>
    filter(!is.na(kappa))
}

## Kappa across the 325-window grid: one column per peak measure, one panel
## per cycle. Each point is one window, open where R^2 < kappa_r2, as the
## legend shows; the boxes are over the windows with R^2 >= kappa_r2 in both
## cycles, as in wave_peak_trajectories; the columns are named on the x axis,
## the names wrapped so that four columns per panel fit.
## grids: named list of run_kappa_detailed() results, in column order.
## colours, labels: named vectors, one colour and one column label per name.
plot_kappa_grid <- function(grids, colours, labels = set_names(names(grids))) {
  d <- grids |>
    map(\(g) kappa_grid_long(g$kappa_segments)) |>
    list_rbind(names_to = "measure") |>
    mutate(
      measure = factor(measure, levels = names(grids)),
      cycle = paste("Cycle", cycle),
      r2_ok = r_sq >= kappa_r2
    )

  ggplot(d, aes(x = measure, y = kappa)) +
    geom_point(
      aes(colour = measure, shape = r2_ok),
      position = position_jitter(width = 0.25, height = 0, seed = 1),
      size = 0.9,
      alpha = 0.45
    ) +
    geom_boxplot(
      data = filter(d, r_sq_min >= kappa_r2),
      outlier.shape = NA,
      fill = NA,
      width = 0.55,
      linewidth = 0.4,
      colour = "black"
    ) +
    facet_wrap(~cycle) +
    scale_x_discrete(labels = \(x) str_wrap(labels[x], width = 15)) +
    scale_colour_manual(values = colours, guide = "none") +
    scale_shape_manual(
      values = c(`TRUE` = 16, `FALSE` = 1),
      breaks = c(TRUE, FALSE),
      labels = parse(text = paste("R^2", c(">=", "<"), kappa_r2)),
      guide = guide_legend(
        override.aes = list(alpha = 1, size = 2, colour = "black")
      )
    ) +
    labs(x = NULL, y = "Kappa (log-odds per year)", shape = NULL) +
    theme_paper() +
    theme(
      # The measure names label the columns: 11 pt, as the panel labels
      # (rel() here would scale axis.text's 8.8 pt)
      axis.text.x = element_text(size = 11),
      legend.position = "bottom",
      panel.grid.minor = element_blank()
    )
}

## The ridge peak tracks in long form, for plot_peak_measures() and
## ridge_peak_comparison(): one row per month and track, z_interior NA where
## the peak is censored. The tracked level comes last, so that it draws over
## the untracked peak where the two coincide.
peak_tracks <- function(ridge_tracked, ridge_untracked) {
  bind_rows(
    untracked = ridge_untracked$peak_df,
    tracked = ridge_tracked$peak_df,
    .id = "series"
  ) |>
    mutate(
      series = factor(
        if_else(
          series == "tracked",
          peak_labels[["tracked"]],
          peak_labels[["untracked"]]
        ),
        levels = unname(peak_labels[c("untracked", "tracked")])
      ),
      z_interior = if_else(uncensored, z_peak, NA_real_)
    )
}

## The ridge field's colour bound: the 98th percentile of |profile|, rounded up
## to the next 0.02. Shared by plot_ridge_field() and ridge_animation_frame()
## (Ridge animation.R), whose profile bars are filled on the field's colour
## scale.
ridge_field_bound <- function(e_hat) {
  bound <- stats::quantile(abs(e_hat), 0.98, na.rm = TRUE)
  ceiling(unname(bound) / 0.02) * 0.02
}

## The ridge field at full resolution with its peak (fig:ridge_tracked): each
## month's kernel-smoothed masked-detrend profile (profiles_df of
## run_ridge_masked()) as a heat map over log-odds, red above trend and blue
## below, on a colour scale centred on zero and clipped at the 98th percentile
## of |profile|, rounded up to the next 0.02 so the colour bar is labelled end
## to end. The peak line is black, not the tracked red of peak_colours, which
## would be lost in the field, and faint where censored (at the edge, or by the
## ridge checks); dotted vertical lines mark the base windows. The legend has
## the colour bar and the peak line, named for the track (tracked or not).
plot_ridge_field <- function(ridge_result, windows = base_windows) {
  profiles <- ridge_result$profiles_df
  peaks <- ridge_result$peak_df |>
    mutate(z_interior = if_else(uncensored, z_peak, NA_real_))
  bound <- ridge_field_bound(profiles$e_hat)
  peak_label <- peak_labels[[
    if (isTRUE(ridge_result$settings$track_peak)) "tracked" else "untracked"
  ]]

  ggplot(profiles, aes(x = Date, y = z_grid)) +
    # One tile per month; width in days covers the longest month
    geom_tile(aes(fill = e_hat), width = 32) +
    geom_vline(
      xintercept = list_c(unname(windows)),
      linetype = "dotted",
      linewidth = 0.5,
      colour = "grey15"
    ) +
    geom_line(
      data = peaks,
      aes(y = z_peak),
      colour = "black",
      alpha = 0.25,
      linewidth = 0.4
    ) +
    geom_line(
      data = peaks,
      aes(y = z_interior, colour = peak_label),
      linewidth = 0.5,
      na.rm = TRUE
    ) +
    scale_fill_distiller(
      palette = "RdBu",
      direction = -1,
      limits = c(-bound, bound),
      # Ends and quarter points, as on the growth heat map's colour bar
      breaks = bound * c(-1, -0.5, 0, 0.5, 1),
      oob = scales::squish,
      name = expression("Ridge: growth residual (Year"^-1 * ")"),
      guide = guide_colourbar(order = 1)
    ) +
    # The peak line's key at the default size, not the colour bar's
    scale_colour_manual(
      values = set_names("black", peak_label),
      name = NULL,
      guide = guide_legend(
        order = 2,
        theme = theme(
          legend.key.width = unit(1.2, "lines"),
          legend.key.height = unit(1.2, "lines")
        )
      )
    ) +
    five_year_axis(expand = c(0, 0)) +
    scale_y_continuous(breaks = seq(-4, 4, 2), expand = c(0, 0)) +
    labs(x = NULL, y = "Log-odds") +
    theme_paper() +
    # The colour bar of heatmap_theme(); the right margin keeps the taller
    # (superscripted) title clear of the first label
    theme(
      legend.position = "bottom",
      legend.key.width = unit(2.5, "cm"),
      legend.key.height = unit(0.25, "cm"),
      legend.title = element_text(vjust = 0.9, margin = margin(r = 14)),
      panel.grid = element_blank()
    )
}

## The wave peak measures over the sample (fig:317_peak_measures), in
## peak_colours: the fastest-growing 10%, run_kappa()'s mean position of the
## fastest-growing 10% of quantiles (wave_peak = run_kappa()$wave_peak, so
## |z| <= 2.93), the ridge +
## tilt peak (ridge_tilt = ridge_tilt_peak()), and the ridge peak of
## run_ridge_masked(), tracked and untracked (317 quantiles).
## Each of the last three is faint in its censored months (the ridge + tilt at
## the edge of the retained range only) and solid elsewhere; the
## fastest-growing 10% is drawn last, over them. Dotted
## vertical lines mark the base windows, as in fig:ridge_tracked.
plot_peak_measures <- function(
  ridge_tracked,
  ridge_untracked,
  wave_peak,
  ridge_tilt,
  windows = base_windows
) {
  # The ridge + tilt peak first, so the ridge peaks draw over it; it is
  # censored at the edge only
  peaks <- bind_rows(
    mutate(
      ridge_tilt,
      series = peak_labels[["ridge_tilt"]],
      uncensored = peak_interior
    ),
    peak_tracks(ridge_tracked, ridge_untracked) |>
      mutate(series = as.character(series))
  ) |>
    mutate(
      series = factor(
        series,
        levels = unname(peak_labels[c("ridge_tilt", "untracked", "tracked")])
      ),
      z_interior = if_else(uncensored, z_peak, NA_real_)
    )
  measures <- c("zstar", "ridge_tilt", "tracked", "untracked") # legend order

  ggplot(peaks, aes(x = Date)) +
    geom_hline(yintercept = 0, linewidth = 0.3, colour = "grey70") +
    geom_vline(
      xintercept = list_c(unname(windows)),
      linetype = "dotted",
      linewidth = 0.5,
      colour = "grey15"
    ) +
    # Censored months faint: the whole track, then the interior months over it
    geom_line(
      aes(y = z_peak, colour = series),
      alpha = 0.3,
      linewidth = 0.6,
      show.legend = FALSE
    ) +
    geom_line(
      aes(y = z_interior, colour = series),
      linewidth = 0.6,
      na.rm = TRUE
    ) +
    geom_line(
      data = wave_peak,
      aes(y = z_star, colour = peak_labels[["zstar"]]),
      linewidth = 0.5
    ) +
    scale_colour_manual(
      values = set_names(peak_colours[measures], peak_labels[measures]),
      breaks = unname(peak_labels[measures])
    ) +
    five_year_axis() +
    labs(x = NULL, y = "Log-odds", colour = NULL) +
    theme_paper() +
    theme(legend.position = "bottom") +
    guides(colour = guide_legend(nrow = 1))
}

## The ridge at selected dates: each month's masked-detrend residual at the
## retained quantiles (points), its kernel-smoothed profile (line) and the
## detected peak (large point, open where censored). Drawn for the tracked
## ridge (fig:ridges), so the peak is the tracked one.
plot_ridge_profiles <- function(
  ridge_result,
  dates = as_date(c("2001-01-01", "2003-01-01", "2005-01-01", "2007-01-01"))
) {
  date_levels <- as.character(dates)
  pal <- set_names(hue_pal()(length(dates)), date_levels)
  at_dates <- \(d) {
    d |>
      filter(Date %in% dates) |>
      mutate(date = factor(as.character(Date), levels = date_levels))
  }
  pts <- at_dates(ridge_result$ridge_df)
  prof <- at_dates(ridge_result$profiles_df)
  pk <- at_dates(ridge_result$peak_df)

  ggplot() +
    geom_hline(yintercept = 0, linewidth = 0.3, colour = "grey70") +
    geom_point(
      data = pts,
      aes(x = z, y = ridge, colour = date),
      size = 0.6,
      alpha = 0.4
    ) +
    geom_line(
      data = prof,
      aes(x = z_grid, y = e_hat, colour = date),
      linewidth = 0.9
    ) +
    geom_point(
      data = filter(pk, uncensored),
      aes(x = z_peak, y = amplitude, fill = date),
      shape = 21,
      colour = "white",
      stroke = 1,
      size = 3.2,
      show.legend = FALSE
    ) +
    geom_point(
      data = filter(pk, !uncensored),
      aes(x = z_peak, y = amplitude, colour = date),
      shape = 21,
      fill = "white",
      stroke = 1.2,
      size = 3.2,
      show.legend = FALSE
    ) +
    scale_colour_manual(values = pal) +
    scale_fill_manual(values = pal, guide = "none") +
    labs(
      x = "Log-odds",
      y = expression("Ridge: growth residual (Year"^-1 * ")"),
      colour = NULL
    ) +
    theme_paper() +
    theme(legend.position = "bottom")
}

## Sensitivity of the tracked ridge peak to the tracking settings. Re-runs
## run_ridge_masked() for each alternative half-width and each alternative set
## of restarts, and reports kappa per cycle over the base windows (censored
## months included)
## and the agreement with the main track over the full period: the
## correlation, and the months in which the peak differs by more than 0.1.
## reference: the main tracked run, reported in the first row.
run_tracking_sensitivity <- function(
  monthly_median,
  reference,
  halfwidths = c(0.3, 0.6, 0.9, 1.5, 1.8, 2.4, 3.0),
  restart_sets = list(
    `No restart in 2009` = as_date("1995-01-01")
  ),
  windows = base_windows
) {
  settings <- reference$settings
  variants <- c(
    map(halfwidths, \(h) {
      list(track_halfwidth = h, track_restarts = settings$track_restarts)
    }) |>
      set_names(paste("Half-width", halfwidths)),
    map(restart_sets, \(r) {
      list(track_halfwidth = settings$track_halfwidth, track_restarts = r)
    })
  )
  main <- reference$peak_df |> dplyr::select(Date, z_main = z_peak)

  summarise_run <- function(run, variant) {
    fits <- peak_series(run, windows = windows) |>
      label_and_fit(
        windows[[1]][1],
        windows[[1]][2],
        windows[[2]][1],
        windows[[2]][2]
      )
    agree <- run$peak_df |> inner_join(main, by = "Date")
    tibble(
      variant,
      kappa_1 = -fits$kappa[fits$cycle == 1],
      kappa_2 = -fits$kappa[fits$cycle == 2],
      cor_main = cor(agree$z_peak, agree$z_main),
      months_differ = sum(abs(agree$z_peak - agree$z_main) > 0.1)
    )
  }

  alternatives <- variants |>
    imap(\(v, name) {
      run_ridge_masked(
        monthly_median,
        z_max_abs = settings$z_max_abs,
        bandwidth_z = settings$bandwidth_z,
        track_peak = TRUE,
        track_halfwidth = v$track_halfwidth,
        track_restarts = v$track_restarts
      ) |>
        summarise_run(name)
    }) |>
    list_rbind()

  bind_rows(
    summarise_run(
      reference,
      paste("Half-width", settings$track_halfwidth, "(main)")
    ),
    alternatives
  )
}

## Combined 2x1: Cullen-Frey by year; top = ppd, bottom = psqm, each row
## labelled on the left with its dataset and the y axis, as in labelled_2x2()
plot_combined_cullen_frey <- function(plots) {
  wrap_plots(
    plots$LA$ppd$cullen_frey_year +
      labs(y = paste0(column_titles_2x2[["ppd"]], ", kurtosis")),
    plots$LA$psqm$cullen_frey_year +
      labs(y = paste0(column_titles_2x2[["psqm"]], ", kurtosis")),
    nrow = 2,
    guides = "collect"
  ) &
    theme(legend.position = "bottom")
}

## Combined 2x2 log-logistic plot (patchwork)
## Top row: log-odds vs log-price; bottom row: slope parameter; left: ppd, right: psqm
plot_combined_log_logistic <- function(plots_Q) {
  # Suppress y-axis label on right-hand panels (already shown on left)
  right_panel_theme <- theme(axis.title.y = element_blank())

  labelled_2x2(
    list(
      plots_Q$ppd$log_odds,
      plots_Q$psqm$log_odds + right_panel_theme,
      plots_Q$ppd$parameters,
      plots_Q$psqm$parameters + right_panel_theme
    ),
    guides = "collect"
  ) &
    theme(legend.position = "bottom")
}

## Print a patchwork (or any ggplot) safely: if the RStudio Plots pane is too small,
## fall back to a sized PNG written to a temp file and displayed via browseURL / file.show.
## width/height are in inches (passed to png()).
## file: also save the ggplot/patchwork to dir at graph_px; dir selects the
## folder (graph_dir or graph_dir_geographic);
## portrait = TRUE swaps graph_px for the single maps.
## Collected patchwork legends always go at the bottom.
print_plot <- function(
  p,
  width = 14,
  height = 10,
  file = NULL,
  portrait = FALSE,
  dir = graph_dir
) {
  if (inherits(p, "patchwork")) {
    p <- p + plot_annotation(theme = theme(legend.position = "bottom"))
  }
  if (
    !is.null(file) && !is.null(dir) && inherits(p, c("ggplot", "patchwork"))
  ) {
    px <- if (portrait) rev(graph_px) else graph_px
    ggsave(
      file.path(dir, file),
      p,
      width = px[[1]] / graph_res,
      height = px[[2]] / graph_res,
      units = "in",
      dpi = graph_res,
      bg = "white"
    )
  }
  tryCatch(
    print(p),
    error = function(e) {
      if (grepl("too small", conditionMessage(e), ignore.case = TRUE)) {
        tmp <- tempfile(fileext = ".png")
        png(tmp, width = width, height = height, units = "in", res = 150)
        print(p)
        dev.off()
        message("Plot saved to: ", tmp)
        if (interactive()) utils::browseURL(tmp)
      } else {
        stop(e)
      }
    }
  )
}

## Top-level function: runs the full analysis for both datasets and both groupings,
## then produces all combined 2x2 and 2x1 plots
run_all <- function(
  n_quantiles = 317,
  ma_type = "symmetric",
  static = TRUE,
  subplots = TRUE
) {
  datasets <- list(ppd = ppd, psqm = psqm)

  # Which run set the globals, checked by paper_values_317() and
  # paper_values_deciles() at the end of the script
  last_run_quantiles <<- n_quantiles

  # The κ grids per measure, kept across runs: fig:kappa_grid needs the
  # decile run's fastest-growing 10% as well as the 317 run's measures
  if (!exists("kappa_grids_Q_psqm")) {
    kappa_grids_Q_psqm <<- list()
  }

  # The direction of growth-rank leadership, the relative price index
  # and the ridge are 317 only. A decile run is
  # only for the decile figures (growth rank, log return line, fastest-growing 10%, log-odds,
  # and with subplots = TRUE the region and property-type heat maps), the
  # deciles columns of tab:statistics_trajectories and tab:kappa_grid, the
  # late registration of new builds (§8.1), and fig:kappa_grid, drawn at its
  # end.
  full_resolution <- n_quantiles >= 100

  ## ---- Local Authority ----

  plots_LA <- imap(datasets, \(data, nm) {
    run_analysis(
      data,
      group_by_var = "Local Authority",
      n_quantiles = n_quantiles,
      ma_type = ma_type,
      static = static,
      leadership = full_resolution,
      price_xlim = if (nm == "psqm") 25000 else NULL
    )
  })

  ## ---- Quantile ----

  plots_Q <- imap(datasets, \(data, nm) {
    run_analysis(
      data,
      group_by_var = "quantile",
      n_quantiles = n_quantiles,
      ma_type = ma_type,
      static = static,
      leadership = full_resolution,
      price_xlim = if (nm == "psqm") 25000 else NULL
    )
  })

  ## ---- Heat maps ----

  plots <- list(LA = plots_LA, Q = plots_Q)

  # Growth (317 only in the paper)
  if (full_resolution) {
    print_plot(
      plot_combined_growth(plots, n_quantiles),
      file = paste0(n_quantiles, " growth.png")
    )
  }

  # Growth rank, both runs ("317 growth rank", "10 growth rank")
  print_plot(
    plot_combined_rank(plots, n_quantiles),
    file = paste0(n_quantiles, " growth rank.png")
  )

  if (full_resolution) {
    # Growth rank, Local Authorities re-ordered by price every month
    print_plot(
      plot_combined_rank(plots, n_quantiles, reorder_la = TRUE),
      file = paste0(n_quantiles, " growth rank - LA reorder.png")
    )
  } else {
    # Growth rank of the unsmoothed annual log return
    print_plot(
      plot_combined_rank(plots, n_quantiles, smoothed = FALSE),
      file = paste0(n_quantiles, " growth rank - no smoothing.png")
    )

    # Log return lines and growth rank, quantile psqm (fig:10_log_return_line)
    print_plot(
      plot_log_return_rank(plots_Q$psqm$monthly_median, n_quantiles),
      file = paste0(n_quantiles, " log return line.png")
    )
  }
  # The other log return + rank combinations, not in the paper:
  # print_plot(plot_log_return_rank(plots_LA$ppd$monthly_median, n_quantiles, "Local Authority"))
  # print_plot(plot_log_return_rank(plots_LA$psqm$monthly_median, n_quantiles, "Local Authority"))
  # print_plot(plot_log_return_rank(plots_Q$ppd$monthly_median, n_quantiles))

  # Region and property-type heat maps, price per square metre; the paper's
  # are from the decile run with subplots = TRUE
  if (subplots) {
    regions_mm <- category_medians(
      datasets$psqm,
      regions,
      "Region",
      n_quantiles,
      ma_type
    )
    print_plot(plot_category_rank(regions_mm, n_quantiles), file = "Regions.png")
    print_plot(
      plot_category_rank(
        regions_mm |>
          filter(category %in% regions_subset) |>
          mutate(category = factor(category, levels = regions_subset)),
        n_quantiles,
        before = "2010-01-01",
        breaks = seq(1998, 2010, 2),
        labels = set_names(regions_subset) # full names: taller panels
      ),
      file = "Regions subset.png"
    )

    property_mm <- category_medians(
      datasets$psqm,
      property_types,
      "Property Type",
      n_quantiles,
      ma_type
    )
    print_plot(
      plot_category_rank(property_mm, n_quantiles),
      file = "Property type.png"
    )
  }

  # Direction of growth-rank leadership (advection vs diffusion), 317 only:
  # 2x2 combinations x 2 cycles
  if (full_resolution) {
    leadership_direction_values <<- bind_rows(
      plots$LA$ppd$leadership_direction |>
        mutate(combination = "Local Authority by price"),
      plots$LA$psqm$leadership_direction |>
        mutate(combination = "Local Authority by price per square metre"),
      plots$Q$ppd$leadership_direction |>
        mutate(combination = "Quantile by price"),
      plots$Q$psqm$leadership_direction |>
        mutate(combination = "Quantile by price per square metre")
    ) |>
      relocate(combination, cycle)
  }

  # Static combined plots (only produced when static = TRUE)
  if (static) {
    # Price pdf histogram by year — individual plots for ppd and psqm
    print_plot(
      plots_LA$ppd$price_pdf,
      width = 14,
      height = 10,
      file = "Price pdf.png"
    )
    print_plot(
      plots_LA$psqm$price_pdf,
      width = 14,
      height = 10,
      file = "psqm pdf.png"
    )

    # 2x1: Cullen-Frey year; top=ppd, bottom=psqm
    print_plot(
      plot_combined_cullen_frey(plots),
      width = 14,
      height = 10,
      file = "Cullen and Frey by year.png"
    )

    # 2x2 mean/sd and 2x2 PCA
    print_plot(
      plot_combined_mean_sd(plots, n_quantiles),
      width = 14,
      height = 10,
      file = paste0(n_quantiles, " mean SD.png")
    )
    print_plot(
      plot_combined_pca(plots, n_quantiles),
      width = 14,
      height = 10,
      file = paste0(n_quantiles, " PCA.png"),
      dir = graph_dir_geographic
    )

    # LA maps derived from ppd only (median price and k-means clusters)
    print_plot(
      plots_LA$ppd$map_median_price,
      width = 10,
      height = 10,
      file = "UK log price.png",
      portrait = TRUE,
      dir = graph_dir_geographic
    )
    print_plot(
      plots_LA$ppd$map_kmeans,
      width = 10,
      height = 10,
      file = "UK north south.png",
      portrait = TRUE,
      dir = graph_dir_geographic
    )

    # PCA with three k-means clusters, separating prime London (LA, ppd only)
    print_plot(
      plots_LA$ppd$pca_k3,
      width = 14,
      height = 10,
      file = "North, South, prime London.png",
      dir = graph_dir_geographic
    )

    # Hierarchical Agglomerative Clustering, k = 2..7 facet map (LA, ppd only).
    # Six portrait maps in a 3 x 2 grid, so saved landscape.
    print_plot(
      plots_LA$ppd$map_hclust,
      width = 10,
      height = 10,
      file = "UK Hierarchical Agglomerative Clustering.png",
      dir = graph_dir_geographic
    )
    # Cluster composition at each k, behind the map above. Always assigned:
    # it feeds Geographic SM.tex and its PDF
    hclust_membership_LA_ppd <<- plots_LA$ppd$hclust_membership

    # Spearman rank correlation vs first month (LA only, ppd left, psqm right)
    plot_combined_spearman(plots_LA) |>
      print_plot(width = 14, height = 10, file = "Spearman and rank LA.png")

    # LA-only 2x2: Cullen-Frey price by LA (top) | log return by LA (bottom)
    plots_la_static <- list(
      ppd = analyse_static_la(ppd, plots_LA$ppd$monthly_median),
      psqm = analyse_static_la(psqm, plots_LA$psqm$monthly_median)
    )
    print_plot(
      plot_combined_la_static_2x2(plots_la_static),
      width = 14,
      height = 10,
      file = "Cullen and Frey by LA.png"
    )

    # 2x2 log return histogram (LA/ppd, LA/psqm, Q/ppd, Q/psqm)
    print_plot(
      plot_combined_log_return_hist(plots, n_quantiles),
      width = 14,
      height = 10,
      file = paste0(n_quantiles, " log returns.png")
    )

    # Tail transactions over time (ppd only), and the counts behind them for
    # §3.6
    tail_transactions_ppd <<- plot_tail_transactions(ppd)
  }

  ## ---- Log-logistic (quantile only) ----

  # Reuse the already-computed monthly_median from plots_Q to avoid calling create_monthly_median again
  plots_log_logistic <- map(plots_Q, \(p) run_log_logistic(p$monthly_median))
  parameters_ppd <<- plots_log_logistic$ppd$parameters_df
  parameters_psqm <<- plots_log_logistic$psqm$parameters_df
  # 2x2: top = log-odds vs log-price, bottom = slope parameter; left=ppd, right=psqm
  print_plot(
    plot_combined_log_logistic(plots_log_logistic),
    width = 14,
    height = 10,
    file = paste0(n_quantiles, " log-odds.png")
  )

  ## ---- Relative price index by decile (quantile psqm, 317 only) ----
  if (full_resolution) {
    decile_trace_psqm <- run_decile_capital_trace(plots_Q$psqm$monthly_median)
    capital_trace_Q_psqm <<- decile_trace_psqm$trace_df
    print_plot(
      decile_trace_psqm$trace_plot,
      width = 12,
      height = 5,
      file = paste0(n_quantiles, " relative price index.png")
    )
  }

  ## ---- Kappa from the fastest-growing 10% (all groupings) ----

  # Basic kappa fits for 2x2 combined plot (all 4 combinations)
  plots_kappa <- list(
    LA = list(
      ppd = run_kappa(plots_LA$ppd$monthly_median, "Local Authority"),
      psqm = run_kappa(plots_LA$psqm$monthly_median, "Local Authority")
    ),
    Q = list(
      ppd = run_kappa(plots_Q$ppd$monthly_median, "quantile"),
      psqm = run_kappa(plots_Q$psqm$monthly_median, "quantile")
    )
  )
  print_plot(
    plot_combined_kappa(plots_kappa, n_quantiles),
    width = 14,
    height = 10,
    file = paste0(n_quantiles, " fastest-growing.png")
  )

  # Export per-cycle estimates to the global env
  # kappa_estimates_LA_ppd <<- plots_kappa$LA$ppd$kappa_estimates
  # kappa_estimates_LA_psqm <<- plots_kappa$LA$psqm$kappa_estimates
  # kappa_estimates_Q_ppd <<- plots_kappa$Q$ppd$kappa_estimates
  kappa_estimates_Q_psqm <<- plots_kappa$Q$psqm$kappa_estimates # κ₁, κ₂ point estimates

  # tau_results_LA_ppd <<- plots_kappa$LA$ppd$tau_results
  # tau_results_LA_psqm <<- plots_kappa$LA$psqm$tau_results
  # tau_results_Q_ppd <<- plots_kappa$Q$ppd$tau_results
  tau_results_Q_psqm <<- plots_kappa$Q$psqm$tau_results # Kendall's τ per cycle

  # The 2008 correction by group (§5.2, from the decile run)
  correction_2008_Q_psqm <<- correction_2008(plots_Q$psqm$monthly_median)

  # The trough after it, where the second cycle starts (§2, from the decile
  # run)
  trough_2009_Q_psqm <<- cycle_trough(plots_Q$psqm$monthly_median)

  # The 2023 fall, every group negative (§5.1, from the decile run)
  fall_2023_Q_psqm <<- fall_all_negative(plots_Q$psqm$monthly_median)

  # Late registration of new builds, against the same deciles without them
  # (§8.1, decile run only)
  if (!full_resolution) {
    new_build_lag_Q_psqm <<- new_build_lag(
      psqm,
      plots_Q$psqm$monthly_median,
      n_quantiles,
      ma_type = ma_type
    )
  }

  # Drift per cycle over the base windows: a property of the distribution, so
  # it doesn't depend on the peak measure. Quantile groupings only, since the
  # log-logistic is fitted on quantiles.
  mu_estimates_Q_psqm <<- fit_mu_dot(plots_log_logistic$psqm$parameters_df) # μ̇ per cycle, tab:statistics_trajectories

  ## ---- Kappa over the window grid: the fastest-growing 10% (both runs) ----

  # Peak series carry ln_mu and slope for each window's drift. The
  # fastest-growing 10% exists at both resolutions, so its grid is computed in
  # both runs: the decile run gives the deciles columns of tab:kappa_grid and
  # fig:kappa_grid, the 317 run the 317-quantile columns.
  parameters <- plots_log_logistic$psqm$parameters_df
  series_zstar <- zstar_series(plots_kappa$Q$psqm$wave_peak, parameters)
  kappa_grids_Q_psqm[[paste0("zstar_", n_quantiles)]] <<- run_kappa_detailed(
    series_zstar
  )

  ## ---- Ridge and wave peak (quantile psqm, 317 only) ----

  # The masked-detrend ridge, untracked and tracked (317 only: infeasible at
  # decile resolution). z_max_abs = 5 keeps quantiles 3-315 (313 of 317).
  # The tracked peak is the wave peak of the main text, from which kappa is
  # estimated; the fastest-growing 10% and the untracked peak are the
  # robustness checks of §8.4.
  if (full_resolution) {
    ridge_masked_psqm <- run_ridge_masked(
      plots_Q$psqm$monthly_median,
      z_max_abs = 5
    )
    ridge_masked_psqm_tracked <- run_ridge_masked(
      plots_Q$psqm$monthly_median,
      z_max_abs = 5,
      track_peak = TRUE
    )
    ridge_masked_Q_psqm <<- ridge_masked_psqm # for Ridge animation.R
    ridge_masked_Q_psqm_tracked <<- ridge_masked_psqm_tracked

    # The ridge field with the tracked peak (fig:ridge_tracked)
    print_plot(
      plot_ridge_field(ridge_masked_psqm_tracked),
      width = 14,
      height = 6,
      file = paste0(n_quantiles, " ridge tracked.png")
    )

    # The ridge at four dates, tracked (fig:ridges)
    print_plot(
      plot_ridge_profiles(ridge_masked_psqm_tracked),
      width = 12,
      height = 5,
      file = paste0(n_quantiles, " ridges tracked.png")
    )

    # The tracked peak series, with ln_mu and slope for each window's drift
    series_tracked <- peak_series(ridge_masked_psqm_tracked, parameters)

    # Base-window kappa and Kendall's τ of the tracked peak, censored months
    # included at their peak (the edge value at the edge)
    peak_statistics_tracked_Q_psqm <<- peak_statistics(series_tracked)

    # Kappa over the 325-window grid for the tracked peak, with its censored
    # months included and excluded (uncensored). With the fastest-growing 10%
    # above, these are the 317 columns of tab:kappa_grid and fig:kappa_grid.
    kappa_grids_Q_psqm[["tracked"]] <<- run_kappa_detailed(series_tracked)
    kappa_grids_Q_psqm[["tracked_interior"]] <<- run_kappa_detailed(
      series_tracked,
      interior_only = TRUE
    )
    grid_317 <- c("zstar_317", "tracked", "tracked_interior")
    wave_peak_trajectories_Q_psqm <<- kappa_grids_Q_psqm[grid_317] |>
      set_names(grid_measures[grid_317]) |>
      map(\(k) k$wave_peak_trajectories) |>
      list_rbind(names_to = "measure")

    # Sensitivity of the tracked peak to the tracking half-width and to the
    # 2009 restart
    tracking_sensitivity_Q_psqm <<- run_tracking_sensitivity(
      plots_Q$psqm$monthly_median,
      ridge_masked_psqm_tracked
    )

    # The wave peak measures (fig:317_peak_measures), and the ridge peak
    # against the fastest-growing 10% for the §8.3 text
    ridge_peak_comparison_Q_psqm <<- ridge_peak_comparison(
      ridge_masked_psqm_tracked,
      ridge_masked_psqm,
      plots_kappa$Q$psqm$wave_peak
    )
    print_plot(
      plot_peak_measures(
        ridge_masked_psqm_tracked,
        ridge_masked_psqm,
        plots_kappa$Q$psqm$wave_peak,
        ridge_tilt_peak(plots_Q$psqm$monthly_median, z_max_abs = 5)
      ),
      width = 14,
      height = 6,
      file = paste0(n_quantiles, " peak measures.png")
    )

    # The bend read as a peak at the end of the data (fig:london_shoulder)
    monthly_median_ex_london <- create_monthly_median(
      filter(psqm, Region != "London"),
      group_by_var = "quantile",
      n_quantiles = n_quantiles,
      ma_type = ma_type
    )
    ridge_ex_london_psqm_tracked <- run_ridge_masked(
      monthly_median_ex_london,
      z_max_abs = 5,
      track_peak = TRUE
    )
    print_plot(
      plot_london_shoulder(
        ridge_masked_psqm_tracked,
        ridge_ex_london_psqm_tracked
      ),
      width = 14,
      height = 6,
      file = paste0(n_quantiles, " London shoulder.png")
    )
  }

  # fig:kappa_grid: the deciles column comes from the decile run and the others
  # from the 317 run, so it is drawn once both runs' grids are in
  # kappa_grids_Q_psqm, normally at the end of the decile run
  if (all(names(grid_measures) %in% names(kappa_grids_Q_psqm))) {
    print_plot(
      plot_kappa_grid(
        kappa_grids_Q_psqm[names(grid_measures)] |> set_names(grid_measures),
        colours = set_names(
          peak_colours[c("zstar", "zstar", "tracked", "tracked")],
          grid_measures
        )
      ),
      width = 14,
      height = 6,
      file = "Kappa grid.png"
    )
  } else {
    message(
      "fig:kappa_grid (Kappa grid.png) needs the grids of both the 317 and ",
      "the decile run, so it is drawn at the end of the second of them"
    )
  }

  invisible(NULL)
}

## Map animation: the interest rates under the map
## Bank Rate and the quoted 2-year fixed mortgage rate at 75% loan to value,
## monthly, from the Bank of England's database: one CSV per series in dir,
## named by its code (IUMABEDR and IUMBV34, downloaded 2026-11-28). Each month
## is dated to its first day, like the Price Paid Data; series is a factor in
## the order of codes.
read_bank_rates <- function(
  dir = "Data/BoE rates",
  codes = c(IUMABEDR = "Bank Rate", IUMBV34 = "2-year fixed mortgage rate, 75% LTV")
) {
  imap(codes, \(label, code) {
    read_csv(file.path(dir, str_glue("{code}.csv")), show_col_types = FALSE) |>
      dplyr::select(date = DATE, rate = all_of(code)) |>
      mutate(month = floor_date(dmy(date), "month"), series = label)
  }) |>
    list_rbind() |>
    mutate(series = fct(series, levels = unname(codes)))
}

## Make av's MP4s play in iOS Safari. av (0.9.6) tells x264 that every video
## runs at 1000 frames a second, whatever its framerate, so x264 declares the
## H.264 level that speed would need: 6.1 for both the Local Authority maps and
## the paper page's animation (Travelling wave animation.R). macOS plays that,
## but iOS Safari doesn't. web_safe_mp4() writes into the header the lowest
## level the video fits at its real frame rate (4.0 for the maps at 5 fps, 3.2
## for the animation at 12 fps, as x264 would choose), and moves the index (the
## moov box) ahead of the frames (mdat), as ffmpeg's -movflags +faststart does,
## so a browser can start playing before the whole file arrives. Nothing is
## re-encoded, and running it twice changes nothing. It reads av's silent,
## one-track MP4s and stops on anything else.

## H.264 levels' limits in 16 x 16 macroblocks (the standard's Table A-1): a
## second's decoding, one frame, and the frames held for reference. The
## animations run at under 1 Mbit/s, far below every level's bitrate limit.
h264_levels <- tribble(
  ~level, ~max_mb_per_s, ~max_frame_mbs, ~max_dpb_mbs,
  31,  108000,  3600,  18000,
  32,  216000,  5120,  20480,
  40,  245760,  8192,  32768,
  41,  245760,  8192,  32768,
  42,  522240,  8704,  34816,
  50,  589824, 22080, 110400,
  51,  983040, 36864, 184320,
  52, 2073600, 36864, 184320
)

## Raw bytes to and from big-endian unsigned integers (base R: the tidyverse
## has no binary I/O)
read_uint <- function(bytes, at, n = 4) {
  sum(as.numeric(bytes[at + seq_len(n) - 1]) * 256^((n - 1):0))
}
uint32_bytes <- function(x) as.raw(x %/% 256^(3:0) %% 256)

## The boxes laid end to end from byte `from` to byte `to`: type, first byte, size
mp4_boxes <- function(bytes, from, to) {
  if (from + 7 > to) {
    return(tibble(type = character(), start = numeric(), size = numeric()))
  }
  size <- read_uint(bytes, from)
  if (size < 8) stop("web_safe_mp4() reads only 32-bit box sizes")
  bind_rows(
    tibble(type = rawToChar(bytes[from + 4:7]), start = from, size = size),
    mp4_boxes(bytes, from + size, to)
  )
}

## The box at a path from the top, as c("moov", "trak"). A box's children
## follow its 8-byte header, and in stsd and avc1 the fields before them too.
mp4_box <- function(bytes, path) {
  first_child <- c(stsd = 16, avc1 = 86)
  reduce(
    path,
    \(parent, box_type) {
      box <- mp4_boxes(bytes, parent$children, parent$start + parent$size - 1) |>
        filter(type == box_type)
      if (nrow(box) != 1) {
        stop(str_glue("Expected one {box_type} box, found {nrow(box)}"))
      }
      box |> mutate(children = start + pluck(first_child, box_type, .default = 8))
    },
    .init = tibble(start = 1, size = length(bytes), children = 1)
  )
}

## Rewrites the MP4 at path in place, for a video that plays at fps frames a
## second
web_safe_mp4 <- function(path, fps, ref_frames = 4) {
  bytes <- readBin(path, "raw", file.size(path))
  stbl <- c("moov", "trak", "mdia", "minf", "stbl")
  avc1 <- mp4_box(bytes, c(stbl, "stsd", "avc1"))
  avcc <- mp4_box(bytes, c(stbl, "stsd", "avc1", "avcC"))
  stco <- mp4_box(bytes, c(stbl, "stco"))

  ## The lowest level whose limits hold the frame (avc1's width and height, in
  ## macroblocks), the frames a second, and x264's 4 reference frames (3 at its
  ## default preset, and 1 more for B-frame pyramids)
  frame_mbs <- c(32, 34) |>
    map_dbl(\(at) ceiling(read_uint(bytes, avc1$start + at, 2) / 16)) |>
    prod()
  level <- h264_levels |>
    filter(
      max_frame_mbs >= frame_mbs,
      max_mb_per_s >= frame_mbs * fps,
      max_dpb_mbs >= frame_mbs * ref_frames
    ) |>
    pull(level) |>
    first()
  if (is.na(level)) stop("The video is too large or too fast for H.264 Level 5.2")

  ## The level goes in avcC's own level byte and in the level_idc of the
  ## sequence parameter set inside avcC, the video's only one: av writes no
  ## parameter sets among the frames
  sps <- avcc$start + 16
  stopifnot(bitwAnd(as.integer(bytes[sps]), 31L) == 7L)
  bytes[c(avcc$start + 11, sps + 3)] <- as.raw(level)

  ## The index goes ahead of the frames, so each chunk's offset in stco moves on
  ## by the index's size
  top <- mp4_boxes(bytes, 1, length(bytes))
  moov <- filter(top, type == "moov")
  mdat <- filter(top, type == "mdat")
  if (moov$start > mdat$start) {
    n_chunks <- read_uint(bytes, stco$start + 12)
    at <- stco$start + 16 + 4 * (seq_len(n_chunks) - 1)
    bytes[map(at, \(i) i + 0:3) |> list_c()] <- at |>
      map(\(i) uint32_bytes(read_uint(bytes, i) + moov$size)) |>
      list_c()
    bytes <- top |>
      arrange(if_else(type == "moov", mdat$start - 0.5, start)) |>
      pmap(\(start, size, ...) bytes[seq(start, length.out = size)]) |>
      list_c()
  }

  writeBin(bytes, path)
  cli::cat_line(str_glue("{path}: H.264 Level {format(level / 10, nsmall = 1)}, index first"))
}

## Map animation: 2x12-MA log return per Local Authority, with interest rates
## below
## Renders one PNG frame per month into Graphs/Geographic: the map, and under
## it the rates over the whole animation, the same in every frame, with a
## vertical line at the frame's month and the 12 months up to it, which the
## map's growth mostly covers, shaded. Stitches the frames into two MP4s (the
## full series, and 2010 onwards), made playable in iOS Safari by
## web_safe_mp4(), then deletes the frames. The videos and the clean-up use the
## paths this run wrote, not a listing of the folder, which also holds the PCA
## and map figures (graph_dir_geographic).
## Returns the paths of the two MP4s invisibly.
## Requires: monthly_median (from create_monthly_median), rates (from
## read_bank_rates(), the default), uk_shapefile, av, patchwork, web_safe_mp4
create_map_animation <- function(monthly_median, rates = read_bank_rates()) {
  anim_dir <- "Graphs/Geographic"

  animation_data <-
    monthly_median |>
    mutate(
      animation_return = pmin(
        pmax(`2x12-MA_log_return`, -0.18232156),
        0.18232156
      )
    ) |>
    dplyr::select(Date, `Local Authority`, animation_return) |>
    filter(!is.na(animation_return)) |>
    arrange(Date)

  ## Build a symmetric colour scale fixed across all frames
  colour_limits <- c(-0.18232156, 0.18232156)

  ## The shapes of the Local Authorities with data, as in the other maps: the
  ## Isles of Scilly, with too few sales, is not drawn
  shapes <- uk_shapefile |>
    filter(LAD24NM %in% animation_data$`Local Authority`)

  ## The rates over the months of the animation, one colour per series:
  ## Bank Rate black, the mortgage rate orange
  rates <- rates |>
    filter(between(month, min(animation_data$Date), max(animation_data$Date)))
  rate_colours <- c("black", "#E66101")[seq_len(nlevels(rates$series))] |>
    set_names(levels(rates$series))

  ## Render one month's frame to a PNG and return the path it was saved to
  render_frame <- \(d, month_data) {
    p <-
      shapes |>
      left_join(month_data, join_by(LAD24NM == `Local Authority`)) |>
      ggplot() +
      geom_sf(aes(fill = animation_return), colour = NA) +
      scale_fill_distiller(
        palette = "RdBu",
        limits = colour_limits,
        name = "2×12-MA log return",
        labels = scales::label_percent(accuracy = 1)
      ) +
      # Title: the month, e.g. "July 1996"
      labs(title = format(d, "%B %Y")) +
      theme_void() +
      theme(
        plot.title = element_text(hjust = 0.5, size = 16, face = "bold"),
        legend.position = "bottom"
      )

    ## The rates, with the frame's month marked by a line and a point on each,
    ## and the 12 months up to it shaded: the 2x12-MA of annual log returns
    ## puts three quarters of its weight on growth in those months. The band
    ## starts no earlier than the chart, so the axis stays fixed.
    window <- tibble(
      xmin = max(d %m-% months(12), min(rates$month)),
      xmax = d,
      label = "The 12 months the map mostly covers"
    )
    rates_panel <- ggplot(rates, aes(month, rate, colour = series)) +
      geom_rect(
        data = window,
        aes(xmin = xmin, xmax = xmax, ymin = -Inf, ymax = Inf, fill = label),
        inherit.aes = FALSE,
        alpha = 0.3
      ) +
      geom_vline(xintercept = d, colour = "grey40", linewidth = 0.5) +
      geom_line(linewidth = 0.6) +
      geom_point(data = filter(rates, month == d), size = 2) +
      five_year_axis() +
      scale_colour_manual(values = rate_colours, guide = guide_legend(order = 1)) +
      scale_fill_manual(values = "grey55", guide = guide_legend(order = 2)) +
      labs(x = NULL, y = "Per cent", colour = NULL, fill = NULL) +
      theme_paper() +
      theme(
        legend.position = "bottom",
        legend.box = "vertical",
        panel.grid.minor = element_blank()
      )

    # e.g. Graphs/Geographic/frame_1996_07.png. The map keeps its 7 x 9
    # inches and the rates take 2.6 more; both sides come to even pixel
    # counts at 150 dpi, as the video needs.
    out_file <- file.path(anim_dir, str_glue("frame_{format(d, '%Y_%m')}.png"))
    ggsave(
      out_file,
      p / rates_panel + plot_layout(heights = c(9, 2.6)),
      width = 7,
      height = 11.6,
      dpi = 150,
      bg = "white"
    )
    cli::cat_line("Saved: ", out_file)
    out_file
  }

  ## One frame per month, in date order: each month's slice of animation_data
  ## and the path of the frame rendered from it
  frames <-
    animation_data |>
    nest(.by = Date) |>
    mutate(path = map2_chr(as_date(Date), data, render_frame))

  ## Stitch the frames into two MP4 videos, 5 frames a second: the full
  ## series, and 2010 onwards. Then make them play in iOS Safari.
  fps <- 5
  videos <- file.path(
    anim_dir,
    c(
      "Local Authority log returns.mp4",
      "Local Authority log returns 2010 onwards.mp4"
    )
  )
  av_encode_video(frames$path, output = videos[[1]], framerate = fps)
  av_encode_video(
    frames |> filter(year(Date) >= 2010) |> pull(path),
    output = videos[[2]],
    framerate = fps
  )
  walk(videos, \(v) web_safe_mp4(v, fps))

  ## Delete the frames now that the videos have been created
  file.remove(frames$path)
  invisible(videos)
}

## Function to plot counts of tail transactions over time; the q and 1 - q
## cut-offs for each month come from a 2x12 rolling window of transactions.
## Returns the counts invisibly: one row per month, tail and q.
plot_tail_transactions <- function(ppd) {
  # Add a month date
  ppd <-
    ppd |>
    mutate(Date = floor_date(`Date of Transfer`, "month"))

  # Per-month price list, used to build the rolling windows
  monthly_prices <-
    ppd |>
    group_by(Date) |>
    summarise(prices = list(Price_inc_Stamp_Duty), .groups = "drop") |>
    arrange(Date)

  n_months <- nrow(monthly_prices)

  # Quantiles to plot
  qs <- c(1e-3, 1e-4, 1e-5)
  q_levels <- c("10^-3", "10^-4", "10^-5")

  # Prices for months from..to, truncated at the ends of the series
  window_prices <- \(from, to) {
    unlist(monthly_prices$prices[max(from, 1):min(to, n_months)])
  }

  # Cut-offs for month t from the 2x12 window of transactions: the 12-month
  # windows (.before = 5, .after = 6) centred on t - 1 and t. All six
  # cut-offs from one quantile() call; the windows are built per month and
  # not stored. Rows are months; columns are the lower then upper cut-offs.
  bounds <-
    map(seq_len(n_months), \(t) {
      prices <- c(
        if (t > 1) window_prices(t - 6, t + 5),
        window_prices(t - 5, t + 6)
      )
      quantile(prices, c(qs, 1 - qs), na.rm = TRUE, names = FALSE)
    }) |>
    do.call(what = rbind)

  # Month of each transaction, as a row of bounds
  month_idx <- match(ppd$Date, monthly_prices$Date)
  price <- ppd$Price_inc_Stamp_Duty

  # For each q, count the transactions in each month beyond its cut-offs
  extreme_counts <-
    map2(seq_along(qs), q_levels, function(k, lab) {
      is_lower <- price <= bounds[month_idx, k]
      is_upper <- !is_lower & price >= bounds[month_idx, k + length(qs)]

      tibble(
        Date = rep(monthly_prices$Date, each = 2),
        tail = rep(c("Lower", "Upper"), times = n_months),
        n = as.vector(rbind(
          tabulate(month_idx[which(is_lower)], nbins = n_months),
          tabulate(month_idx[which(is_upper)], nbins = n_months)
        )),
        q_label = lab
      )
    }) |>
    list_rbind() |>
    mutate(q_label = factor(q_label, levels = q_levels))

  print_plot(
    ggplot(
      extreme_counts,
      aes(x = Date, y = n, colour = q_label, linetype = tail)
    ) +
      geom_line() +
      five_year_axis() +
      scale_colour_discrete(labels = scales::label_parse()) +
      labs(
        x = NULL,
        y = "Number of transactions",
        colour = "q",
        linetype = "Tail"
      ) +
      theme_paper() +
      theme(legend.position = "bottom"),
    width = 14,
    height = 10,
    file = "Tail transactions.png"
  )

  invisible(extreme_counts)
}

##  ---- Run ----
#
#   Parameters
#     n_quantiles : 317 = all LAs individually; < 317 = bin into ntiles
#     ma_type     : "symmetric" | "predictive"
#     static      : TRUE = produce the static plots listed below; FALSE = skip
#     subplots    : TRUE = produce the region & property-type heat maps (slow)
#
#   All runs — output order:
#     1.  2x2  Growth rank heat map                   (LA/ppd, LA/psqm, Q/ppd, Q/psqm)
#     2.  2x2  Log-logistic: log-odds (top), slope (bottom)  (ppd, psqm)
#     3.  2x2  Kappa: the fastest-growing 10% in log-odds  (LA/ppd, LA/psqm, Q/ppd, Q/psqm)
#     Decile run only:
#     4.  2x2  Growth rank of the unsmoothed log return  (LA/ppd, LA/psqm, Q/ppd, Q/psqm)
#     5.  2x1  Log return lines (top) + growth rank (bottom)  (Q/psqm)
#     317 only (skipped in a decile run):
#     6.  2x2  Growth heat map                        (LA/ppd, LA/psqm, Q/ppd, Q/psqm)
#     7.  2x2  Growth rank, LAs re-ordered by price each month  (LA/ppd, LA/psqm, Q/ppd, Q/psqm)
#     8.    1  Relative price index by decile  (Q/psqm)
#     9.    1  Ridge field with the tracked peak       (the masked-detrend ridge, Q/psqm)
#     10.   1  Ridge profiles at four dates, tracked
#     11.   1  Wave peak measures: fastest-growing 10%, ridge + tilt, untracked,
#              tracked
#     12.   1  London shoulder: the last month's growth profile, all regions
#              and excluding London
#              + direction of growth-rank leadership (advection vs diffusion),
#                no plot: leadership_direction_values, see below
#     Needs both runs, so drawn at the end of the second (normally the decile run):
#     13.   1  Kappa across the 325-window grid: fastest-growing 10% (deciles,
#              317 quantiles), tracked peak (and uncensored)
#
#   static = TRUE — additional outputs:
#     1.    1  Price pdf histogram by year            (ppd)
#     2.    1  Price pdf histogram by year            (psqm)
#     3.  2x2  Cullen-Frey year                       (ppd, psqm)
#     4.  2x2  Mean & SD of log return                (LA/ppd, LA/psqm, Q/ppd, Q/psqm)
#     5.  2x2  PCA k-means clusters                   (LA/ppd, LA/psqm, Q/ppd, Q/psqm)
#     6.  map  Median price map                       (LA/ppd)
#     7.  map  K-means cluster map                    (LA/ppd)
#     8.    1  PCA k-means, 3 clusters (prime London) (LA/ppd)
#     9.  2x2  Spearman rho + rank scatter            (LA/ppd, LA/psqm)
#     10. 2x2  Cullen-Frey: price by LA (top) | log return by LA (bottom)  (ppd, psqm)
#     11. 2x2  Log return histogram                   (LA/ppd, LA/psqm, Q/ppd, Q/psqm)
#     12.   1  Tail transactions                      (ppd)
#
#   subplots = TRUE — additional outputs (quantile grouping, psqm):
#     Regions, Regions subset (first cycle, five regions), Property type
#
#   Saved figures: ggplot figures are also written to graph_dir
#   (Graphs/Main analysis) or graph_dir_geographic (Graphs/Geographic: PCA and
#   maps), set near the top, at 2400 x 1736 px, portrait maps at 1736 x 2400.
#   Names prefixed "317" or "10" come from that run; unprefixed names don't
#   depend on n_quantiles, except "Kappa grid", which needs both runs.
#   Decile runs use static = FALSE, so mean SD, log
#   returns and PCA are 317 only. Every figure in the paper from this
#   script is saved by print_plot(); nothing is exported by hand.
#
#   Returned to the global environment (overwritten by each run_all call):
#     last_run_quantiles           n_quantiles of the run that set the globals below
#     parameters_ppd, parameters_psqm   Monthly log-logistic fit (ln_mu, slope, r.squared)
#                                       (fig:log-odds caption: minimum R^2 and mean slope
#                                       per cycle; §3.2 and §6: slope at the ends of the
#                                       first cycle)
#     kappa_estimates_Q_psqm       Fastest-growing 10%: κ₁, κ₂ point estimates
#                                  (§3.4 tab:statistics_trajectories, cycle time)
#     tau_results_Q_psqm           Fastest-growing 10%: Kendall's τ per cycle
#                                  (§3.4 tab:statistics_trajectories)
#     mu_estimates_Q_psqm          μ̇ per cycle  (§3.4 tab:statistics_trajectories)
#     correction_2008_Q_psqm       The 2008 correction per group: the low of the
#                                  smoothed annual log return and the first month
#                                  it was negative  (§5.2, §3.6 and §6, from the
#                                  decile run)
#     trough_2009_Q_psqm           The trough after it: the first month in which
#                                  any group's smoothed annual log return was
#                                  positive again  (§2, from the decile run)
#     fall_2023_Q_psqm             The 2023 fall: the months in which every
#                                  group's smoothed annual log return was
#                                  negative, and the deepest low over them
#                                  (§5.1, from the decile run)
#     new_build_lag_Q_psqm         Late registration of new builds: their share
#                                  of sales in the latest year and 2018-2022,
#                                  and the deciles' growth and ranks against
#                                  the same deciles without them  (§8.1,
#                                  decile run only)
#   Kept across runs (each run adds its own entries):
#     kappa_grids_Q_psqm           κ over the 325-window grid, a run_kappa_detailed()
#                                  result per measure: zstar_10 (decile run),
#                                  zstar_317, tracked and tracked_interior (317
#                                  run)  (§8.4 tab:kappa_grid, fig:kappa_grid, §3.4)
#     317 only (a decile run leaves the 317 values in place):
#     leadership_direction_values  8 rows: 2x2 combinations × 2 cycles
#                                  (§8.5 tab:leadership_direction_values)
#                                  (LA/ppd, LA/psqm, Q/ppd, Q/psqm); Local
#                                  Authorities ordered by price over the 12
#                                  months before each window
#                                  n_months    : months with a non-zero mean displacement
#                                  prop_down   : share of those months where leadership
#                                                moves down the price ordering
#                                  median_disp : median of the monthly mean signed
#                                                displacement (negative = towards cheaper)
#     capital_trace_Q_psqm         Relative price index by decile
#                                  (fig:relative_price_index, §5.1, §6 and §7.3,
#                                  including the race-for-space setback)
#     ridge_masked_Q_psqm,         Masked-detrend ridge field, untracked and tracked:
#     ridge_masked_Q_psqm_tracked  the inputs to Ridge animation.R; the
#                                  untracked fit (§8.4); tracked:
#                                  the retained range and censoring band (§3.6,
#                                  §7.2), the first cycle's lower-edge span (§3.6,
#                                  §8.3) and the second's upper-edge span (§3.6),
#                                  the ridge checks and the last month
#                                  (§8.3, SM fig:london_shoulder) and the
#                                  amplitude (§8.3, §6)
#     peak_statistics_tracked_Q_psqm   Tracked peak, base windows, censored months
#                                      included: κ and Kendall's τ
#                                      (fig:ridge_tracked, §3.4
#                                      tab:statistics_trajectories)
#     wave_peak_trajectories_Q_psqm    κ per 317 measure and cycle over the grid:
#                                      pass rate over all windows; median + IQR
#                                      over the windows with R^2 >= kappa_r2 in
#                                      both cycles  (§8.4,
#                                      §3.6, fig:kappa_grid)
#     tracking_sensitivity_Q_psqm  Tracked κ under other half-widths and without
#                                  the 2009 restart  (§8.3)
#     ridge_peak_comparison_Q_psqm Tracked and untracked peaks vs the fastest-growing
#                                  10%: censored months, correlation
#                                  per cycle  (§8.3 text,
#                                  fig:317_peak_measures)
#     hclust_membership_LA_ppd     Cluster composition at each k  (static = TRUE only)
#                                  (Geographic SM.tex and its PDF; always assigned)
#     tail_transactions_ppd        Transactions per month beyond each q cut-off,
#                                  per tail  (static = TRUE only;
#                                  fig:tail_transactions, §3.6)
#

## The paper's main run: every 317 figure, and the globals read by
# paper_values_317() at the end of the script. The κ grids start empty, so
# fig:kappa_grid is drawn only after this session's decile run.
kappa_grids_Q_psqm <- list()
run_all(
  n_quantiles = 317,
  ma_type = "symmetric",
  static = TRUE,
  subplots = FALSE
)

# Decile run: the decile figures ("10 growth rank", "10 growth rank - no
# smoothing", "10 log return line", "10 log-odds", "10 fastest-growing"),
# "Kappa grid" (which needs the 317 run's grids too) and the numbers in
# paper_values_deciles(). subplots = TRUE adds Regions, Regions
# subset and Property type, and takes a few minutes longer.
# run_all(n_quantiles = 10, ma_type = "symmetric", static = FALSE, subplots = TRUE)

## ---- Values for the paper ---------------------------------------------------
#
#   How the numbers in the paper are produced (read before updating them):
#
#   1. Run the whole script. run_all(n_quantiles = 317, ...) above sets the
#      globals listed under "Returned to the global environment", and the
#      last line prints paper_values_317(): a named list of tables, each
#      named after where its numbers go in the .tex (a section, or a figure
#      or table label). Unless a name says otherwise, values are for the
#      price per square metre dataset. Run headless with Rscript, call
#      pdf(NULL) before source() so that printed plots don't create Rplots.pdf
#      in the project folder; the 317 run takes about 4 minutes.
#   2. The decile numbers need a second run, in the same session:
#      run_all(n_quantiles = 10, ma_type = "symmetric", static = FALSE,
#      subplots = TRUE), then paper_values_deciles() (both commented out at
#      the end of the script). They go in §2 (the trough), §5.1 (the 2023
#      fall), §5.2 (the 2008 correction by decile), §8.1 (the late
#      registration of new builds), the "Fastest-growing 10%,
#      deciles" columns of tab:statistics_trajectories (§3.4) and
#      tab:kappa_grid (§8.4), the decile bound (§8.4, and the outermost
#      deciles in §8.2), and the
#      caption of fig:10_log_odds in the SM. It also draws fig:kappa_grid,
#      which needs the 317 run's grids from earlier in the session. The
#      decile run overwrites the shared globals (kappa_estimates_Q_psqm,
#      parameters_psqm, ...), so read
#      the 317 values first; each function checks last_run_quantiles and stops
#      if the globals are from the other run. The 317-only globals are left
#      in place by a decile run.
#   3. Copy the numbers into the .tex by hand, at the rounding the paper
#      uses; ratios in tab:statistics_trajectories and tab:kappa_grid come
#      from unrounded values.
#      The paper keeps only numbers printed here.
#

# Minimum R^2 of the monthly log-logistic fit, and its month, per dataset
min_r_squared <- function() {
  bind_rows(
    price = parameters_ppd,
    `price per square metre` = parameters_psqm,
    .id = "dataset"
  ) |>
    group_by(dataset) |>
    slice_min(r.squared, n = 1) |>
    ungroup() |>
    dplyr::select(dataset, Date, r.squared)
}

# The slope s at the start and end of the first cycle, per dataset: in the
# first month of data and in August 2009, the trough at which the relative
# price index and the ridge track restart; and each as a 12-month mean, over
# the first 12 months and over the 12 months ending at the trough
slope_cycle_endpoints <- function(trough = trough_month) {
  bind_rows(
    price = parameters_ppd,
    `price per square metre` = parameters_psqm,
    .id = "dataset"
  ) |>
    group_by(dataset) |>
    arrange(Date, .by_group = TRUE) |>
    summarise(
      first_month = first(Date),
      s_first = first(slope),
      s_trough = slope[Date == trough],
      s_first_12m = mean(slope[Date < first_month %m+% months(12)]),
      s_trough_12m = mean(slope[Date > trough %m-% months(12) & Date <= trough]),
      .groups = "drop"
    )
}

# The mean slope s over each cycle, per dataset: every month from the first to
# August 2009, the trough, and every month from September 2009 (the second
# cycle, not yet complete). Over a long cycle the mean slope barely changes.
slope_cycle_means <- function(trough = trough_month) {
  bind_rows(
    price = parameters_ppd,
    `price per square metre` = parameters_psqm,
    .id = "dataset"
  ) |>
    group_by(dataset) |>
    summarise(
      s_mean_to_trough = mean(slope[Date <= trough]),
      s_mean_after_trough = mean(slope[Date > trough]),
      months_to_trough = sum(Date <= trough),
      months_after_trough = sum(Date > trough),
      .groups = "drop"
    )
}

# Cycle time T = Δz/κ at the 10^-4 truncation (Δz = 18.42), from per-cycle
# kappa estimates (fit_kappa() output)
cycle_time <- function(kappa_estimates) {
  delta_z <- 2 * qlogis(1 - 1e-4)
  kappa_estimates |>
    mutate(
      kappa = abs(kappa),
      T_years = delta_z / kappa
    ) |>
    dplyr::select(cycle, kappa, T_years)
}

# One column of tab:statistics_trajectories (§3.4): over the base windows, κ
# per cycle (the magnitude of the fitted slope), Kendall's τ, the cycle time
# T = Δz/κ and the drift μ̇, with the C1/C2 ratios of the unrounded drift
# and κ. kappa_estimates and tau_results come from peak_statistics() or
# run_kappa(), mu_estimates from fit_mu_dot().
base_window_table <- function(kappa_estimates, tau_results, mu_estimates) {
  cycle_time(kappa_estimates) |>
    left_join(dplyr::select(tau_results, cycle, tau), by = "cycle") |>
    left_join(dplyr::select(mu_estimates, cycle, mu_dot), by = "cycle") |>
    pivot_wider(
      names_from = cycle,
      values_from = c(kappa, tau, T_years, mu_dot)
    ) |>
    mutate(
      mu_dot_ratio = mu_dot_1 / mu_dot_2,
      kappa_ratio = kappa_1 / kappa_2
    )
}

# One column of tab:kappa_grid (§8.4) from a run_kappa_detailed() result: per
# cycle, the median κ over the windows with R^2 >= kappa_r2 in both cycles,
# and the median drift μ̇ over all windows (it depends on neither the
# measure nor R^2); the C1/C2 ratios of those unrounded medians; and the
# windows with R^2 >= kappa_r2 in both cycles, and of those with κ₂ < κ₁.
kappa_grid_table <- function(grid) {
  trajectories <- grid$wave_peak_trajectories
  segments <- grid$kappa_segments
  tibble(
    kappa_1 = trajectories$med[trajectories$cycle == "1"],
    kappa_2 = trajectories$med[trajectories$cycle == "2"],
    mu_dot_1 = median(segments$mu_dot_1, na.rm = TRUE),
    mu_dot_2 = median(segments$mu_dot_2, na.rm = TRUE),
    mu_dot_ratio = mu_dot_1 / mu_dot_2,
    kappa_ratio = kappa_1 / kappa_2,
    n_windows_r2 = grid$paired_comparison$n_pairs_r2,
    n_lower_r2 = grid$paired_comparison$n_lower_r2
  )
}

# The exceptions on a run_kappa_detailed() grid: the windows with
# R^2 >= kappa_r2 in both cycles but κ₂ >= κ₁, their number, the range of
# their start shifts from the base windows (months) and of the months in which
# each cycle's window ends
grid_exceptions <- function(grid) {
  ex <- grid$kappa_segments |>
    filter(r_sq_1 >= kappa_r2, r_sq_2 >= kappa_r2, kappa_2 >= kappa_1)
  if (nrow(ex) == 0) {
    return(tibble(n_exceptions = 0L))
  }
  ex |>
    summarise(
      n_exceptions = n(),
      delta_start_min = min(delta_start),
      delta_start_max = max(delta_start),
      c1_end_from = min(c1_end),
      c1_end_to = max(c1_end),
      c2_end_from = min(c2_end),
      c2_end_to = max(c2_end)
    )
}

# Growth level and spread per base window, from the tracked ridge (317
# quantiles): each month's median growth and cross-sectional standard deviation
# over the retained range, and the ridge amplitude (the tracked peak's height
# above the trend fitted to its flanks), averaged over the window's months. All
# in annual log return.
growth_spread_by_cycle <- function(ridge_result) {
  z_max_abs <- ridge_result$settings$z_max_abs
  ridge_result$growth_df |>
    filter(abs(z) <= z_max_abs) |>
    group_by(Date) |>
    summarise(median_g = median(g), sd_g = sd(g), .groups = "drop") |>
    left_join(dplyr::select(ridge_result$peak_df, Date, amplitude), by = "Date") |>
    mutate(cycle = label_cycle(Date)) |>
    filter(!is.na(cycle)) |>
    group_by(cycle) |>
    summarise(
      months = n(),
      median_g = mean(median_g),
      sd_g = mean(sd_g),
      amplitude = mean(amplitude, na.rm = TRUE),
      .groups = "drop"
    )
}

# The setback to the lowest decile's relative price index from the race for
# space: its peak over 2020-2023 and the first later month at or above that
# level
race_for_space_setback <- function(
  trace,
  from = as_date("2020-01-01"),
  to = as_date("2023-12-01")
) {
  lowest <- trace |> filter(decile == 1) |> arrange(Date)
  peak <- lowest |>
    filter(Date >= from, Date <= to) |>
    slice_max(rel_density, n = 1)
  regained <- lowest |>
    filter(Date > peak$Date, rel_density >= peak$rel_density) |>
    slice_min(Date, n = 1)
  tibble(
    peak_month = peak$Date,
    peak = peak$rel_density,
    regained_month = regained$Date,
    regained = regained$rel_density
  )
}

# The untracked peak's linear fit: base-window kappa (the fitted slope, so
# positive is the wrong sign for a descent) and R^2, and over the 325-window
# grid the share of windows with R^2 >= kappa_r2 and the best R^2, per cycle
untracked_fit <- function(ridge_untracked, parameters) {
  series <- peak_series(ridge_untracked, parameters)
  grid <- run_kappa_detailed(series)$wave_peak_trajectories
  peak_statistics(series)$kappa_estimates |>
    dplyr::select(cycle, kappa, r_squared) |>
    left_join(
      grid |> transmute(cycle = as.integer(cycle), pass_r2, max_r2),
      by = "cycle"
    )
}

# The bound on the fastest-growing 10% in log-odds: the log-odds of the mean
# position of the top ceiling(0.1 n) of n groups, as in run_kappa()
fastest_growing_bound <- function(n_groups) {
  top <- ceiling(0.1 * n_groups)
  tibble(
    n_groups,
    top,
    z_bound = qlogis(mean((n_groups - top + 1):n_groups - 0.5) / n_groups)
  )
}

# The first and last months of the data, after truncation for the Land
# Registry lag, and its span in years
data_span <- function(data = ppd) {
  ends <- floor_date(range(data$`Date of Transfer`), "month")
  tibble(
    first_month = ends[1],
    last_month = ends[2],
    years = (interval(first_month, last_month) %/% months(1) + 1) / 12
  )
}

## After run_all(n_quantiles = 317, ...)
paper_values_317 <- function() {
  stopifnot(
    "The globals are not from run_all(n_quantiles = 317)" = last_run_quantiles ==
      317
  )
  tracked <- peak_statistics_tracked_Q_psqm

  # Average tracked kappa over the two cycles, from the grid medians (windows
  # with R^2 >= kappa_r2 in both cycles), for the cycle time at the three
  # truncations
  kappa_bar <- wave_peak_trajectories_Q_psqm |>
    filter(measure == grid_measures[["tracked"]]) |>
    pull(med) |>
    mean()

  # Each cycle's grid median of tracked kappa (tab:kappa_grid)
  kappa_1 <- wave_peak_trajectories_Q_psqm |>
    filter(measure == grid_measures[["tracked"]], cycle == "1") |>
    pull(med)
  kappa_2 <- wave_peak_trajectories_Q_psqm |>
    filter(measure == grid_measures[["tracked"]], cycle == "2") |>
    pull(med)

  # The band in which the tracked peak is observed: the retained range, less
  # one kernel bandwidth at each edge, where months are censored
  settings <- ridge_masked_Q_psqm_tracked$settings
  z_retained <- max(abs(ridge_masked_Q_psqm_tracked$ridge_df$z))
  z_edge <- z_retained - settings$bandwidth_z

  # The first cycle's months with the tracked peak censored at the lower edge,
  # before the 2009 restart
  censored_low <- ridge_masked_Q_psqm_tracked$peak_df |>
    filter(Date < max(settings$track_restarts), !peak_interior, z_peak < 0) |>
    pull(Date)

  # The second cycle's start: after the 2009 restart, the months with the
  # tracked peak censored at the upper edge and the uncensored months between
  # them; then the first uncensored month more than one bandwidth inside the
  # band, the peak having stayed within one bandwidth of its edge till then
  restart <- max(settings$track_restarts)
  after_restart <- ridge_masked_Q_psqm_tracked$peak_df |>
    filter(Date >= restart)
  censored_high <- after_restart |>
    filter(!peak_interior, z_peak > 0) |>
    pull(Date)
  between_high <- after_restart |>
    filter(Date < max(censored_high), !Date %in% censored_high) |>
    pull(Date)
  near_edge <- after_restart |>
    filter(Date > max(censored_high), uncensored)
  clear_from <- near_edge |>
    filter(z_peak < z_edge - settings$bandwidth_z) |>
    pull(Date) |>
    min()

  # Transactions per tail bin per month beyond q = 10^-4 (fig:tail_transactions)
  tail_counts <- tail_transactions_ppd |>
    filter(q_label == "10^-4")

  # The log-odds |z| of the outermost and second-outermost of the Q quantiles
  # (midpoints (i - 0.5) / Q), and of the resolvable margin, q_min = 10^-4
  z_outer <- qlogis(1 - c(0.5, 1.5) / settings$Q)
  z_q_min <- qlogis(1 - 1e-4)

  # The lowest decile's race-for-space setback (§7.3), whose peak month starts
  # the search for its return above the mean
  setback <- race_for_space_setback(capital_trace_Q_psqm)

  list(
    # Main text
    `fig:log-odds caption: minimum R^2 of the log-logistic fit (317 quantiles)` = min_r_squared(),
    `fig:log-odds caption (also §6, "its mean is level across the cycles"): mean slope s over every month to August 2009 and every month from September 2009` = slope_cycle_means(),
    `fig:log-odds caption, §3.2 and §6 (no number quoted; behind s "back close to" its starting value by the trough): slope s at the start (first month, first 12 months) and end (August 2009, 12 months to August 2009) of the first cycle` = slope_cycle_endpoints(),
    `§3.4 tab:statistics_trajectories, 317 columns (also fig:ridge_tracked caption, §3.6, §7.1 and §7.3): base windows; kappa, Kendall's tau, cycle time T, mu-dot and C1/C2 ratios` = bind_rows(
      !!grid_measures[["zstar_317"]] := base_window_table(
        kappa_estimates_Q_psqm,
        tau_results_Q_psqm,
        mu_estimates_Q_psqm
      ),
      !!grid_measures[["tracked"]] := base_window_table(
        tracked$kappa_estimates,
        tracked$tau_results,
        mu_estimates_Q_psqm
      ),
      .id = "measure"
    ),
    `§3.6: transactions per tail bin per month beyond q = 10^-4 in the full Price Paid Data (fig:tail_transactions), per tail and both: median, and 5th and 95th percentiles over months` = bind_rows(
      tail_counts,
      mutate(tail_counts, tail = "Both")
    ) |>
      summarise(
        months = n_distinct(Date),
        median = median(n),
        p05 = quantile(n, 0.05),
        p95 = quantile(n, 0.95),
        .by = tail
      ),
    `§3.6 (also §6, §8.2, §8.3): |z| of the outermost and next-outermost of the 317 quantiles, their spacing, and the years to cross the tail from the outermost to q_min = 10^-4 at the average tracked kappa` = tibble(
      z_outermost = z_outer[1],
      z_second = z_outer[2],
      spacing = z_outer[1] - z_outer[2],
      tail_years = (z_q_min - z_outer[1]) / kappa_bar
    ),
    `§3.6 and §7.2 (also fig:ridge_tracked and §8.3): the retained range |z| <= z_retained, the band |z| < z_edge in which the tracked peak is observed, and its width, under half the span in tab:assumptions` = tibble(
      z_retained = z_retained,
      z_edge = z_edge,
      width = 2 * z_edge
    ),
    `§3.6 (also §6, the simulation's κ = 1.065, and §8.4): cycle time at the three truncations, from the average of the two cycles' grid medians of tracked kappa (tab:kappa_grid)` = tibble(
      q_min = c(1e-3, 1e-4, 1e-5),
      kappa = kappa_bar,
      delta_z = 2 * qlogis(1 - q_min),
      T_years = delta_z / kappa
    ),
    `§3.6 (the span's end also §8.3): (z_q_min - z_edge) / κ₁, years from the censoring threshold to q_min = 10^-4 at the first cycle's grid median of tracked kappa; first cycle's lower-edge censored span; arrival at q_min from its start` = tibble(
      z_q_min = z_q_min,
      z_edge = z_edge,
      kappa_1 = kappa_1,
      years = (z_q_min - z_edge) / kappa_1,
      censored_from = min(censored_low),
      censored_to = max(censored_low),
      censored_months = length(censored_low),
      censored_years = censored_months / 12,
      arrival = censored_from %m+% months(round(12 * years))
    ),
    `§3.6: (z_q_min - z_edge) / κ₂, years from q_max to the censoring threshold at the second cycle's grid median of tracked kappa; after the 2009 restart, the upper-edge censored span, the gap in it, and the move clear of the threshold` = tibble(
      kappa_2 = kappa_2,
      years = (z_q_min - z_edge) / kappa_2,
      censored_from = min(censored_high),
      censored_to = max(censored_high),
      gap_from = min(between_high),
      gap_to = max(between_high),
      near_edge_z_min = min(near_edge$z_peak[near_edge$Date < clear_from]),
      clear_from = clear_from,
      clear_years = (interval(restart, clear_from) %/% months(1)) / 12
    ),
    `§5.1, §6 and §7.3: lowest decile's relative price index (value-weighted mean = 1), first-cycle peak` = capital_trace_Q_psqm |>
      filter(decile == 1, Date < trough_month) |>
      slice_max(rel_density, n = 1) |>
      dplyr::select(Date, rel_density),
    `§5.1 and §7.3: lowest decile's relative price index (value-weighted mean = 1), first month back above the mean after its race-for-space peak` = capital_trace_Q_psqm |>
      filter(decile == 1, Date > setback$peak_month, rel_density >= 1) |>
      slice_min(Date, n = 1) |>
      dplyr::select(Date, rel_density),
    `§7.2 (also the abstract and §2) and SM fig:london_shoulder caption: first and last months of the data after truncation for the Land Registry lag, its span in years, and the month of the London shoulder (the last month of the ridge)` = data_span() |>
      mutate(shoulder_month = max(ridge_masked_Q_psqm_tracked$peak_df$Date)),
    `§7.3 (also §5.1, behind "below the mean" in 2023, as the peak is below 1): lowest decile's relative price index, set back by the race for space: its peak over 2020-2023 and the month it regained that level` = setback,
    # §8.3 ridge_estimator
    `§8.3 (the ridge checks) and SM fig:london_shoulder caption: the rank threshold, the mean growth rank at the peak (share of the quantiles, small is fast) in the London shoulder month, and its largest over the base windows' uncensored months` = ridge_masked_Q_psqm_tracked$peak_df |>
      summarise(
        rank_max = settings$rank_max,
        shoulder_month = max(Date),
        shoulder_rank = rank_at_peak[Date == shoulder_month],
        base_window_max_rank = max(
          rank_at_peak[uncensored & !is.na(label_cycle(Date))]
        )
      ),
    `§8.3: kappa and correlation with the main track, over half-widths 0.3-3.0 and without the 2009 restart` = tracking_sensitivity_Q_psqm,
    `fig:317_peak_measures caption (§8.3) and §8.4: the fastest-growing 10% at 317 quantiles, the mean position of the fastest-growing top of n_groups, and its bound |z| in log-odds` = fastest_growing_bound(last_run_quantiles),
    `§8.3 text: correlation of the tracked peak with the fastest-growing 10% over uncensored months, per base window` = ridge_peak_comparison_Q_psqm |>
      filter(series == peak_labels[["tracked"]]) |>
      dplyr::select(series, cor_cycle_1, cor_cycle_2),
    `§8.3 text (also §6, the simulation's amplitudes in their ratio): ridge amplitude per base window, monthly mean (annual log return, quoted x100 as percentage points a year)` = growth_spread_by_cycle(
      ridge_masked_Q_psqm_tracked
    ) |>
      dplyr::select(cycle, months, amplitude),
    # §8.4 measure_wave_peak
    `§8.4 κ-grid paragraph (the IQRs don't overlap), §3.6 and fig:kappa_grid: kappa over the 325-window grid, 317 measures, median and IQR over the n_windows_r2 with R^2 >= kappa_r2 in both cycles` = wave_peak_trajectories_Q_psqm,
    `§8.4 tab:kappa_grid, 317 columns (also §3.4; uncensored row: "every window" in the κ-grid paragraph): medians of kappa (R^2 >= kappa_r2 in both cycles) and mu-dot (all windows), C1/C2 ratios, windows passing and with kappa_2 < kappa_1` = map(
      kappa_grids_Q_psqm[c("zstar_317", "tracked", "tracked_interior")],
      kappa_grid_table
    ) |>
      set_names(grid_measures[c("zstar_317", "tracked", "tracked_interior")]) |>
      list_rbind(names_to = "measure"),
    `§8.4, κ-grid paragraph (no number quoted; behind "no meaningful fit" and "wrong sign"): untracked peak, base-window kappa (> 0 is the wrong sign) and R^2; over the grid, pass_r2 and max_r2` = untracked_fit(
      ridge_masked_Q_psqm,
      parameters_psqm
    ),
    # §8.5 local_propagation
    `§8.5 tab:leadership_direction_values and the text after it (the range of prop_down, and median_disp as a share of the 317): direction of growth-rank leadership` = leadership_direction_values
  )
}

# Enough significant figures to round each value once, at the paper's precision
options(pillar.sigfig = 7)
paper_values_317() |> print()

## After run_all(n_quantiles = 10, ...)
paper_values_deciles <- function() {
  stopifnot(
    "The globals are not from run_all(n_quantiles = 10)" = last_run_quantiles ==
      10
  )
  list(
    `§2 (the trough, August 2009 throughout): the first month any decile's smoothed annual log return was positive after the 2008 correction began (every decile negative), the deciles positive then, the highest return and whether it is trough_month` = trough_2009_Q_psqm |>
      mutate(is_trough_month = trough == trough_month),
    `§3.4 tab:statistics_trajectories, deciles column (also §3.6, §7.1 and §7.3): base windows; kappa, Kendall's tau, cycle time T, mu-dot and C1/C2 ratios` = base_window_table(
      kappa_estimates_Q_psqm,
      tau_results_Q_psqm,
      mu_estimates_Q_psqm
    ),
    `§5.1: the 2023 fall, the months in which every decile's smoothed annual log return was negative, and the deepest low over them (quoted to one significant figure), its decile and month` = fall_2023_Q_psqm,
    `§5.2 (also §3.6, "spring 2008", and §6, the simulation's correction matched to it): the 2008 correction by decile, smoothed annual log return: its low over 2007-2009 and the month, and the first month it was negative` = correction_2008_Q_psqm,
    `§8.1 (after the exclusion of the latest month): late registration of new builds, their share of sales in the latest year and in 2018-2022; against the same deciles without new builds, the shortfall of the latest month's smoothed annual log return in the lowest three deciles (percentage points a year), whether the lowest decile grows fastest with and without them, the month from which the growth ranks differ, and the deciles whose ranks change` = new_build_lag_Q_psqm,
    `§8.4 (also §8.2, the outermost deciles' |z|): the fastest-growing 10% at decile resolution, the single fastest-growing decile, and its bound |z| in log-odds` = fastest_growing_bound(last_run_quantiles),
    `§8.4 κ-grid paragraph (the IQRs don't overlap) and fig:kappa_grid: kappa over the 325-window grid, deciles, median and IQR over the n_windows_r2 with R^2 >= kappa_r2 in both cycles` = kappa_grids_Q_psqm[[
      "zstar_10"
    ]]$wave_peak_trajectories,
    `§8.4 κ-grid paragraph: deciles, the windows with R^2 >= kappa_r2 in both cycles but kappa_2 >= kappa_1: their number, start shifts from the base windows (months) and the months they end` = grid_exceptions(
      kappa_grids_Q_psqm[["zstar_10"]]
    ),
    `§8.4 tab:kappa_grid, deciles column (also the κ-grid paragraph and §3.4): medians of kappa (R^2 >= kappa_r2 in both cycles) and mu-dot (all windows), C1/C2 ratios, windows passing and with kappa_2 < kappa_1` = kappa_grid_table(
      kappa_grids_Q_psqm[["zstar_10"]]
    ),
    `SM fig:10_log_odds caption: minimum R^2 of the log-logistic fit (deciles)` = min_r_squared()
  )
}

# paper_values_deciles() |> print()


## Animation; this take times so has its own independent call.

## UK map, with Bank Rate and the 2-year fixed mortgage rate below it (Data/BoE rates)
# monthly_median_la <- create_monthly_median(ppd, group_by_var = "Local Authority")
# create_map_animation(monthly_median_la)
