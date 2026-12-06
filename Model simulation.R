## ------------------------------------------------------------------
## Travelling Wave Simulation
##
## Simulates the travelling wave in z-space (standardised log-price),
## constrained to a logistic distribution, and converts to quantile
## space.
##
## The model implements:
##   - Uniform advection of a localised growth RIDGE at speed κ in
##     z-space (a Gaussian bump, used here for definiteness)
##   - Log-logistic structure maintained by PARTIAL projection onto
##     the logistic manifold each step; this projection is what splits
##     the realised dynamics into aggregate drift (μ̇), reshaping (ṡ·z),
##     and the residual ridge — see §3.3. Outside the crash the only
##     applied growth is the ridge; drift and reshaping are emergent.
##   - Replicator dynamics (§4.2): the capital share is driven by
##     the applied growth relative to its capital-weighted mean, not
##     by the pull towards the fit. Divided by its share at the start
##     of the cycle, it travels with the ridge at speed κ
##   - Crash trigger (§3.6): activates when the wave peak reaches the
##     resolvable margin, Δz consumed, independent of growth amplitude
##   - Capital starts at shares of value, proportional to price as the
##     quantiles hold equal numbers of transactions (§4.2), and restarts at
##     them at the low point, the end of each imposed crash (§6). Growth is
##     zero from there to the trough, so the next wave starts from them, as
##     the relative price index (fig:relative_price_index) restarts at the
##     August 2009 trough
##   - The ridge's centre starts at z_max and ends at z_min, beyond the
##     outermost quantiles at |z| = 6.45, so the timing is set by κ and the
##     resolvable span (§3.6, §6). While the centre is beyond them, the
##     quantiles see only the ridge's flank
##
## The crash field itself is illustrative: it models the qualitative
## prediction of §5.2 (monotonic correction propagating upward from
## the margin) without claiming a derived functional form for the
## correction dynamics. Its rate and the speed of its front give 2008's
## fall by decile (§5.2). The recovery between cycles is similarly
## illustrative; the paper has one completed crash observation and does
## not propose a recovery mechanism.
##
## Cycle 2 uses a smaller growth amplitude, and so lower aggregate
## growth: 0.10 and 0.04 a year are in the ratio of the measured ridge
## amplitudes, 6.9 and 2.8 percentage points a year (§8.3, §6).
## The ordering is unchanged, as in the data (§2.1).
##
## All traversal timing is endogenous from κ and the distributional
## geometry. The initial μ and s are fitted from the empirical data.
##
## Prices are initialised at the empirical cross-sectional median
## prices from the first month of the price-per-square-metre dataset,
## and each month they are pulled 5% of the way back towards the
## logistic fit, which preserves the log-logistic shape (§6).
## ------------------------------------------------------------------

library(tidyverse)
library(slider)
library(patchwork)

## ── Empirical initial prices ───────────────────────────────────────
## The first month's median price per square metre at each of the 317
## quantiles (§6).

setwd("/Users/chrisbeech/Documents/UK housing analysis")

## The paper's five columns; the file also carries the characteristics used by
## the Bank of England replication scripts
psqm <- read_csv(
  "Data/pp-stampduty-psqm.csv",
  col_select = c(`Date of Transfer`, `Local Authority`, Region, `Property Type`, Price_inc_Stamp_Duty)
)

n_quantiles <- 317

initial_prices <-
  psqm |>
  mutate(Date = floor_date(`Date of Transfer`, "month")) |>
  filter(Date == min(Date)) |>
  mutate(quantile = ntile(Price_inc_Stamp_Duty, n_quantiles)) |>
  group_by(quantile) |>
  summarise(median_price = median(Price_inc_Stamp_Duty), .groups = "drop") |>
  arrange(quantile) |>
  pull(median_price)

## ── Parameters ──────────────────────────────────────────────────────

kappa <- 1.065 # advection speed in z-space (per year): the average rate of §3.6
sigma_width <- 2.0 # width of the Gaussian growth profile in z-space

## Cycle 1 growth parameters
g_amplitude_1 <- 0.10 # amplitude of the growth peak
crash_amplitude_1 <- 0.018 # monthly negative growth below the correction front
crash_length_1 <- 12 # months the correction lasts

## Cycle 2 growth parameters — a smaller amplitude, in the ratio of the
## measured ridge amplitudes (§8.3)
g_amplitude_2 <- 0.04 # smaller amplitude
crash_amplitude_2 <- 0.011 # monthly negative growth below the correction front
crash_length_2 <- 12 # months the correction lasts

## The correction front crosses the resolvable span, from the margin up, in
## 8 months. With the first cycle's rate, the annual return falls to -0.14 at
## the lowest decile and -0.10 at the highest, as in 2008 (§5.2)
crash_front_m <- 8

## Recovery duration (illustrative)
recovery_m <- 12

## ── Logistic coordinates ───────────────────────────────────────────
## Each quantile's midpoint, q, and its log-odds, z (§3.2).

q_vals <- ((1:n_quantiles) - 0.5) / n_quantiles
logit_q <- log(q_vals / (1 - q_vals))

## Log-logistic shape preservation: the share of the way prices are pulled
## back towards the month's logistic fit (§6)
shape_reversion <- 0.05

## ── Distribution boundaries and endogenous timing ──────────────────

## Distribution boundaries from §3.6 (truncation parameters,
## not grid resolution). The wave peak in z-space is continuous;
## the 317-quantile grid is for representation only.

q_min <- 1e-4
q_max <- 1 - q_min

z_full_lower <- log(q_min / (1 - q_min))
z_full_upper <- log(q_max / (1 - q_max))

delta_z_active <- z_full_upper - z_full_lower

## Shares of value: each quantile's price over the sum, as the quantiles hold
## equal numbers of transactions
value_shares <- function(lp) {
  w <- exp(lp - max(lp))
  w / sum(w)
}

## Simulation sizing: generous allocation for two full cycles
T_traversal_m <- round((delta_z_active / kappa) * 12)
n_months <- as.integer(
  2 * (T_traversal_m + max(crash_length_1, crash_length_2) + recovery_m) + 36
)

## ── Growth field in z-space ────────────────────────────────────────

growth_bump <- function(z, z_peak, amplitude) {
  amplitude * exp(-(z - z_peak)^2 / (2 * sigma_width^2))
}

## ── Crash field (illustrative, §5.2) ───────────────────────────
## Models the qualitative prediction of §5.2: a correction front
## propagates upward from the margin. Below the front, growth is negative
## at the same rate everywhere; above it, growth is zero. The front moves
## continuously, so in the month it arrives a segment falls for the share
## of the month it spends below it. The margin falls first and for
## longest, so the fall is largest there and smallest at the top, the
## monotonic crash ordering of 2008 (§5.2).

crash_field <- function(month, logit_q, z_min, delta_z, front_m, amplitude) {
  # When the front reaches each segment, in months from the start of the
  # correction, and the share of this month the segment spends below it
  reached <- front_m * (logit_q - z_min) / delta_z
  -amplitude * pmin(1, pmax(0, month - reached))
}

## ── Simulation ──────────────────────────────────────────────────────

log_price <- matrix(0, nrow = n_months, ncol = n_quantiles)
growth_rate <- matrix(0, nrow = n_months, ncol = n_quantiles)
capital_f <- matrix(0, nrow = n_months, ncol = n_quantiles)
s_t <- numeric(n_months)
mu_t <- numeric(n_months)
z_peak_t <- numeric(n_months)
phase <- character(n_months)
capital_reset <- logical(n_months)

# Initial log-prices from empirical data, and capital at their shares of value
log_price[1, ] <- log(initial_prices)
capital_f[1, ] <- value_shares(log_price[1, ])

# Fit initial μ and s from the empirical prices (s is implicit)
fit0 <- .lm.fit(cbind(1, logit_q), log_price[1, ])
mu_t[1] <- fit0$coefficients[1]
s_t[1] <- fit0$coefficients[2]

## State variables
z_peak_current <- z_full_upper
in_crash <- FALSE
in_recovery <- FALSE
crash_start <- NA
recovery_start <- NA
cycle_number <- 1L

z_peak_t[1] <- z_peak_current
phase[1] <- "Cycle 1"

for (t in 2:n_months) {
  reset_capital <- FALSE

  ## ── Crash trigger (§3.6) ─────────────────────────────────────────────
  ## The crash activates when the wave reaches the distributional
  ## boundary: the resolvable span Δz has been fully consumed.
  ## This is independent of growth amplitude (§2.1).

  wave_at_boundary <- z_peak_current <= z_full_lower

  if (!in_crash && !in_recovery && wave_at_boundary) {
    in_crash <- TRUE
    crash_start <- t
  }

  ## ── Crash → Recovery transition (illustrative) ──────────────────

  crash_len_now <- if (cycle_number >= 2L) crash_length_2 else crash_length_1
  if (in_crash && (t - crash_start) >= crash_len_now) {
    in_crash <- FALSE
    in_recovery <- TRUE
    recovery_start <- t
    reset_capital <- TRUE # the low point: capital restarts at shares of value
  }

  ## ── Recovery → New cycle transition (illustrative) ───────────────

  if (in_recovery && (t - recovery_start) >= recovery_m) {
    in_recovery <- FALSE
    z_peak_current <- z_full_upper
    cycle_number <- cycle_number + 1L
  }

  ## ── Select cycle parameters ─────────────────────────────────────

  c2 <- cycle_number >= 2L
  g_amp_now <- if (c2) g_amplitude_2 else g_amplitude_1
  crash_amp_now <- if (c2) crash_amplitude_2 else crash_amplitude_1

  ## ── Growth field ────────────────────────────────────────────────

  if (in_crash) {
    ## Crash (illustrative, §5.2)
    growth_rate[t, ] <- crash_field(
      t - crash_start + 1, # month of the correction, 1 = its first
      logit_q,
      z_full_lower,
      delta_z_active,
      crash_front_m,
      crash_amp_now
    )
  } else if (in_recovery) {
    ## Recovery (illustrative): zero growth
    growth_rate[t, ] <- 0
  } else {
    ## Normal: advect wave peak and apply growth bump
    z_peak_current <- z_peak_current - kappa / 12
    z_peak_current <- max(z_peak_current, z_full_lower)

    ## The bump is centred on the wave peak throughout. In the tails,
    ## beyond the outermost quantiles, the grid sees only its flank
    bump <- growth_bump(logit_q, z_peak_current, g_amp_now)

    growth_rate[t, ] <- bump / 12
  }

  ## ── Update log-prices ───────────────────────────────────────────

  log_price[t, ] <- log_price[t - 1, ] + growth_rate[t, ]

  ## ── Project onto log-logistic manifold ──────────────────────────
  ## A partial pull towards the month's fit, which leaves the fit, and so
  ## μ and s, unchanged (§6).

  fit <- .lm.fit(cbind(1, logit_q), log_price[t, ])
  mu_t[t] <- fit$coefficients[1]
  s_t[t] <- fit$coefficients[2]

  fitted_logistic <- mu_t[t] + s_t[t] * logit_q
  log_price[t, ] <- log_price[t, ] +
    shape_reversion * (fitted_logistic - log_price[t, ])

  ## ── Update capital share (replicator dynamics, §4.2) ──────────
  ## Euler

  # g_vec <- growth_rate[t, ]
  # g_mean <- sum(capital_f[t - 1, ] * g_vec)
  # capital_f[t, ] <- capital_f[t - 1, ] * (1 + g_vec - g_mean)
  # capital_f[t, ] <- pmax(capital_f[t, ], 1e-10)
  # capital_f[t, ] <- capital_f[t, ] / sum(capital_f[t, ])

  ## ── Update capital share (replicator dynamics, §4.2) ──────────
  ## Exact one-step solution of the replicator equation for monthly-
  ## constant g: f ∝ f·exp(g), normalised. The ḡ subtraction is
  ## absorbed by the normalisation, Z(t) (log Z is the month's integral
  ## of the capital-weighted mean of the applied growth), so the
  ## discrete panel equals the closed form sampled monthly, exactly.
  ## At the low point capital restarts at shares of value instead.

  if (reset_capital) {
    capital_f[t, ] <- value_shares(log_price[t, ])
  } else {
    capital_f[t, ] <- capital_f[t - 1, ] * exp(growth_rate[t, ])
    capital_f[t, ] <- capital_f[t, ] / sum(capital_f[t, ])
  }
  capital_reset[t] <- reset_capital

  ## ── Store state ─────────────────────────────────────────────────

  z_peak_t[t] <- z_peak_current
  if (in_crash) {
    phase[t] <- paste("Crash", cycle_number)
  } else if (in_recovery) {
    phase[t] <- paste("Recovery", cycle_number)
  } else {
    phase[t] <- paste("Cycle", cycle_number)
  }
}

## ── Trim to meaningful data ────────────────────────────────────────

last_month <- max(which(s_t > 0))
if (last_month < n_months) {
  n_months <- last_month
}

## Capital window: 1 until the first low point, then one more per reset
capital_window <- cumsum(capital_reset[1:n_months]) + 1

## ── Closed-form verification of the replicator panel  ─────────────
## Between resets only the replicator acts, so within each capital
## window the capital shares must satisfy
##   f(t) ∝ f(anchor) · exp( Σ g ),   renormalised each month,
## where the anchor is month 1 or the reset month, and the window runs
## to the month before the next reset. Recovery months after a reset
## are replicator months and are checked. With the exponential update
## agreement is exact to machine precision (the Euler update above
## would agree only to integrator accuracy, ~1e-5).

closed_form_check <- map(unique(capital_window), function(win) {
  months <- which(capital_window == win)
  anchor <- min(months)
  t1 <- max(months)
  if (t1 <= anchor) {
    return(NULL)
  }
  mths <- (anchor + 1L):t1
  G <- apply(growth_rate[mths, , drop = FALSE], 2, cumsum)
  if (is.null(dim(G))) {
    G <- matrix(G, nrow = 1L)
  }
  w <- sweep(exp(G), 2, capital_f[anchor, ], `*`)
  f_ref <- w / rowSums(w)
  tibble(
    window = win,
    months = paste0(min(mths), "-", t1),
    phase_start = phase[anchor],
    phase_end = phase[t1],
    max_abs_err = max(abs(f_ref - capital_f[mths, , drop = FALSE]))
  )
}) |>
  list_rbind()

print(closed_form_check)
stopifnot(all(closed_form_check$max_abs_err < 1e-12))

## ── Assemble results ───────────────────────────────────────────────

sim_data <- tibble(
  month = rep(1:n_months, each = n_quantiles),
  quantile = rep(1:n_quantiles, times = n_months),
  q = rep(q_vals, times = n_months),
  z = rep(logit_q, times = n_months),
  log_price = as.numeric(t(log_price[1:n_months, ])),
  growth = as.numeric(t(growth_rate[1:n_months, ])),
  capital_f = as.numeric(t(capital_f[1:n_months, ])),
  year = rep(1:n_months, each = n_quantiles) / 12
)

## ── Compute smoothed growth ranks (matching empirical methodology) ─

sim_ranked <- sim_data |>
  group_by(quantile) |>
  arrange(month) |>
  mutate(
    log_return = log_price - lag(log_price, 12),
    ma12 = slide_dbl(
      log_return,
      mean,
      .before = 5,
      .after = 6,
      .complete = FALSE
    ),
    ma2x12 = slide_dbl(ma12, mean, .before = 1, .after = 0, .complete = FALSE)
  ) |>
  ungroup() |>
  drop_na(ma2x12) |>
  group_by(month) |>
  mutate(growth_rank = row_number(desc(ma2x12))) |>
  ungroup()

## ── Decile aggregation ─────────────────────────────────────────────

sim_decile <- sim_ranked |>
  mutate(decile = ceiling(quantile / (n_quantiles / 10))) |>
  group_by(decile, month, year) |>
  summarise(
    ma2x12 = mean(ma2x12, na.rm = TRUE),
    .groups = "drop"
  ) |>
  group_by(month) |>
  mutate(growth_rank = row_number(desc(ma2x12))) |>
  ungroup()

## ── Wave peak trajectory ───────────────────────────────────────────

wave_peak_q <- sim_ranked |>
  group_by(month) |>
  slice_max(ma2x12, n = 1, with_ties = FALSE) |>
  ungroup() |>
  mutate(
    z_peak = logit_q[quantile],
    q_peak = q_vals[quantile]
  )

wave_peak_decile <- sim_decile |>
  group_by(month) |>
  slice_max(ma2x12, n = 1, with_ties = FALSE) |>
  ungroup() |>
  mutate(z_peak = log((decile - 0.5) / 10 / (1 - (decile - 0.5) / 10)))

## ── Plots ───────────────────────────────────────────────────────────
## Same look as the heat maps of Main analysis.R: growth ranks in
## plotly.js's RdBu stops (1 = fastest-growing, red), tiles edge to edge,
## no grid lines, each panel's quantity as its y-axis title, decile lines
## in ggplot's default hue (1 = lowest decile), legends at the bottom. The
## figure in the paper is saved to Graphs/Model simulation at
## 2400 x 1736 px, as every figure in Main analysis.R.

cat("Creating travelling wave simulation plots...\n")

graph_dir <- "Graphs/Model simulation"
dir.create(graph_dir, showWarnings = FALSE, recursive = TRUE)

plotly_rdbu <- c("#050AAC", "#6A89F7", "#BEBEBE", "#DCAA84", "#E6915A", "#B20A1C")
plotly_rdbu_values <- c(0, 0.35, 0.5, 0.6, 0.7, 1)

rank_fill <- scale_fill_gradientn(
  colours = plotly_rdbu,
  values = plotly_rdbu_values,
  transform = "reverse",
  breaks = 1:10,
  name = "Growth rank"
)

heatmap_theme <- theme_minimal() +
  theme(
    panel.grid = element_blank(),
    axis.text.y = element_blank(),
    axis.title.x = element_blank(),
    legend.position = "bottom",
    legend.key.width = unit(2.5, "cm"),
    legend.key.height = unit(0.25, "cm"),
    legend.title = element_text(vjust = 0.9)
  )

line_theme <- theme_minimal() +
  theme(
    axis.title.x = element_blank(),
    axis.text.x = element_blank(),
    panel.grid.minor = element_blank()
  )

# Every panel on the same simulated-years axis, edge to edge
x_limits <- c(0, n_months / 12)
x_axis <- scale_x_continuous(breaks = seq(5, 40, 5), expand = c(0, 0))
decile_colour <- list(
  labs(colour = "(1 = lowest decile)"),
  guides(colour = guide_legend(nrow = 1))
)

save_plot <- function(p, file) {
  # Legend entries at the 11 pt of the legend and axis titles, as in Main
  # analysis.R
  p <- p & theme(legend.text = element_text(size = rel(1)))
  print(p)
  ggsave(
    file.path(graph_dir, file),
    p,
    width = 2400 / 192,
    height = 1736 / 192,
    dpi = 192,
    bg = "white"
  )
}

# Growth ranks by decile, and at full resolution (not in the paper)
p_qspace <- sim_decile |>
  ggplot(aes(year, decile, fill = growth_rank)) +
  geom_raster() +
  x_axis +
  scale_y_continuous(expand = c(0, 0)) +
  coord_cartesian(xlim = x_limits) +
  rank_fill +
  labs(y = "Growth rank by decile") +
  heatmap_theme

p_qspace_full <- sim_ranked |>
  ggplot(aes(year, quantile, fill = growth_rank)) +
  geom_raster() +
  x_axis +
  scale_y_continuous(expand = c(0, 0)) +
  rank_fill +
  labs(y = "Quantile") +
  heatmap_theme

# Wave peak in z and q (not in the paper)
p_zpeak <- wave_peak_q |>
  ggplot(aes(year, z_peak)) +
  geom_point(size = 0.6, alpha = 0.4, colour = "steelblue") +
  labs(x = NULL, y = "z* = log(q*/(1-q*))") +
  theme_minimal()

p_qpeak <- wave_peak_q |>
  ggplot(aes(year, q_peak)) +
  geom_point(size = 0.6, alpha = 0.4, colour = "steelblue") +
  labs(x = NULL, y = "q* (wave peak quantile)") +
  theme_minimal()

# Annual log return by decile
p_returns <- sim_decile |>
  ggplot(aes(year, ma2x12, colour = factor(decile))) +
  geom_hline(yintercept = 0, linewidth = 0.3, colour = "grey50") +
  geom_line(linewidth = 0.6) +
  x_axis +
  coord_cartesian(xlim = x_limits) +
  decile_colour +
  labs(y = "Annual log return") +
  line_theme

# The capital panel is blank from the start of each crash to the low point,
# where capital restarts at shares of value. Each line ends in the crash's
# first month, before the correction front has reached the lowest quantile.
crash_month <- startsWith(phase[1:n_months], "Crash")
capital_shown <- !(crash_month & lag(crash_month, default = FALSE))

# First month of each month's capital window
window_start <- match(capital_window, capital_window)

# Capital share: each decile's share relative to its share at the start of
# its window, as fig:relative_price_index plots the relative price index, with
# the value-weighted mean at 1
capital_data <- sim_data |>
  mutate(decile = ceiling(quantile / (n_quantiles / 10))) |>
  group_by(decile, month, year) |>
  summarise(share = sum(capital_f), .groups = "drop") |>
  mutate(capital_window = capital_window[month]) |>
  group_by(decile, capital_window) |>
  mutate(capital_rel = share / share[month == window_start[month]]) |>
  ungroup() |>
  filter(capital_shown[month])

# One line per decile and window, as in fig:relative_price_index
p_capital <- capital_data |>
  ggplot(aes(
    year,
    capital_rel,
    colour = factor(decile),
    group = interaction(decile, capital_window)
  )) +
  geom_hline(yintercept = 1, linetype = "dashed", colour = "grey50") +
  geom_line(linewidth = 0.6) +
  x_axis +
  coord_cartesian(xlim = x_limits) +
  decile_colour +
  labs(y = "Capital share\nrelative to the start") +
  line_theme +
  theme(axis.text.x = element_text())

# The slope s(t) of the log-logistic fit
p_scale <- tibble(
  month = 1:n_months,
  s = s_t[1:n_months],
  year = (1:n_months) / 12
) |>
  filter(s > 0) |>
  ggplot(aes(year, s)) +
  geom_line(linewidth = 0.6, colour = "darkgreen") +
  x_axis +
  coord_cartesian(xlim = x_limits) +
  labs(y = "Slope, s") +
  line_theme

# Mean log price by decile (not in the paper)
decile_prices <- sim_data |>
  mutate(decile = ceiling(quantile / (n_quantiles / 10))) |>
  group_by(decile, month, year) |>
  summarise(log_price = mean(log_price), .groups = "drop")

p_prices <- decile_prices |>
  ggplot(aes(year, log_price, colour = factor(decile))) +
  geom_line(linewidth = 0.6) +
  decile_colour +
  labs(x = NULL, y = "Log price") +
  theme_minimal() +
  theme(legend.position = "bottom")

# The paper's figure: returns, growth rank, s(t) and capital share, on one
# time axis
p_combined <- (p_returns /
  (p_qspace + theme(axis.text.x = element_blank())) /
  p_scale /
  p_capital) +
  plot_layout(guides = "collect") &
  theme(legend.position = "bottom", legend.box = "vertical")

save_plot(p_combined, "Model simulation.png")
