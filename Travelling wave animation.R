# Re-start R session to ensure only the necessary libraries are attached
library(tidyverse)
library(slider)
library(ragg)
library(gifski)
library(av)
library(patchwork)

options(scipen = 100)

setwd("/Users/chrisbeech/Documents/UK housing analysis")

## Evaluates only the top-level assignments of the names given, so the
## script itself does not run
load_defs <- function(path, names) {
  walk(as.list(parse(path, keep.source = FALSE)), \(e) {
    if (
      is.call(e) &&
        identical(e[[1]], as.name("<-")) &&
        is.name(e[[2]]) &&
        as.character(e[[2]]) %in% names
    ) {
      eval(e, globalenv())
    }
  })
  found <- map_lgl(names, \(x) exists(x, envir = globalenv(), inherits = FALSE))
  if (!all(found)) rlang::abort(str_glue("Not found in {path}: {str_flatten_comma(names[!found])}"))
}

## web_safe_mp4() and its helpers, which make the MP4 play in iOS Safari
load_defs(
  "Main analysis.R",
  c("h264_levels", "read_uint", "uint32_bytes", "mp4_boxes", "mp4_box", "web_safe_mp4")
)

## The travelling wave as a GIF and an MP4: one frame per month, the growth
## of each of 317 price per square metre quantiles. At the top, absolute growth,
## which rises and falls with the boom and bust. In the middle, relative growth:
## the same growth less its value-weighted mean (§4.2), which takes out the boom
## and bust, so what moves is the bump of growth leadership travelling through 
## the price distribution. At the bottom, the relative price index
## (fig:relative_price_index), relative growth compounded by decile since the 
## start of the cycle, drawn up to the month shown. By accounting, it is each 
## decile's share of value relative to its share at the start of the cycle (§4.2).

## Settings
out_dir <- "Figures"
gif_file <- file.path(out_dir, "travelling-wave.gif")
mp4_file <- file.path(out_dir, "travelling-wave.mp4")
n_quantiles <- 317
z_max_abs <- 5 # log-odds window, as the ridge: quantiles 3-315 of 317
bandwidth_z <- 0.6 # the line's kernel bandwidth in log-odds, as the ridge
fps <- 12
hold_s <- 4 # pause on the latest month before the loop restarts
px <- c(width = 960, height = 1248) # both even, as the MP4 (yuv420p) requires
res <- 120
font <- "Helvetica" # in GitHub's font stack on a Mac, after the system font
preview_only <- FALSE # TRUE: save the months below as PNG stills, no GIF or MP4
preview_dates <- as_date(c(
  "2001-06-01",
  "2007-08-01",
  "2008-04-01",
  "2009-02-01",
  "2009-09-01",
  "2022-06-01",
  "2026-05-01"
))

## Periods labelled in the relative growth panel while the animation passes
## through them, shown at 1 / period_slow speed so the label can be read. The
## 'race for space' runs between the troughs in the value-weighted mean growth
## either side of its July 2022 peak: 4.4% in December 2021, when the growth
## leader leaves the wave for the top of the distribution, and -1.8% in
## October 2023.
periods <- tribble(
  ~start,
  ~end,
  ~label ,
  "2021-12-01",
  "2023-10-01" ,
  "COVID ‘race for space’:\nthe wave is interrupted"
) |>
  mutate(across(c(start, end), as_date))

period_slow <- 2

## Monthly medians at 317 quantiles and their 2x12-MA log return, as in
## create_monthly_median() in Main analysis.R (quantile, symmetric MA)
psqm <- read_csv(
  "Data/pp-stampduty-psqm.csv",
  col_select = c(`Date of Transfer`, Price_inc_Stamp_Duty)
)

## Truncate for the Land Registry lag, as in Main analysis.R: drop the month
## of the last Date of Transfer
last_complete <- floor_date(max(psqm$`Date of Transfer`), "month")

monthly_median <-
  psqm |>
  filter(`Date of Transfer` < last_complete) |>
  mutate(Date = floor_date(`Date of Transfer`, "month")) |>
  group_by(Date) |>
  mutate(quantile = ntile(Price_inc_Stamp_Duty, n_quantiles)) |>
  group_by(quantile, Date) |>
  summarise(
    median_price = median(Price_inc_Stamp_Duty),
    .groups = "drop"
  ) |>
  arrange(quantile, Date) |>
  group_by(quantile) |>
  mutate(
    log_return = log(median_price / lag(median_price, n = 12)),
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

## Relative growth is growth less its value-weighted mean, g - g_bar (§4.2).
## The quantiles hold equal numbers of transactions, so each one's share of the
## month's value is proportional to its median price. The mean is over all 317
## quantiles, as the relative price index, before the trim to the plotted range.
##
## The x-axis is each quantile's log-odds, as in the paper: the price
## distribution is close to log-logistic, so in log-odds the wave travels at a
## roughly constant rate rather than squeezing into the tails. The tick labels
## are percentiles.
wave <-
  monthly_median |>
  filter(!is.na(`2x12-MA_log_return`)) |>
  group_by(Date) |>
  mutate(
    g_bar = weighted.mean(`2x12-MA_log_return`, median_price),
    relative = `2x12-MA_log_return` - g_bar
  ) |>
  ungroup() |>
  mutate(z = qlogis((quantile - 0.5) / n_quantiles)) |>
  filter(abs(z) <= z_max_abs)

## The line: relative growth smoothed across quantiles onto a regular log-odds
## grid, as rw_nw_smooth() in Main analysis.R smooths the ridge
## (Nadaraya-Watson, Epanechnikov kernel)
nw_smooth <- function(x, y, h, grid) {
  map_dbl(grid, \(x0) {
    u <- (x - x0) / h
    w <- ifelse(abs(u) <= 1, 0.75 * (1 - u^2), 0)
    sum(w * y) / sum(w)
  })
}

z_grid <- seq(min(wave$z), max(wave$z), length.out = 301)

profiles <-
  wave |>
  group_by(Date) |>
  reframe(
    smooth = nw_smooth(z, relative, bandwidth_z, z_grid),
    z = z_grid
  ) |>
  ## The smooth is linear and its weights sum to one, so absolute growth's
  ## line is the relative line plus the value-weighted mean
  left_join(distinct(wave, Date, g_bar), by = "Date") |>
  mutate(absolute = smooth + g_bar)

dates <- sort(unique(wave$Date))

## The growth leader: the peak of the line
leader <-
  profiles |>
  group_by(Date) |>
  slice_max(smooth, n = 1, with_ties = FALSE) |>
  ungroup()

## The relative price index by decile (fig:relative_price_index), as
## run_decile_capital_trace() in Main analysis.R: each decile's share of value
## relative to its share at the start of its cycle. Each quantile starts at its
## share of value and grows with its cumulative growth (the unsmoothed annual
## log return, not the 2x12-MA of the panels above). The integral restarts at
## the trough, August 2009. All 317 quantiles, untrimmed.
capital_restart <- as_date("2009-08-01")

capital <-
  monthly_median |>
  filter(!is.na(log_return)) |>
  mutate(
    window = cut(
      Date,
      breaks = c(as_date("1995-01-01"), capital_restart, as_date("2030-01-01")),
      labels = FALSE
    )
  ) |>
  group_by(quantile, window) |>
  arrange(Date, .by_group = TRUE) |>
  mutate(
    cum_growth = cumsum(log_return) / 12,
    price0 = first(median_price)
  ) |>
  group_by(Date) |>
  mutate(
    f = price0 * exp(cum_growth) / sum(price0 * exp(cum_growth)),
    f0 = price0 / sum(price0)
  ) |>
  ungroup() |>
  mutate(decile = ceiling(quantile * 10 / n_quantiles)) |>
  group_by(Date, decile) |>
  summarise(
    window = first(window),
    rel_density = sum(f) / sum(f0),
    .groups = "drop"
  )

## The end of the index panel's caption: the month the lowest decile's index
## went back above the mean and has stayed, October 2025 (§5.1 and §7.3).
## It is the start of the index's current run at or above the mean, the same
## month as Main analysis.R's first month back above the mean after its
## race-for-space peak. The index panel's heading, that the lowest decile is
## now above the mean, rests on the same run. Its "as in the first cycle" is
## August 2005 to July 2009, when the lowest decile's index was above the mean.
lowest_decile <- capital |> filter(decile == 1) |> arrange(Date)
stopifnot(
  "The lowest decile's index is below the mean: revise the index panel's heading and caption" =
    last(lowest_decile$rel_density) >= 1
)
above_since <- lowest_decile$Date[max(which(lowest_decile$rel_density < 1)) + 1]

## Scales fixed across every frame, so the wave moves and the axes stay still.
## Each panel's y-axis spans every month's values, out to the gridlines either
## side of them, 10 points apart, with no expansion: the outer gridlines are
## the panel's top and bottom. The three panels, of equal height, then sit
## alike under their headings, with no blank band above the top gridline. The
## relative growth panel's largest value, +26 pp at the bottom of the market in
## August 2005, comes as the first cycle's wave reaches the lower edge (§3.6).
## Colour saturates at colour_bound, so ordinary months are not washed out.
enclosing_breaks <- function(x, step = 0.1) {
  seq(floor(min(x) / step), ceiling(max(x) / step)) * step
}
abs_breaks <- enclosing_breaks(profiles$absolute)
y_breaks <- enclosing_breaks(profiles$smooth)
capital_breaks <- enclosing_breaks(capital$rel_density)
colour_bound <- 0.15
percentile_breaks <- c(1, 5, 25, 50, 75, 95, 99)

plot_frame <- function(i) {
  dte <- dates[i]
  now <- profiles |> filter(Date == dte)
  period <- periods |> filter(start <= dte, end >= dte)

  ## 1. The header: the paper's title, and the month shown at the right, on
  ## the title's second line
  header <-
    ggplot() +
    labs(
      title = paste0(
        "The housing cycle as a travelling wave\n",
        "of relative growth through the price distribution"
      ),
      tag = format(dte, "%B %Y")
    ) +
    theme_void(base_size = 12, base_family = font) +
    theme(
      plot.title = element_text(face = "bold"),
      plot.title.position = "plot",
      # Raised by the title's descent, so the two share a baseline
      plot.tag = element_text(
        colour = "grey20",
        size = rel(1.2),
        hjust = 1,
        vjust = 0,
        margin = margin(b = 3)
      ),
      plot.tag.position = c(1, 0),
      plot.margin = margin(12, 16, 12, 12)
    )

  ## Shared by panels 2-4: each panel's heading, on top of it. It begins with
  ## the panel's name, and for relative growth and the index says what the
  ## panel shows. Absolute growth's is the name alone, which needs no
  ## explanation, unlike the other two (a claim about the 2008 correction
  ## didn't match the panel). At the base size, so the longest, the index's,
  ## fits on one line, ending 45 px short of the panel's right edge. The margin leaves room for
  ## the top tick label, centred on the panel's top edge: the heading's
  ## baseline sits 30 px (18 pt at res = 120) above the panel's top gridline.
  heading <- element_text(
    colour = "grey15",
    size = rel(1),
    margin = margin(b = 15.6)
  )

  ## Shared by panels 2-4: each panel's description, underneath it
  description <- element_text(
    hjust = 0,
    colour = "grey30",
    size = rel(0.75),
    lineheight = 1.1,
    margin = margin(t = 6)
  )

  ## Shared by panels 2 and 3: the value-weighted mean, a dashed line at its
  ## level in the absolute panel and at zero in the relative one
  mean_line <- function(y) {
    geom_hline(
      yintercept = y,
      linetype = "dashed",
      linewidth = 0.4,
      colour = "grey35"
    )
  }

  ## Shared by panels 2-4: the y-axis titles (and the decile legend's), smaller
  ## and lighter than the panel titles so they don't compete with them. The
  ## y-axis titles are on two lines, so each fits its panel's height.
  axis_title <- element_text(colour = "grey30", size = rel(0.85))

  ## 2. Absolute growth: the same bars as the relative panel below, lifted or
  ## dropped by the value-weighted mean. Prices falling blue, rising red.
  abs_plot <- ggplot(now, aes(x = z)) +
    labs(
      title = "Absolute growth",
      x = NULL,
      y = "Annual\ngrowth",
      caption = paste0(
        "Annual log return (13-month symmetric moving average) of the monthly ",
        "median price per square metre, across the price distribution.\n",
        "Prices include Stamp Duty. ",
        "Horizontal axis: percentiles, on a log-odds scale. ",
        "Dashed: the value-weighted mean."
      )
    ) +
    geom_col(
      aes(y = absolute, fill = absolute),
      width = diff(z_grid[1:2]) * 1.05
    ) +
    geom_hline(yintercept = 0, linewidth = 0.3, colour = "grey60") +
    mean_line(now$g_bar[1]) +
    geom_line(aes(y = absolute), linewidth = 0.9, colour = "grey10") +
    scale_fill_distiller(
      palette = "RdBu",
      limits = c(-colour_bound, colour_bound),
      oob = scales::squish,
      guide = "none"
    ) +
    scale_x_continuous(
      breaks = qlogis(percentile_breaks / 100),
      labels = percentile_breaks,
      expand = expansion(0)
    ) +
    scale_y_continuous(
      breaks = abs_breaks,
      labels = scales::label_number(
        scale = 100,
        suffix = "%",
        style_positive = "plus"
      ),
      expand = expansion(0)
    ) +
    # Unclipped, so the gridlines on the panel's top and bottom edges are
    # drawn whole
    coord_cartesian(
      xlim = range(z_grid),
      ylim = range(abs_breaks),
      clip = "off"
    ) +
    theme_minimal(base_size = 12, base_family = font) +
    theme(
      panel.grid.minor = element_blank(),
      plot.title = heading,
      plot.title.position = "plot",
      axis.title.y = axis_title,
      plot.caption = description,
      plot.caption.position = "plot",
      plot.margin = margin(4, 16, 8, 12)
    )

  ## 3. Relative growth: growth less its value-weighted mean
  wave_plot <- ggplot(now, aes(x = z)) +
    labs(
      title = paste0(
        "Relative growth: leadership begins at the highest-priced end and ",
        "moves down to the lowest."
      ),
      x = NULL,
      y = "Relative to the\nvalue-weighted mean",
      caption = paste0(
        "The same growth less its value-weighted mean. Line: the ",
        "kernel-smoothed profile (Nadaraya–Watson, bandwidth ",
        bandwidth_z,
        "). Dot: the growth\n",
        "leader, erratic when weak growth varies little ",
        "across the distribution."
      )
    ) +
    # Above-mean growth red, as on the paper's heat maps
    geom_col(aes(y = smooth, fill = smooth), width = diff(z_grid[1:2]) * 1.05) +
    mean_line(0) +
    # The period's label, its text set in `periods` at the top. Right-aligned
    # with the month shown in the header.
    (if (nrow(period) == 1) {
      annotate(
        "text",
        x = max(z_grid),
        y = 0.7 * max(y_breaks),
        label = period$label,
        hjust = 1,
        family = font,
        size = 11 / .pt,
        lineheight = 1.1,
        colour = "grey15"
      )
    }) +
    geom_line(aes(y = smooth), linewidth = 0.9, colour = "grey10") +
    geom_point(
      data = leader |> filter(Date == dte),
      aes(y = smooth),
      size = 2.8,
      colour = "grey10"
    ) +
    scale_fill_distiller(
      palette = "RdBu",
      limits = c(-colour_bound, colour_bound),
      oob = scales::squish,
      guide = "none"
    ) +
    scale_x_continuous(
      breaks = qlogis(percentile_breaks / 100),
      labels = percentile_breaks,
      expand = expansion(0)
    ) +
    scale_y_continuous(
      breaks = y_breaks,
      labels = scales::label_number(
        scale = 100,
        suffix = " pp",
        style_positive = "plus"
      ),
      expand = expansion(0)
    ) +
    # Unclipped, so the gridlines on the panel's top and bottom edges are
    # drawn whole, as is the leader's dot at either end of the distribution
    coord_cartesian(
      xlim = range(z_grid),
      ylim = range(y_breaks),
      clip = "off"
    ) +
    theme_minimal(base_size = 12, base_family = font) +
    theme(
      panel.grid.minor = element_blank(),
      plot.title = heading,
      plot.title.position = "plot",
      axis.title.y = axis_title,
      plot.caption = description,
      plot.caption.position = "plot",
      plot.margin = margin(12, 16, 8, 12)
    )

  ## 4. Relative price index: fig:relative_price_index so far, with a dot at
  ## each decile's current value. Colours are ggplot's default hue by decile,
  ## as in the paper.
  so_far <- capital |> filter(Date <= dte)

  capital_plot <-
    ggplot(so_far, aes(x = Date, y = rel_density, colour = factor(decile))) +
    labs(
      title = paste0(
        "Relative price index: the lowest decile, reached last, is now above ",
        "the mean, as in the first cycle."
      ),
      x = NULL,
      y = "Relative to the\nvalue-weighted mean",
      colour = "Decile (1 = lowest)",
      caption = paste0(
        "Each decile's price growth since the start of the cycle, against the ",
        "value-weighted mean (dashed line), from the unsmoothed annual\n",
        "log return. ",
        "The index restarts at the August 2009 trough. ",
        "The lowest decile has been back above the mean since ",
        format(above_since, "%B %Y"),
        "."
      )
    ) +
    geom_hline(yintercept = 1, linetype = "dashed", colour = "grey50") +
    geom_line(aes(group = interaction(decile, window))) +
    geom_point(data = so_far |> filter(Date == dte), size = 1.8) +
    # The index's whole span, as in the paper: from the first annual return,
    # January 1996, six months before the first frame, which waits for the
    # 13-month moving average
    scale_x_date(
      breaks = as_date(paste0(seq(2000, 2025, 5), "-01-01")),
      date_labels = "%Y",
      limits = range(capital$Date)
    ) +
    scale_y_continuous(
      breaks = capital_breaks,
      limits = range(capital_breaks),
      expand = expansion(0)
    ) +
    # Unclipped, so the gridlines on the panel's top and bottom edges are
    # drawn whole, as are the dots at the index's lowest and highest months,
    # within a point of an edge
    coord_cartesian(clip = "off") +
    guides(colour = guide_legend(nrow = 1)) +
    theme_minimal(base_size = 12, base_family = font) +
    theme(
      panel.grid.minor = element_blank(),
      plot.title = heading,
      plot.title.position = "plot",
      legend.position = "bottom",
      legend.title = axis_title,
      axis.title.y = axis_title,
      plot.caption = description,
      plot.caption.position = "plot",
      plot.margin = margin(12, 16, 8, 12)
    )

  ## 5. The links, GitHub and Zenodo's concept DOI,
  ## which always resolves to the latest version.
  links <-
    ggplot() +
    labs(
      title = paste0(
        "Paper: doi.org/10.5281/zenodo.17841584  ·  ",
        "Code: github.com/chris-beech-housing"
      )
    ) +
    theme_void(base_size = 12, base_family = font) +
    theme(
      plot.title = element_text(size = rel(0.85), colour = "grey20"),
      plot.title.position = "plot",
      plot.margin = margin(4, 16, 0, 12)
    )

  header /
    abs_plot /
    wave_plot /
    capital_plot /
    links +
    # The three panels of equal height
    plot_layout(heights = c(0, 1, 1, 1, 0)) +
    ## 6. Only the copyright notices at the very bottom
    plot_annotation(
      caption = paste0(
        "© Christopher Beech, CC BY 4.0 License.\n\n",
        "Contains HM Land Registry data © Crown copyright and database right ",
        "2021. This data is licensed under the Open Government Licence v3.0.\n",
        "Contains OS data © Crown copyright and database right 2026. ",
        "Contains Royal Mail data © Royal Mail copyright and database right ",
        "2026.\n",
        "Source: Office for National Statistics licensed under the Open ",
        "Government Licence v.3.0."
      ),
      theme = theme(
        plot.caption = element_text(
          family = font,
          hjust = 0,
          colour = "grey45",
          size = 8.4,
          margin = margin(t = 4)
        ),
        plot.caption.position = "plot",
        plot.margin = margin(5.5, 5.5, 5.5, 5.5)
      )
    )
}

save_frame <- function(i, file) {
  ggsave(
    file,
    plot_frame(i),
    width = px[["width"]] / res,
    height = px[["height"]] / res,
    dpi = res,
    device = agg_png,
    bg = "white"
  )
  file
}

dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

if (preview_only) {
  walk(preview_dates, \(d) {
    save_frame(
      match(d, dates),
      file.path(
        out_dir,
        sprintf("Travelling wave animation %s.png", format(d, "%Y-%m"))
      )
    )
  })
} else {
  ## One PNG per month, stitched into the GIF and the MP4, then deleted.
  ## Labelled months are repeated, slowing the animation through them.
  frame_dir <- file.path(out_dir, "animation_frames")
  dir.create(frame_dir, showWarnings = FALSE)

  frames <- map_chr(
    seq_along(dates),
    \(i) save_frame(i, file.path(frame_dir, sprintf("frame_%03d.png", i))),
    .progress = TRUE
  )

  labelled <- map_lgl(dates, \(d) any(periods$start <= d & periods$end >= d))
  frames <- rep(frames, ifelse(labelled, period_slow, 1))
  frames <- c(frames, rep(last(frames), hold_s * fps))

  # gifski(
  #   frames,
  #   gif_file = gif_file,
  #   width = px[["width"]],
  #   height = px[["height"]],
  #   delay = 1 / fps
  # )

  ## Stitch frames into an MP4 video. The colours go to YUV with the BT.709
  ## matrix, which players assume for untagged HD video; av's default, BT.601,
  ## plays back with the reds shifted towards orange.
  av_encode_video(
    input = frames,
    output = mp4_file,
    framerate = fps,
    vfilter = "scale=out_color_matrix=bt709:out_range=tv,format=yuv420p"
  )

  ## Declare the H.264 level of 12 frames a second, not av's 1000, so the
  ## video plays in iOS Safari (web_safe_mp4() in Main analysis.R)
  web_safe_mp4(mp4_file, fps)

  unlink(frame_dir, recursive = TRUE)
}
