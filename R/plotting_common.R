# ============================================
# Shared plotting functions
# ============================================
# The response time and correct rate figures (Figures 3a, 4, 7a, 8) use the
# Cousineau-Morey within-participant CI (cm_ci() in utils_common.R); the
# response time difference panels (Figures 3b, 7b) use the 95% CI of the mean
# difference. Common style: theme_minimal, 12-pt black axis text, no minor
# grid lines.

# Display labels for location codes ("t0.3m"... and "near"/"mid"/"far").
distance_label_map <- c(
  "t0.3m" = "0.3 m", "t1.3m" = "1.3 m", "t2.3m" = "2.3 m",
  "near"  = "0.3 m", "mid"   = "1.3 m", "far"   = "2.3 m"
)

relabel_distance_cols <- function(df, cols) {
  df %>%
    mutate(across(all_of(cols), ~ factor(unname(distance_label_map[as.character(.x)]),
                                          levels = c("0.3 m", "1.3 m", "2.3 m"))))
}

# Display labels for the distance pairs of the distance discrimination task.
pair_label_map <- c(
  "near_mid" = "0.3 & 1.3 m", "near_far" = "0.3 & 2.3 m", "mid_far" = "1.3 & 2.3 m"
)

relabel_pair_col <- function(df, col = "pair") {
  df %>%
    mutate(across(all_of(col), ~ factor(unname(pair_label_map[as.character(.x)]),
                                         levels = c("0.3 & 1.3 m", "0.3 & 2.3 m", "1.3 & 2.3 m"))))
}

# Point + error bar + line plot of emmean / CI by x_var, dodged and
# coloured/shaped by group_var (Figures 3a, 4 and 8). The points where x_var
# equals group_var (the target at the standard or cued location) get a black
# outline: all points use the fillable shapes 21/24/22, and the outline comes
# from a second point layer that is visible only at those points (alpha 0
# elsewhere, so that position_dodge stays aligned with the other layers).
make_distance_plot <- function(df, x_var, group_var, y_label,
                                x_label = "Target location", plot_title = NULL,
                                legend_title = NULL,
                                color_values = plot_colors, color_labels = plot_labels_html) {
  df <- df %>% mutate(.is_ref = as.integer(as.character(.data[[x_var]]) == as.character(.data[[group_var]])))
  lyr_point <- list(
    geom_point(aes(fill = .data[[group_var]], alpha = 1 - .is_ref),
               position = position_dodge(.3), size = 4.5, stroke = .5),
    geom_point(aes(fill = .data[[group_var]], alpha = .is_ref),
               position = position_dodge(.3), size = 4.5, stroke = 1.3, color = "black", show.legend = FALSE),
    scale_alpha_identity(),
    scale_fill_manual(values = color_values, labels = color_labels))
  lyr_error <- geom_errorbar(aes(ymax = upper.CL, ymin = lower.CL),
                             position = position_dodge(.3), width = .2, linewidth = .5)
  lyr_line  <- geom_line(aes(group = .data[[group_var]]), position = position_dodge(.3), linewidth = .8)
  ggplot(df, aes(x = .data[[x_var]], y = emmean, shape = .data[[group_var]], color = .data[[group_var]])) +
    list(lyr_line, lyr_error, lyr_point) +
    scale_color_manual(values = color_values, labels = color_labels) +
    scale_shape_manual(values = c(21, 24, 22), labels = color_labels) +
    theme_minimal() +
    theme(panel.grid.minor = element_blank()) +
    theme(plot.title       = element_text(size = 12, hjust = .5),
          axis.title       = element_text(size = 12),
          axis.text.y      = element_text(size = 12, color = "black"),
          axis.text.x      = element_text(size = 12, color = "black"),
          axis.ticks       = element_line(color = "black"),
          legend.text      = element_markdown(size = 12),
          legend.direction = "horizontal",
          legend.position  = "bottom") +
    labs(title = plot_title, x = x_label, y = y_label, shape = legend_title, color = legend_title) +
    labs(fill = legend_title) +
    theme(legend.title = element_text(size = 12),
          legend.text  = element_markdown(size = 15, face = "bold"))
}

# Variant for Figure 7a: the three cued series (coloured, solid) plus the
# no-cue condition overlaid as a 4th series (gray, dashed, open circles).
# nocue_df has the same emmean/lower.CL/upper.CL columns as cued_df but no
# cue column (the no-cue values are identical in every SOA panel). The cued
# series' points where the target is at the cued location get a black
# outline, as in make_distance_plot(); the no-cue series is never outlined.
make_distance_plot_with_nocue <- function(cued_df, nocue_df, x_var = "target", group_var = "cue",
                                           y_label = "Response time [ms]",
                                           x_label = "Target location", plot_title = NULL,
                                           legend_title = "Cue location",
                                           color_values = plot_colors, color_labels = plot_labels_html,
                                           nocue_color = "#7F7F7F", nocue_label = "No cue") {
  nocue_html <- sprintf("<span style='color:%s;'>%s</span>", nocue_color, nocue_label)
  lev <- c(levels(cued_df[[group_var]]), nocue_label)
  d <- cued_df %>% mutate(series = as.character(.data[[group_var]])) %>%
    bind_rows(nocue_df %>% mutate(series = nocue_label)) %>%
    mutate(series = factor(series, levels = lev)) %>%
    mutate(.is_ref = as.integer(as.character(.data[[x_var]]) == as.character(series)))
  lyr_point <- list(
    geom_point(aes(fill = series, alpha = 1 - .is_ref), position = position_dodge(.3), size = 4.5, stroke = .5),
    geom_point(aes(fill = series, alpha = .is_ref), position = position_dodge(.3), size = 4.5, stroke = 1.3,
               color = "black", show.legend = FALSE),
    scale_alpha_identity(),
    scale_fill_manual(values = c(color_values, "white"), labels = c(color_labels, nocue_html)),
    labs(fill = legend_title))
  ggplot(d, aes(x = .data[[x_var]], y = emmean, shape = series, color = series, linetype = series)) +
    geom_line(aes(group = series), position = position_dodge(.3), linewidth = .8) +
    geom_errorbar(aes(ymax = upper.CL, ymin = lower.CL), position = position_dodge(.3), width = .2, linewidth = .5) +
    lyr_point +
    scale_color_manual(values = c(color_values, nocue_color), labels = c(color_labels, nocue_html)) +
    scale_shape_manual(values = c(21, 24, 22, 21), labels = c(color_labels, nocue_html)) +
    scale_linetype_manual(values = c("solid", "solid", "solid", "dashed"), labels = c(color_labels, nocue_html)) +
    theme_minimal() +
    theme(panel.grid.minor = element_blank()) +
    theme(plot.title       = element_text(size = 12, hjust = .5),
          axis.title       = element_text(size = 12),
          axis.text        = element_text(size = 12, color = "black"),
          axis.ticks       = element_line(color = "black"),
          legend.text      = element_markdown(size = 12),
          legend.direction = "horizontal",
          legend.position  = "bottom") +
    labs(title = plot_title, x = x_label, y = y_label,
         shape = legend_title, color = legend_title, linetype = legend_title) +
    theme(legend.title = element_text(size = 12),
          legend.text  = element_markdown(size = 15, face = "bold"))
}

# Response time difference by distance from a reference location (Figures 3b
# and 7b). d: one row per series x distance, as written to
# tables/summary_rt_difference.csv, with columns series, distance, mean, lower
# and upper. The value is each participant's median response time to a target
# minus that to the target at the reference location (the standard location in
# Experiment 1, the cued location in Experiment 2), averaged over participants.
# Series: targets farther from the listener than a 0.3 m or 1.3 m reference
# location (s03_away, s13_away; solid lines) and nearer than a 1.3 m or 2.3 m
# reference location (s13_toward, s23_toward; dashed lines). Colours and
# symbols denote the reference location, as in panel (a). The points at
# distance 0 (the reference location, 0 by definition) get a black outline.
# Series are offset horizontally by fixed amounts (position_dodge would
# misalign the series that have fewer points). Error bars: 95% CI of the mean
# difference (t distribution).
rt_difference_series <- c("s03_away", "s13_away", "s13_toward", "s23_toward")
make_rt_difference_plot <- function(d, plot_title = NULL,
                                    loc_title = "Standard", dir_title = "Target relative to standard",
                                    y_label = "Response time difference [ms]",
                                    x_label = "Shift from the standard location [m]",
                                    y_limits = c(-10, 200), y_breaks = seq(0, 200, 20),
                                    color_values = plot_colors, color_labels = plot_labels_html) {
  loc_of <- c(s03_away = "0.3 m", s13_away = "1.3 m", s13_toward = "1.3 m", s23_toward = "2.3 m")
  dir_of <- c(s03_away = "Farther", s13_away = "Farther", s13_toward = "Nearer", s23_toward = "Nearer")
  offset <- c(s03_away = -.09, s13_away = -.03, s13_toward = .03, s23_toward = .09)
  d <- d %>% mutate(series = factor(series, levels = rt_difference_series),
                    loc = factor(unname(loc_of[as.character(series)]), levels = c("0.3 m", "1.3 m", "2.3 m")),
                    dir = factor(unname(dir_of[as.character(series)]), levels = c("Farther", "Nearer")),
                    x = distance + unname(offset[as.character(series)]))
  ggplot(d, aes(x = x, y = mean, group = series)) +
    geom_hline(yintercept = 0, color = "gray50", linewidth = .4) +
    geom_line(aes(color = loc, linetype = dir), linewidth = .8) +
    geom_errorbar(aes(ymin = lower, ymax = upper, color = loc), width = .05, linewidth = .5,
                  linetype = "solid", na.rm = TRUE, show.legend = FALSE) +
    geom_point(aes(color = loc, fill = loc, shape = loc), data = filter(d, distance > 0),
               size = 4.5, stroke = .5) +
    geom_point(aes(fill = loc, shape = loc), data = filter(d, distance == 0), size = 4.5, stroke = 1.3,
               color = "black", show.legend = FALSE) +
    scale_color_manual(values = color_values, labels = color_labels, drop = FALSE) +
    scale_fill_manual(values = color_values, labels = color_labels, drop = FALSE) +
    scale_shape_manual(values = c(21, 24, 22), labels = color_labels, drop = FALSE) +
    scale_linetype_manual(values = c(Farther = "solid", Nearer = "dashed")) +
    scale_x_continuous(breaks = 0:2, labels = c("0", "1", "2"), expand = expansion(add = .3)) +
    scale_y_continuous(limits = y_limits, breaks = y_breaks, expand = c(0, 0)) +
    guides(color = guide_legend(order = 1), fill = guide_legend(order = 1), shape = guide_legend(order = 1),
           linetype = guide_legend(order = 2, theme = theme(legend.key.width = unit(1.8, "cm")))) +
    theme_minimal() +
    theme(panel.grid.minor = element_blank(),
          plot.title       = element_text(size = 12, hjust = .5),
          axis.title       = element_text(size = 12),
          axis.text        = element_text(size = 12, color = "black"),
          axis.ticks       = element_line(color = "black"),
          axis.line.y        = element_line(),   # same axis lines as the gg.gap panels
          axis.line.x.bottom = element_line(),
          legend.title     = element_text(size = 12),
          legend.text      = element_markdown(size = 15, face = "bold"),
          legend.direction = "horizontal",
          legend.position  = "bottom",
          legend.box       = "horizontal") +
    labs(title = plot_title, x = x_label, y = y_label,
         color = loc_title, fill = loc_title, shape = loc_title, linetype = dir_title)
}

# Wrap a plot WITHOUT an axis break so that its panel area coincides with that
# of gg.gap(g_ref, ...): gg.gap draws each segment without the y-axis title,
# stacks the segments with plot_grid(align = "v"), adds plot.margin =
# c(1, 2, 1, 1) cm and draws the y-axis title at the left edge. Here the column
# widths come from the gg.gap segments of g_ref, the rows above the panel from
# the upper segment and the rows below the panel from the lower segment (one
# break only).
gap_like <- function(g, g_ref, segments, ylim, tick_width) {
  seg_upper <- suppressMessages(
    g_ref + coord_cartesian(ylim = c(segments[2], ylim[2])) + theme(panel.border = element_blank()) +
      theme(axis.line.y = element_line(), axis.line.x.top = element_line(), legend.position = "none",
            axis.text.x = element_blank(), axis.ticks.x = element_blank(), axis.title.x = element_blank()) +
      scale_y_continuous(expand = c(0, 0), breaks = seq(segments[2], ylim[2], by = tick_width[2])) +
      ylab(label = NULL))
  seg_lower <- suppressMessages(
    g_ref + coord_cartesian(ylim = c(ylim[1], segments[1])) + theme(panel.border = element_blank()) +
      theme(axis.line.y = element_line(), axis.line.x.bottom = element_line(),
            plot.title = element_blank(), legend.position = "none") +
      scale_y_continuous(expand = c(0, 0), breaks = seq(ylim[1], segments[1], by = tick_width[1])) +
      ylab(label = NULL))
  gt_up <- ggplotGrob(seg_upper); gt_lo <- ggplotGrob(seg_lower)
  gt <- ggplotGrob(g + theme(legend.position = "none") + ylab(label = NULL))
  stopifnot(identical(dim(gt), dim(gt_up)), identical(dim(gt), dim(gt_lo)))
  p <- unique(gt$layout$t[gt$layout$name == "panel"])
  stopifnot(identical(p, unique(gt_up$layout$t[gt_up$layout$name == "panel"])))
  gt$widths <- grid::unit.pmax(gt_up$widths, gt_lo$widths)
  n <- length(gt$heights)
  gt$heights[seq_len(p - 1)] <- gt_up$heights[seq_len(p - 1)]
  gt$heights[(p + 1):n]      <- gt_lo$heights[(p + 1):n]
  angle <- if (is.null(g$theme$axis.title.y$angle)) 90 else g$theme$axis.title.y$angle
  plot_grid(plotlist = list(gt), ncol = 1) +
    theme(plot.margin = unit(c(top = 1, right = 2, bottom = 1, left = 1), "cm")) +
    draw_label(label = g$labels$y, x = 0, hjust = g$theme$axis.title.y$hjust, vjust = 0,
               fontfamily = g$theme$axis.title.y$family, fontface = g$theme$axis.title.y$face,
               size = g$theme$axis.title.y$size, angle = angle,
               lineheight = g$theme$axis.title.y$lineheight, colour = g$theme$axis.title.y$colour)
}

# Figures 3 and 7: (a) two gg.gap panels with an axis break (g_a1, g_a2) over
# (b) two panels without a break (g_b1, g_b2) of the same size and position.
# Each block draws its legend into the empty space below its panels. The
# figure is built under a null device so that ggplotGrob() does not open the
# default device (Rplots.pdf in the working directory). PNG, 150 dpi; for
# print resolution change `res` (the submitted files were made at 600 dpi).
save_gap_figure_split_with_panel_b <- function(g_a1, g_a2, g_b1, g_b2, dirs, file_name, segments, ylim,
                                                tick_width, width = 12, height = 10.7,
                                                rel_heights = c(0, 0.2, 0, 1),
                                                legend_y_a = .008, legend_y_b = .008, res = 150) {
  pdf(NULL)
  gap <- function(g) gg.gap(plot = g, segments = segments, ylim = ylim, tick_width = tick_width,
                            rel_heights = rel_heights)
  legend_a <- get_plot_component(g_a1, "guide-box-bottom", return_all = TRUE)
  block_a <- ggdraw() +
    draw_plot(plot_grid(gap(g_a1), gap(g_a2), ncol = 2), x = 0, y = 0, width = 1, height = 1) +
    draw_plot(legend_a, x = 0, y = legend_y_a, width = 1, height = .07)
  legend_b <- get_plot_component(g_b1, "guide-box-bottom", return_all = TRUE)
  block_b <- ggdraw() +
    draw_plot(plot_grid(gap_like(g_b1, g_a1, segments, ylim, tick_width),
                        gap_like(g_b2, g_a2, segments, ylim, tick_width), ncol = 2),
              x = 0, y = 0, width = 1, height = 1) +
    draw_plot(legend_b, x = 0, y = legend_y_b, width = 1, height = .07)
  combined <- plot_grid(block_a, NULL, block_b, ncol = 1, rel_heights = c(1, .04, 1),
                        labels = c("(a)", "", "(b)"), label_size = 18, label_fontface = "bold",
                        label_x = 0, hjust = 0)
  png(filename = file.path(dirs$figures, paste0(file_name, ".png")),
      width = width, height = height, units = "in", res = res)
  print(combined)
  dev.off()
  dev.off()  # the null device
}

# Figures 4 and 8: two pre-built ggplots side by side WITHOUT an axis break
# (correct rates on a 0-100% axis, so that the ceiling is visible), with one
# shared legend below the panels (taken from g1). PNG, 150 dpi.
save_split_figure <- function(g1, g2, dirs, file_name, width = 12, height = 5, res = 150) {
  legend <- get_plot_component(g1, "guide-box-bottom", return_all = TRUE)
  panels <- plot_grid(g1 + theme(legend.position = "none"), g2 + theme(legend.position = "none"), ncol = 2)
  combined <- plot_grid(panels, legend, ncol = 1, rel_heights = c(1, .08))
  png(filename = file.path(dirs$figures, paste0(file_name, ".png")),
      width = width, height = height, units = "in", res = res)
  print(combined)
  dev.off()
}

# Save one pre-built ggplot as a gg.gap axis-break figure (PNG, 150 dpi;
# Figure 9). For print-resolution output change `res` (e.g. 600).
save_gap_figure <- function(g, dirs, file_name, segments, ylim, tick_width,
                             width = 6, height = 5, rel_heights = c(0, 0.2, 0, 1),
                             legend_margin = NULL, res = 150) {
  gapped <- gg.gap(plot = g, segments = segments, ylim = ylim,
                    tick_width = tick_width, rel_heights = rel_heights)
  png(filename = file.path(dirs$figures, paste0(file_name, ".png")),
      width = width, height = height, units = "in", res = res)
  print(gapped)
  if (!is.null(legend_margin)) suppressWarnings(add.legend(plot = g, margin = legend_margin))
  dev.off()
}

# Save two pre-built ggplots side by side, each independently gg.gap'd,
# combined via cowplot (Figure 5).
save_gap_figure_split <- function(g1, g2, dirs, file_name, segments, ylim, tick_width,
                                   width = 9, height = 5, rel_heights = c(0, 0.2, 0, 1),
                                   legend_margin = NULL, res = 150) {
  p1 <- gg.gap(plot = g1, segments = segments, ylim = ylim, tick_width = tick_width, rel_heights = rel_heights)
  p2 <- gg.gap(plot = g2, segments = segments, ylim = ylim, tick_width = tick_width, rel_heights = rel_heights)
  combined <- plot_grid(p1, p2, ncol = 2)
  png(filename = file.path(dirs$figures, paste0(file_name, ".png")),
      width = width, height = height, units = "in", res = res)
  print(combined)
  if (!is.null(legend_margin)) suppressWarnings(add.legend(plot = g1, margin = legend_margin))
  dev.off()
}

# Raincloud (half-eye + boxplot + dots) of individual data, one distribution
# per level of x_var (Figures 5 and 9).
make_raincloud <- function(df, x_var, y_var, y_label, dots_binwidth,
                            fill_values = plot_colors,
                            x_label = "Target location",
                            x_axis_text_color = fill_values) {
  ggplot(df, aes(x = .data[[x_var]], y = .data[[y_var]], fill = .data[[x_var]], color = .data[[x_var]])) +
    stat_halfeye(adjust = .5, width = .6, justification = -.2,
                 .width = c(.5, .95), point_color = "black", alpha = .6) +
    geom_boxplot(width = .12, outlier.shape = NA, alpha = .5, color = "black") +
    stat_dots(side = "left", justification = 1.1, dotsize = 1, alpha = .5,
              binwidth = dots_binwidth, overflow = "compress") +
    scale_fill_manual(values = fill_values, guide = "none") +
    scale_color_manual(values = fill_values, guide = "none") +
    theme_minimal() +
    theme(panel.grid.minor = element_blank()) +
    theme(axis.title   = element_text(size = 12),
          axis.text.x  = element_text(size = 12, color = x_axis_text_color),
          axis.text.y  = element_text(size = 12, color = "black"),
          strip.text   = element_text(size = 12),
          panel.border = element_rect(color = "black", fill = NA, linewidth = 0.5)) +
    labs(x = x_label, y = y_label)
}
