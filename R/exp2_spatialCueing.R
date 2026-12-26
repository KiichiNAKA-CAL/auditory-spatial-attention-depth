# ============================================
# Experiment 2: Spatial cueing task (Tables 3-4, Figures 7-8)
# ============================================
# Cued trials: 3-way RM-ANOVA (SOA x cue location x target location) on the
# per-participant median RT of correct trials and on the error rate; Holm-
# adjusted post hoc comparisons; inclusion Bayes factors across matched models.
# No-cue trials: separate 1-way RM-ANOVA (target location). Cued vs. no-cue
# trials: 2-way RM-ANOVA (cue condition x target location; Results text).
# Cousineau-Morey within-participant CIs, and response time differences from
# the cued location (Figure 7b).

dirs2 <- create_output_dirs(file.path(dir_output_root, "exp2_spatialCueing"))

# --- 1. Trial-level data -----------------------------------------------------
data_all2 <- read.csv("data/exp2_spatial_cueing.csv") %>%
  mutate(
    SOA    = factor(if_else(is.na(soa_ms), "nocue", paste0(soa_ms, "ms")),
                    levels = c("100ms", "400ms", "nocue")),
    cue    = factor(if_else(is.na(cue_location), "nocue", sprintf("t%.1fm", cue_location)),
                    levels = c("t0.3m", "t1.3m", "t2.3m", "nocue")),
    target = loc_code(target_location),
    participant = factor(participant),
    rt_ms  = rt_s * 1000,
    # trials without a response within 2 s (correct = NA) count as neither
    # correct nor incorrect and are left out of the denominator of the error rate
    is_error = !is.na(correct) & correct == 0
  )

cat("[Exp2 SpatialCueing] participants:", n_distinct(data_all2$participant),
    "  trials:", nrow(data_all2), "\n")

data_cue2   <- data_all2 %>% filter(SOA != "nocue")
data_nocue2 <- data_all2 %>% filter(SOA == "nocue")

# --- 2. Cell values ----------------------------------------------------------
error_rate_cue2 <- data_cue2 %>%
  group_by(participant, SOA, cue, target) %>%
  summarise(total_trials = n(), responded_trials = sum(!is.na(correct)), error_trials = sum(is_error),
            error_rate = error_trials / responded_trials, .groups = "drop") %>%
  mutate(SOA = factor(SOA, levels = c("100ms", "400ms")),
         cue = factor(cue, levels = c("t0.3m", "t1.3m", "t2.3m")),
         target = factor(target, levels = c("t0.3m", "t1.3m", "t2.3m")))

error_rate_nocue2 <- data_nocue2 %>%
  group_by(participant, target) %>%
  summarise(total_trials = n(), responded_trials = sum(!is.na(correct)), error_trials = sum(is_error),
            error_rate = error_trials / responded_trials, .groups = "drop") %>%
  mutate(target = factor(target, levels = c("t0.3m", "t1.3m", "t2.3m")))

correct_cue2   <- data_cue2   %>% filter(!is.na(correct) & correct == 1)
correct_nocue2 <- data_nocue2 %>% filter(!is.na(correct) & correct == 1)

median_rt_cue2 <- correct_cue2 %>%
  group_by(participant, SOA, cue, target) %>%
  summarise(median_rt = median(rt_ms), n_trials = n(), .groups = "drop") %>%
  mutate(SOA = factor(SOA, levels = c("100ms", "400ms")),
         cue = factor(cue, levels = c("t0.3m", "t1.3m", "t2.3m")),
         target = factor(target, levels = c("t0.3m", "t1.3m", "t2.3m")))

median_rt_nocue2 <- correct_nocue2 %>%
  group_by(participant, target) %>%
  summarise(median_rt = median(rt_ms), n_trials = n(), .groups = "drop") %>%
  mutate(target = factor(target, levels = c("t0.3m", "t1.3m", "t2.3m")))

cat("[Exp2 SpatialCueing] correct trials analysed: cued", nrow(correct_cue2), " no-cue", nrow(correct_nocue2), "\n")

write.csv(median_rt_cue2,    file.path(dirs2$tables, "median_rt_by_condition_cue.csv"),   row.names = FALSE)
write.csv(median_rt_nocue2,  file.path(dirs2$tables, "median_rt_by_target_nocue.csv"),    row.names = FALSE)
write.csv(error_rate_cue2,   file.path(dirs2$tables, "error_rate_by_condition_cue.csv"),  row.names = FALSE)
write.csv(error_rate_nocue2, file.path(dirs2$tables, "error_rate_by_target_nocue.csv"),   row.names = FALSE)

# --- 3. Summary tables and within-participant CIs (Table 3) ------------------
summary_median_rt_cue2 <- median_rt_cue2 %>% group_by(SOA, cue, target) %>%
  summarise(M_ms = round(mean(median_rt), 1), SD = round(sd(median_rt), 1), .groups = "drop")
summary_median_rt_nocue2 <- median_rt_nocue2 %>% group_by(target) %>%
  summarise(M_ms = round(mean(median_rt), 1), SD = round(sd(median_rt), 1), .groups = "drop")
summary_error_rate_cue2 <- error_rate_cue2 %>% group_by(SOA, cue, target) %>%
  summarise(M_pct = round(mean(error_rate) * 100, 1), SD = round(sd(error_rate) * 100, 1), .groups = "drop")
summary_error_rate_nocue2 <- error_rate_nocue2 %>% group_by(target) %>%
  summarise(M_pct = round(mean(error_rate) * 100, 1), SD = round(sd(error_rate) * 100, 1), .groups = "drop")

write.csv(summary_median_rt_cue2,    file.path(dirs2$tables, "summary_median_rt_cue.csv"),    row.names = FALSE)
write.csv(summary_median_rt_nocue2,  file.path(dirs2$tables, "summary_median_rt_nocue.csv"),  row.names = FALSE)
write.csv(summary_error_rate_cue2,   file.path(dirs2$tables, "summary_error_rate_cue.csv"),   row.names = FALSE)
write.csv(summary_error_rate_nocue2, file.path(dirs2$tables, "summary_error_rate_nocue.csv"), row.names = FALSE)

write.csv(cm_ci(median_rt_cue2, "median_rt", c("SOA", "cue", "target")),
          file.path(dirs2$tables, "cm_ci_median_rt_cue.csv"), row.names = FALSE)
write.csv(cm_ci(error_rate_cue2, "error_rate", c("SOA", "cue", "target")),
          file.path(dirs2$tables, "cm_ci_error_rate_cue.csv"), row.names = FALSE)
write.csv(cm_ci(median_rt_nocue2, "median_rt", "target"),
          file.path(dirs2$tables, "cm_ci_median_rt_nocue.csv"), row.names = FALSE)
write.csv(cm_ci(error_rate_nocue2, "error_rate", "target"),
          file.path(dirs2$tables, "cm_ci_error_rate_nocue.csv"), row.names = FALSE)

# --- 4. RM-ANOVAs (Table 4) --------------------------------------------------
# anova_*.csv: Greenhouse-Geisser corrected; anova_*_uncorrected.csv: no
# correction. The manuscript reports corrected values only for effects whose
# Mauchly test is significant (sphericity_*.csv).
anova_median_rt_cue2   <- aov_ez(id = "participant", dv = "median_rt",  data = median_rt_cue2,  within = c("SOA", "cue", "target"))
anova_error_rate_cue2  <- aov_ez(id = "participant", dv = "error_rate", data = error_rate_cue2, within = c("SOA", "cue", "target"))
anova_median_rt_nocue2  <- aov_ez(id = "participant", dv = "median_rt",  data = median_rt_nocue2,  within = "target")
anova_error_rate_nocue2 <- aov_ez(id = "participant", dv = "error_rate", data = error_rate_nocue2, within = "target")

cat("[Exp2 SpatialCueing] === ANOVA: median RT (cued) ===\n");   print(nice(anova_median_rt_cue2, es = c("pes", "ges")))
cat("\n[Exp2 SpatialCueing] === ANOVA: error rate (cued) ===\n"); print(nice(anova_error_rate_cue2, es = c("pes", "ges")))
cat("\n[Exp2 SpatialCueing] === ANOVA: median RT (no cue) ===\n");  print(nice(anova_median_rt_nocue2, es = c("pes", "ges")))
cat("\n[Exp2 SpatialCueing] === ANOVA: error rate (no cue) ===\n"); print(nice(anova_error_rate_nocue2, es = c("pes", "ges")))

write_anova_trio <- function(fit, tag) {
  write.csv(nice(fit, es = c("pes", "ges")), file.path(dirs2$anova, paste0("anova_", tag, ".csv")), row.names = FALSE)
  write.csv(nice(fit, correction = "none", es = c("pes", "ges")), file.path(dirs2$anova, paste0("anova_", tag, "_uncorrected.csv")), row.names = FALSE)
  write.csv(make_sphericity_table(fit), file.path(dirs2$anova, paste0("sphericity_", tag, ".csv")), row.names = FALSE)
}
write_anova_trio(anova_median_rt_cue2,    "median_rt_cue")
write_anova_trio(anova_error_rate_cue2,   "error_rate_cue")
write_anova_trio(anova_median_rt_nocue2,  "median_rt_nocue")
write_anova_trio(anova_error_rate_nocue2, "error_rate_nocue")

# --- 5. Post hoc comparisons (Holm-adjusted paired t tests on the EMMs) ------
posthoc_target_median_rt2        <- pairs(emmeans(anova_median_rt_cue2, ~ target), adjust = "holm")
posthoc_soa_median_rt2           <- pairs(emmeans(anova_median_rt_cue2, ~ SOA), adjust = "holm")
posthoc_target_by_soa_median_rt2 <- pairs(emmeans(anova_median_rt_cue2, ~ target | SOA), adjust = "holm")   # simple effects of target at each SOA
posthoc_soa_by_target_median_rt2 <- pairs(emmeans(anova_median_rt_cue2, ~ SOA | target), adjust = "holm")   # SOA difference for each target
posthoc_soa_error_rate2          <- pairs(emmeans(anova_error_rate_cue2, ~ SOA), adjust = "holm")

write.csv(as.data.frame(posthoc_target_median_rt2),        file.path(dirs2$posthoc, "posthoc_target_median_rt.csv"), row.names = FALSE)
write.csv(as.data.frame(posthoc_soa_median_rt2),           file.path(dirs2$posthoc, "posthoc_soa_median_rt.csv"), row.names = FALSE)
write.csv(as.data.frame(posthoc_target_by_soa_median_rt2), file.path(dirs2$posthoc, "posthoc_target_by_soa_median_rt.csv"), row.names = FALSE)
write.csv(as.data.frame(posthoc_soa_by_target_median_rt2), file.path(dirs2$posthoc, "posthoc_soa_by_target_median_rt.csv"), row.names = FALSE)
write.csv(as.data.frame(posthoc_soa_error_rate2),          file.path(dirs2$posthoc, "posthoc_soa_error_rate.csv"), row.names = FALSE)

# --- 5b. Cued vs. no-cue trials (Results text) -------------------------------
# 2-way RM-ANOVA (cue condition x target location) testing whether responses
# were faster with a cue than without one and whether that difference depended
# on the target location. Cue condition has three levels: no cue, 100 ms SOA
# and 400 ms SOA. For the cued trials, the cell values (participant x SOA x cue
# location x target location, 30 trials per cell) are averaged across the three
# cue locations, so every value entering the ANOVA rests on 30-trial cells, as
# in the no-cue condition. Reported in the text only (not in Table 4), so no
# Bayes factors are computed.
cuecond_levels2 <- c("nocue", "SOA100ms", "SOA400ms")

median_rt_cuecond2 <- bind_rows(
  median_rt_cue2 %>%
    group_by(participant, SOA, target) %>%
    summarise(median_rt = mean(median_rt), .groups = "drop") %>%
    transmute(participant, cue_condition = paste0("SOA", SOA), target, median_rt),
  median_rt_nocue2 %>%
    transmute(participant, cue_condition = "nocue", target, median_rt)
) %>%
  mutate(cue_condition = factor(cue_condition, levels = cuecond_levels2))

error_rate_cuecond2 <- bind_rows(
  error_rate_cue2 %>%
    group_by(participant, SOA, target) %>%
    summarise(error_rate = mean(error_rate), .groups = "drop") %>%
    transmute(participant, cue_condition = paste0("SOA", SOA), target, error_rate),
  error_rate_nocue2 %>%
    transmute(participant, cue_condition = "nocue", target, error_rate)
) %>%
  mutate(cue_condition = factor(cue_condition, levels = cuecond_levels2))

write.csv(median_rt_cuecond2,  file.path(dirs2$tables, "median_rt_by_cuecond.csv"),  row.names = FALSE)
write.csv(error_rate_cuecond2, file.path(dirs2$tables, "error_rate_by_cuecond.csv"), row.names = FALSE)

summary_median_rt_cuecond2 <- median_rt_cuecond2 %>% group_by(cue_condition, target) %>%
  summarise(M_ms = round(mean(median_rt), 1), SD = round(sd(median_rt), 1), .groups = "drop")
summary_error_rate_cuecond2 <- error_rate_cuecond2 %>% group_by(cue_condition, target) %>%
  summarise(M_pct = round(mean(error_rate) * 100, 1), SD = round(sd(error_rate) * 100, 1), .groups = "drop")

# no-cue minus cued, for each target location and SOA: the descriptive
# differences quoted with the cue condition x target location interaction
diff_nocue_cued_median_rt2 <- median_rt_cuecond2 %>%
  pivot_wider(names_from = cue_condition, values_from = median_rt) %>%
  transmute(participant, target,
            nocue_minus_SOA100ms = nocue - SOA100ms,
            nocue_minus_SOA400ms = nocue - SOA400ms) %>%
  pivot_longer(starts_with("nocue_minus"), names_to = "contrast", values_to = "diff_ms") %>%
  group_by(contrast, target) %>%
  summarise(M_diff_ms = round(mean(diff_ms), 1), SD = round(sd(diff_ms), 1), .groups = "drop")

write.csv(summary_median_rt_cuecond2,  file.path(dirs2$tables, "summary_median_rt_cuecond.csv"),  row.names = FALSE)
write.csv(summary_error_rate_cuecond2, file.path(dirs2$tables, "summary_error_rate_cuecond.csv"), row.names = FALSE)
write.csv(diff_nocue_cued_median_rt2,  file.path(dirs2$tables, "diff_nocue_minus_cued_median_rt.csv"), row.names = FALSE)

anova_median_rt_cuecond2  <- aov_ez(id = "participant", dv = "median_rt",  data = median_rt_cuecond2,  within = c("cue_condition", "target"))
anova_error_rate_cuecond2 <- aov_ez(id = "participant", dv = "error_rate", data = error_rate_cuecond2, within = c("cue_condition", "target"))

cat("\n[Exp2 SpatialCueing] === ANOVA: median RT (cued vs. no cue) ===\n");  print(nice(anova_median_rt_cuecond2, es = c("pes", "ges")))
cat("\n[Exp2 SpatialCueing] === ANOVA: error rate (cued vs. no cue) ===\n"); print(nice(anova_error_rate_cuecond2, es = c("pes", "ges")))

write_anova_trio(anova_median_rt_cuecond2,  "median_rt_cuecond")
write_anova_trio(anova_error_rate_cuecond2, "error_rate_cuecond")

posthoc_cuecond_median_rt2 <- pairs(emmeans(anova_median_rt_cuecond2, ~ cue_condition), adjust = "holm")
write.csv(as.data.frame(posthoc_cuecond_median_rt2), file.path(dirs2$posthoc, "posthoc_cuecond_median_rt.csv"), row.names = FALSE)

# --- 6. Bayes factors (Table 4) ----------------------------------------------
cat("[Exp2 SpatialCueing] Computing Bayes factors (median RT, cued)...\n")
set.seed(42)
bf_median_rt_cue_models2 <- anovaBF(median_rt ~ SOA * cue * target + participant,
                                     data = as.data.frame(median_rt_cue2), whichRandom = "participant", progress = FALSE)
write.csv(make_bf_table(bayesfactor_inclusion(bf_median_rt_cue_models2, match_models = TRUE)),
          file.path(dirs2$anova, "bf_inclusion_median_rt_cue.csv"), row.names = FALSE)

cat("[Exp2 SpatialCueing] Computing Bayes factor (median RT, no cue)...\n")
set.seed(42)
bf_median_rt_nocue_model2 <- anovaBF(median_rt ~ target + participant,
                                      data = as.data.frame(median_rt_nocue2), whichRandom = "participant", progress = FALSE)
bf_nocue_median_rt_val2 <- extractBF(bf_median_rt_nocue_model2)$bf
write.csv(data.frame(effect = "target", BF10 = bf_nocue_median_rt_val2, BF01 = 1 / bf_nocue_median_rt_val2),
          file.path(dirs2$anova, "bf_median_rt_nocue.csv"), row.names = FALSE)

cat("[Exp2 SpatialCueing] Computing Bayes factors (error rate, cued)...\n")
set.seed(42)
bf_error_rate_cue_models2 <- anovaBF(error_rate ~ SOA * cue * target + participant,
                                      data = as.data.frame(error_rate_cue2), whichRandom = "participant", progress = FALSE)
write.csv(make_bf_table(bayesfactor_inclusion(bf_error_rate_cue_models2, match_models = TRUE)),
          file.path(dirs2$anova, "bf_inclusion_error_rate_cue.csv"), row.names = FALSE)

cat("[Exp2 SpatialCueing] Computing Bayes factor (error rate, no cue)...\n")
set.seed(42)
bf_error_rate_nocue_model2 <- anovaBF(error_rate ~ target + participant,
                                       data = as.data.frame(error_rate_nocue2), whichRandom = "participant", progress = FALSE)
bf_nocue_er_val2 <- extractBF(bf_error_rate_nocue_model2)$bf
write.csv(data.frame(effect = "target", BF10 = bf_nocue_er_val2, BF01 = 1 / bf_nocue_er_val2),
          file.path(dirs2$anova, "bf_error_rate_nocue.csv"), row.names = FALSE)

# --- 7. Figure 7 (a: response times; b: response time differences) ----------
# (a) x = target location, colour/shape = cue location, one panel per SOA, with
# the no-cue condition overlaid in gray (dashed line, open circles; the no-cue
# values are the same in both panels); black outline = target at the cued location.
rt_seg_cm2 <- c(10, 560); rt_tick_cm2 <- c(20, 20)

df_cm_median_rt_nocue2 <- correct_nocue2 %>%
  group_by(participant, target) %>% summarise(median_rt = median(rt_ms), .groups = "drop") %>%
  cm_ci("median_rt", "target") %>% relabel_distance_cols("target")

df_cm_median_rt_split2 <- median_rt_cue2 %>%
  cm_ci("median_rt", c("SOA", "cue", "target")) %>% relabel_distance_cols(c("target", "cue"))
g_cm_median_rt_100ms2 <- make_distance_plot_with_nocue(filter(df_cm_median_rt_split2, SOA == "100ms"), df_cm_median_rt_nocue2, plot_title = "SOA 100 ms")
g_cm_median_rt_400ms2 <- make_distance_plot_with_nocue(filter(df_cm_median_rt_split2, SOA == "400ms"), df_cm_median_rt_nocue2, plot_title = "SOA 400 ms")

# (b) Response time difference = each participant's median RT to a target minus
# that to the target at the cued location, for the same cue location and SOA.
# Four series: targets farther from the listener than the 0.3 m and 1.3 m cues
# (s03_away, s13_away) and nearer than the 1.3 m and 2.3 m cues (s13_toward,
# s23_toward); distance = distance from the cued location (m). lower/upper =
# 95% CI of the mean difference (t distribution, df = N - 1). The no-cue
# condition has no cued location and is not included.
location_m2 <- c(t0.3m = .3, t1.3m = 1.3, t2.3m = 2.3)
rt_difference2 <- median_rt_cue2 %>%
  mutate(shift = round(unname(location_m2[as.character(target)]) -
                         unname(location_m2[as.character(cue)]), 1)) %>%
  group_by(participant, SOA, cue) %>%
  mutate(difference = median_rt - median_rt[shift == 0]) %>%
  ungroup()
summary_rt_difference2 <- bind_rows(
  rt_difference2 %>% filter(cue == "t0.3m", shift >= 0) %>% mutate(series = "s03_away"),
  rt_difference2 %>% filter(cue == "t1.3m", shift >= 0) %>% mutate(series = "s13_away"),
  rt_difference2 %>% filter(cue == "t1.3m", shift <= 0) %>% mutate(series = "s13_toward"),
  rt_difference2 %>% filter(cue == "t2.3m", shift <= 0) %>% mutate(series = "s23_toward")) %>%
  mutate(series = factor(series, levels = rt_difference_series), distance = abs(shift)) %>%
  group_by(SOA, series, distance) %>%
  summarise(n = n(), mean = mean(difference), sd = sd(difference),
            half = ifelse(sd > 0, qt(.975, n - 1) * sd / sqrt(n), NA_real_), .groups = "drop") %>%
  mutate(lower = mean - half, upper = mean + half) %>%
  select(-half)
write.csv(summary_rt_difference2, file.path(dirs2$tables, "summary_rt_difference.csv"), row.names = FALSE)
g_rt_difference_100ms2 <- make_rt_difference_plot(filter(summary_rt_difference2, SOA == "100ms"), "SOA 100 ms",
                                                  "Cue location", "Target relative to cue",
                                                  "Response time difference [ms]", "Distance from the cued location [m]",
                                                  c(-80, 100), seq(-80, 100, 20))
g_rt_difference_400ms2 <- make_rt_difference_plot(filter(summary_rt_difference2, SOA == "400ms"), "SOA 400 ms",
                                                  "Cue location", "Target relative to cue",
                                                  "Response time difference [ms]", "Distance from the cued location [m]",
                                                  c(-80, 100), seq(-80, 100, 20))

save_gap_figure_split_with_panel_b(g_cm_median_rt_100ms2, g_cm_median_rt_400ms2,
                                   g_rt_difference_100ms2, g_rt_difference_400ms2, dirs2,
                                   "plot_median_rt_split_soa_cm", rt_seg_cm2, c(0, 665), rt_tick_cm2,
                                   width = 12, height = 10.7)

# --- 8. Figure 8 (correct rates on a 0-100% axis without a break) ------------
df_cm_correct_ratio_split2 <- error_rate_cue2 %>%
  cm_ci("error_rate", c("SOA", "cue", "target")) %>% to_correct_ratio() %>% relabel_distance_cols(c("target", "cue"))
cr_full_axis2 <- list(scale_y_continuous(limits = c(0, 101.5), breaks = seq(0, 100, 20), expand = c(0, 0)),
                      theme(axis.line = element_line(color = "black", linewidth = .4)))
g_cm_correct_ratio_100ms2 <- make_distance_plot(filter(df_cm_correct_ratio_split2, SOA == "100ms"), "target", "cue", "Correct rate [%]",
                                                plot_title = "SOA 100 ms", legend_title = "Cue location") + cr_full_axis2
g_cm_correct_ratio_400ms2 <- make_distance_plot(filter(df_cm_correct_ratio_split2, SOA == "400ms"), "target", "cue", "Correct rate [%]",
                                                plot_title = "SOA 400 ms", legend_title = "Cue location") + cr_full_axis2
save_split_figure(g_cm_correct_ratio_100ms2, g_cm_correct_ratio_400ms2, dirs2, "plot_correct_ratio_split_soa_cm",
                  width = 12, height = 5)

cat("[Exp2 SpatialCueing] done\n")
