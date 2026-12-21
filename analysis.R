# ==============================================================================
# analysis.R
#
# Project : GESTPAUS - gesture phases and pauses
# Author  : Delphine Charuau
# Purpose : Full pipeline used in the paper: data cleaning, derived variables,
#           statistical analyses and figures.
#
# Input   : data/df_gestpause.csv        (one row = one gesture-pause overlap)
# Output  : figures/*.pdf, figures/*.eps
#
# Usage   : open GESTPAUS.Rproj in RStudio (or set the working directory to the
#           project root) and run the script top to bottom (Ctrl/Cmd + Alt + R).
#           Use the outline (Ctrl/Cmd + Shift + O) to navigate between sections.
#           To get all results in one HTML file, knit analysis_report.Rmd.
#
# Contents
#   0. Setup
#   1. Data preparation
#   2. Overview of gesture-pause overlap (overlap rate, pause duration)
#   3. Gesture timing relative to pause boundaries
#   4. Distribution of dominant phases
#   5. Gesture configurations (anticipatory, conclusive, overlapping)
#   6. Preparation (anticipatory)
#   7. Retraction (conclusive)
#   8. Stroke and Hold (overlapping)
#   9. PPC analyses
# ==============================================================================


## ---- sec0
# 0. Setup ---------------------------------------------------------------------

library(tidyverse)   # dplyr, ggplot2, forcats, ...
library(patchwork)   # multi-panel figures
library(TOSTER)      # equivalence tests (TOST)
library(BayesFactor) # Bayesian t-test (needs Rcpp >= 1.1.1)

# Paths, relative to the project root (the folder that contains this script)
PATH_DATA <- "data/df_gestpause.csv"
DIR_FIG   <- "figures"
dir.create(DIR_FIG, showWarnings = FALSE)

if (!file.exists(PATH_DATA)) {
  stop("Data file not found: ", PATH_DATA,
       "\nOpen GESTPAUS.Rproj (or set the working directory to the project root)",
       " and check that data/df_gestpause.csv exists.")
}

# Factor levels (raw label -> label used in the paper)
PAUSE_LEVELS  <- c("turn-shift", "turn-hold")
PAUSE_LABELS  <- c("Between-speaker", "Within-speaker")
PHASE_LEVELS  <- c("preparation", "stroke", "hold", "retraction")
PHASE_LABELS  <- c("Preparation", "Stroke", "Hold", "Retraction")
CONFIG_LEVELS <- c("Anticipatory", "Conclusive", "Overlapping")

# Colours
pause_colors <- c("Between-speaker" = "#9B8EC4",   # light purple
                  "Within-speaker"  = "#A1CDA8")   # light green
median_colors <- c("Between-speaker" = "#4B3F8C",  # dark purple
                   "Within-speaker"  = "#2F7A44")  # dark green

# Common theme for all figures
theme_paper <- function(size = 14) {
  theme_minimal(base_size = size) +
    theme(axis.title   = element_text(face = "bold", size = size),
          axis.text    = element_text(size = size),
          legend.title = element_text(face = "bold", size = size),
          legend.text  = element_text(size = size))
}

# Boxplot of a normalised timing variable by pause type
# (red dotdash line = pause onset, blue dashed line = pause offset)
plot_norm_box <- function(data, var, ylab, ylim, size = 14) {
  ggplot(data, aes(x = pause_type, y = .data[[var]], fill = pause_type)) +
    geom_boxplot(alpha = 0.7, outlier.shape = NA) +
    coord_cartesian(ylim = ylim) +   # display zoom only, no data removed
    geom_hline(yintercept = 0, linetype = "dotdash", colour = "red") +
    geom_hline(yintercept = 1, linetype = "dashed",  colour = "blue") +
    scale_fill_manual(values = pause_colors) +
    labs(x = "Pause type", y = ylab) +
    theme_paper(size) +
    theme(legend.position = "none")
}

# Save a figure as PDF and EPS in figures/
save_fig <- function(plot, name, width = 7, height = 5) {
  for (ext in c("pdf", "eps")) {
    ggsave(file.path(DIR_FIG, paste0(name, ".", ext)),
           plot = plot, width = width, height = height, device = ext)
  }
}


## ---- sec1
# 1. Data preparation ----------------------------------------------------------

# Raw file: ";" separator, "," decimal mark (French locale)
df_raw <- read.csv(PATH_DATA)

df_repres <- df_raw %>%
  mutate(
    across(c(gesture_type, gesture_role,
             phase_at_pause_start, phase_at_pause_end), as.factor),

    # One session of the corpus has a misspelled section label ("Queation 3")
    section = factor(str_replace(as.character(section), "Queation", "Question")),

    pause_type     = factor(pause_type,     levels = PAUSE_LEVELS, labels = PAUSE_LABELS),
    dominant_phase = factor(dominant_phase, levels = PHASE_LEVELS, labels = PHASE_LABELS),
    # PPC: accepts the labels "Non-PPC"/"PPC" or the codes 0/1
    # (any other value becomes NA and is caught by the checks below)
    PPC = factor(case_when(as.character(PPC) %in% c("PPC", "1")     ~ "PPC",
                           as.character(PPC) %in% c("Non-PPC", "0") ~ "Non-PPC"),
                 levels = c("Non-PPC", "PPC")),

    # to_check: accepts logical TRUE/FALSE or the French "VRAI"/"FAUX"
    to_check = as.character(to_check) %in% c("TRUE", "VRAI"),

    # Relation between the whole gesture and the pause
    gesture_before_pause = gesture_start < pause_start,
    gesture_after_pause  = gesture_end   > pause_end,
    gesture_spans_pause  = gesture_before_pause & gesture_after_pause,

    # Configuration, defined from the dominant phase
    # (recomputed here so that it has a single, documented source)
    configuration = case_when(
      dominant_phase == "Preparation"         ~ "Anticipatory",
      dominant_phase == "Retraction"          ~ "Conclusive",
      dominant_phase %in% c("Stroke", "Hold") ~ "Overlapping"
    ),
    configuration = factor(configuration, levels = CONFIG_LEVELS)
  )

# Sanity checks: no NA introduced by the recoding
stopifnot(!anyNA(df_repres$pause_type),
          !anyNA(df_repres$dominant_phase),
          !anyNA(df_repres$PPC),
          !anyNA(df_repres$configuration))

# Data integrity checks (informational). Unit of analysis: one gesture-pause overlap.
# Each of these should return 0 rows, or the repeated rows should be intentional
# and documented (e.g. one gesture legitimately overlapping two pauses).
df_repres %>% count(source_file, pause_start, pause_end)    %>% filter(n > 1)  # pause linked to several gestures
df_repres %>% count(source_file, gesture_start, gesture_end) %>% filter(n > 1)  # gesture linked to several pauses

# Sample size: gesture-pause overlaps (rows), distinct pauses and distinct gestures
df_repres %>%
  summarise(overlaps = n(),
            pauses   = n_distinct(source_file, pause_start, pause_end),
            gestures = n_distinct(source_file, speaker_gesture, gesture_start, gesture_end))

# Rows in which each phase was found within the gesture interval
# (a phase annotated outside the gesture interval is not matched and gives NA)
df_repres %>%
  summarise(across(c(prep_start_norm, stroke_start_norm, hold_start_norm, retr_start_norm),
                   ~ sum(!is.na(.x))))

# Gesture types included in the analyses
table(df_repres$gesture_type)

# One row per pause: unit of analysis for overlap rates and pause duration.
# (A pause overlapping two gestures appears in two rows of df_repres.)
df_pauses <- df_repres %>%
  distinct(source_file, pause_start, pause_end, pause_type, pause_dur_ms)
stopifnot(nrow(df_pauses) ==
            n_distinct(df_repres$source_file, df_repres$pause_start, df_repres$pause_end))

# Subsets by dominant phase
df_prep   <- filter(df_repres, dominant_phase == "Preparation")
df_stroke <- filter(df_repres, dominant_phase == "Stroke")
df_hold   <- filter(df_repres, dominant_phase == "Hold")
df_retr   <- filter(df_repres, dominant_phase == "Retraction")

# Subsets by configuration
df_anticipatory <- filter(df_repres, configuration == "Anticipatory")
df_conclusive   <- filter(df_repres, configuration == "Conclusive")
df_overlapping  <- filter(df_repres, configuration == "Overlapping")

# Overview
str(df_repres)
table(df_repres$pause_type, df_repres$dominant_phase)


## ---- sec2
# 2. Overview of gesture-pause overlap -----------------------------------------
# Unit of analysis in this section: the pause (df_pauses: each pause counted once).

## ---- sec2_1
## 2.1 Overlap rate by pause type ----------------------------------------------
# The totals below are the numbers of pauses in the full corpus (with or without
# a gesture): introduction + the three question sections (1160 pauses). They come
# from extraction_all_pauses.csv (extract_gesture_pause.py), NOT from df_final.csv,
# which only contains pauses overlapping a gesture.
# with_gesture counts each pause once (df_pauses), even when it overlaps two gestures.
N_PAUSES_TOTAL <- c("Between-speaker" = 734, "Within-speaker" = 426)

overlap_tab <- tibble(
  pause_type   = names(N_PAUSES_TOTAL),
  total        = unname(N_PAUSES_TOTAL),
  with_gesture = as.integer(table(df_pauses$pause_type)[names(N_PAUSES_TOTAL)])
) %>%
  mutate(without_gesture  = total - with_gesture,
         pct_with_gesture = round(100 * with_gesture / total, 1))
overlap_tab

# Is gesture-pause overlap equally frequent in both pause types?
chisq.test(as.matrix(overlap_tab[, c("with_gesture", "without_gesture")]))

## ---- sec2_2
## 2.2 Pause duration: descriptive statistics ----------------------------------
table(df_pauses$pause_type)

df_pauses %>%
  group_by(pause_type) %>%
  summarise(n          = n(),
            mean_dur   = mean(pause_dur_ms),
            sd_dur     = sd(pause_dur_ms),
            median_dur = median(pause_dur_ms))

## ---- sec2_3
## 2.3 Difference between pause types ------------------------------------------
# Normality (Shapiro-Wilk) per group, then Wilcoxon rank-sum test
df_pauses %>%
  group_by(pause_type) %>%
  summarise(shapiro_p = shapiro.test(pause_dur_ms)$p.value)

# conf.int = TRUE gives the Hodges-Lehmann estimate and its 95% CI
wilcox.test(pause_dur_ms ~ pause_type, data = df_pauses, conf.int = TRUE)

## ---- sec2_4
## 2.4 Bayesian t-test on log-transformed durations ----------------------------
# Default JZS prior (Cauchy, rscale = 0.707). BF01 = evidence for no difference.
df_bf <- df_pauses %>%
  mutate(log_dur = log(pause_dur_ms)) %>%
  as.data.frame()

bf <- ttestBF(formula = log_dur ~ pause_type, data = df_bf)
bf
1 / extractBF(bf)$bf   # BF01

## ---- sec2_5
## 2.5 Equivalence test (TOST) on log-transformed durations ---------------------
# Equivalence bounds: duration ratio between 1/1.25 and 1.25 (i.e. +/- 25 %),
# expressed as +/- log(1.25) on the log scale.
dur_within  <- df_pauses$pause_dur_ms[df_pauses$pause_type == "Within-speaker"]
dur_between <- df_pauses$pause_dur_ms[df_pauses$pause_type == "Between-speaker"]

t_TOST(x = log(dur_within), y = log(dur_between),
       paired = FALSE, hypothesis = "EQU", eqb = log(1.25))
# The TOST p-value is the larger of the two one-sided tests (TOST Lower/Upper)

## ---- sec2_6
## 2.6 Figure: distribution of pause duration ----------------------------------
medians <- df_pauses %>%
  group_by(pause_type) %>%
  summarise(med = median(pause_dur_ms, na.rm = TRUE))

fig_pause_dur <- ggplot(df_pauses, aes(x = pause_dur_ms, fill = pause_type)) +
  geom_density(alpha = 0.5) +
  geom_vline(data = medians,
             aes(xintercept = med, colour = pause_type, linetype = pause_type),
             linewidth = 1.1, show.legend = FALSE) +
  scale_fill_manual(values = pause_colors) +
  scale_colour_manual(values = median_colors) +
  scale_linetype_manual(values = c("Between-speaker" = "dashed",
                                   "Within-speaker"  = "dotdash")) +
  coord_cartesian(xlim = c(0, 2000)) +   # display zoom only, no data removed
  annotate("text", x = 800, y = Inf, label = "Median",
           hjust = 0, vjust = 1.5, size = 5) +
  labs(x = "Pause duration (ms)", y = "Density", fill = "Pause type") +
  theme_paper(size = 16) +
  theme(legend.position = "inside",
        legend.position.inside = c(0.85, 0.80),
        legend.background = element_rect(fill = "white", colour = NA))

fig_pause_dur
save_fig(fig_pause_dur, "figure_pause_duration")

## ---- sec2_7
## 2.7 Peak of the density curves (reported in the text) -----------------------
# Position (ms) of the maximum of each smoothed curve, read from the figure itself
# (default bandwidth of geom_density; the peak depends on this smoothing).
ggplot_build(fig_pause_dur)$data[[1]] %>%
  group_by(group) %>%
  slice_max(y, n = 1, with_ties = FALSE) %>%
  ungroup() %>%
  transmute(pause_type = levels(df_pauses$pause_type)[group],
            peak_ms    = round(x))


## ---- sec3
# 3. Gesture timing relative to pause boundaries -------------------------------
# Unit of analysis from here on: the gesture-pause overlap (rows of df_repres).

## ---- sec3_1
## 3.1 Position of the whole gesture relative to the pause ---------------------
# Counts of gestures that begin before the pause, end after it, or span it
# entirely (variables created in section 1).
rel_summary <- function(data, ...) {
  data %>%
    group_by(...) %>%
    summarise(n             = n(),
              begins_before = sum(gesture_before_pause),
              begins_within = sum(!gesture_before_pause),   # begins inside the pause
              ends_within   = sum(!gesture_after_pause),    # ends inside the pause
              ends_after    = sum(gesture_after_pause),
              spans_pause   = sum(gesture_spans_pause),
              .groups = "drop")
}

# All gestures, by pause type
rel_summary(df_repres, pause_type)

# By dominant phase and pause type
rel_summary(df_repres, dominant_phase, pause_type)

# Percentages by pause type (all gestures, and overall)
rel_summary(df_repres, pause_type) %>%
  mutate(pct_begins_before = round(100 * begins_before / n, 1),
         pct_ends_after    = round(100 * ends_after / n, 1),
         pct_spans_pause   = round(100 * spans_pause / n, 1))

rel_summary(df_repres) %>%
  mutate(pct_begins_before = round(100 * begins_before / n, 1),
         pct_ends_after    = round(100 * ends_after / n, 1),
         pct_spans_pause   = round(100 * spans_pause / n, 1))

# Gestures confined to the pause (neither begin before it nor end after it)
df_repres %>%
  count(pause_type, confined = !gesture_before_pause & !gesture_after_pause)

# Does each pattern differ between pause types? (Fisher's exact test)
# Odds ratio = odds of the pattern in within-speaker vs between-speaker pauses.
for (v in c("gesture_before_pause", "gesture_after_pause", "gesture_spans_pause")) {
  cat("\n-----", v, "-----\n")
  print(fisher.test(table(
    factor(df_repres$pause_type, levels = c("Within-speaker", "Between-speaker")),
    factor(df_repres[[v]],       levels = c(TRUE, FALSE))
  )))
}


## ---- sec4
# 4. Distribution of dominant phases -------------------------------------------

## ---- sec4_1
## 4.1 Counts and proportions by pause type ------------------------------------
tab_phase <- table(pause_type     = df_repres$pause_type,
                   dominant_phase = df_repres$dominant_phase)
tab_phase

# Row percentages (distribution of phases within each pause type)
round(prop.table(tab_phase, margin = 1) * 100, 1)

## ---- sec4_2
## 4.2 Association test --------------------------------------------------------
# With few observations, expected counts can be < 5: check them, and read the
# chi-squared result with caution if several cells are below 5.
test_phase <- chisq.test(tab_phase)
test_phase
round(test_phase$expected, 1)

# Standardised residuals: cells with |value| > 1.96 depart notably from independence
round(test_phase$stdres, 2)

## ---- sec4_3
## 4.3 Figure ------------------------------------------------------------------
phase_table <- as.data.frame(prop.table(tab_phase, margin = 1),
                             responseName = "proportion")

fig_phases <- ggplot(phase_table,
                     aes(x = dominant_phase, y = proportion * 100, fill = pause_type)) +
  geom_col(position = "dodge") +
  scale_fill_manual(values = pause_colors) +
  scale_y_continuous(limits = c(0, 62), breaks = seq(0, 60, 10)) +
  labs(x = "Dominant gesture phase", y = "Proportion (%)", fill = "Pause type") +
  theme_paper(size = 16) +
  theme(legend.position = "inside",
        legend.position.inside = c(0.85, 0.80),
        legend.background = element_rect(fill = "white", colour = NA))

fig_phases
save_fig(fig_phases, "figure_dominant_phases")


## ---- sec5
# 5. Gesture configurations ----------------------------------------------------
# Anticipatory = dominant preparation; Conclusive = dominant retraction;
# Overlapping = dominant stroke or hold.

## ---- sec5_1
## 5.1 Number of pauses per configuration -------------------------------------
table(df_repres$configuration)
table(df_repres$configuration, df_repres$pause_type)

# Association between configuration and pause type (hypothesis of section 2)
tab_cfg_type  <- table(configuration = df_repres$configuration,
                       pause_type    = df_repres$pause_type)
test_cfg_type <- chisq.test(tab_cfg_type)
test_cfg_type
round(test_cfg_type$expected, 1)   # all expected counts should be >= 5
round(test_cfg_type$stdres, 2)     # which cells drive the association
df_repres %>% count(configuration, dominant_phase)

## ---- sec5_2
## 5.2 Position of the gesture relative to the pause ---------------------------
# begins_before / begins_within, ends_within / ends_after, spans_pause
# (rel_summary() is defined in section 3)
rel_summary(df_repres, configuration)

## ---- sec5_3
## 5.3 Share of the pause occupied by the dominant phase -----------------------
# overlap_*_pct = proportion of the pause covered by each phase;
# here we keep the value of the dominant phase. Reported as median [IQR] in %.
df_repres %>%
  mutate(pct_dominant = case_when(
    dominant_phase == "Preparation" ~ overlap_prep_pct,
    dominant_phase == "Stroke"      ~ overlap_stroke_pct,
    dominant_phase == "Hold"        ~ overlap_hold_pct,
    dominant_phase == "Retraction"  ~ overlap_retr_pct
  )) %>%
  group_by(configuration) %>%
  summarise(n          = n(),
            median_pct = round(median(pct_dominant) * 100, 1),
            Q1_pct     = round(quantile(pct_dominant, 0.25) * 100, 1),
            Q3_pct     = round(quantile(pct_dominant, 0.75) * 100, 1),
            .groups = "drop")

## ---- sec5_4
## 5.4 Figure: gesture position relative to the pause, by configuration --------
cfg_bars <- rel_summary(df_repres, configuration) %>%
  select(configuration, n,
         `Begins before pause` = begins_before,
         `Ends after pause`    = ends_after,
         `Spans whole pause`   = spans_pause) %>%
  pivot_longer(-c(configuration, n), names_to = "criterion", values_to = "k") %>%
  mutate(prop      = k / n * 100,
         label     = paste0(k, "/", n),
         criterion = factor(criterion, levels = c("Begins before pause",
                                                  "Ends after pause",
                                                  "Spans whole pause")))

fig_cfg_bars <- ggplot(cfg_bars, aes(x = configuration, y = prop, fill = criterion)) +
  geom_col(position = position_dodge(width = 0.8), width = 0.75, alpha = 0.85) +
  geom_text(aes(label = label), position = position_dodge(width = 0.8),
            vjust = -0.4, size = 4) +
  scale_fill_grey(start = 0.8, end = 0.3) +
  scale_y_continuous(limits = c(0, 110), breaks = seq(0, 100, 25)) +
  labs(x = "Configuration", y = "Gestures (%)", fill = NULL) +
  theme_paper(size = 14) +
  theme(legend.position = "bottom")

fig_cfg_bars
save_fig(fig_cfg_bars, "figure_configurations_position")

## ---- sec5_5
## 5.5 Figure: timeline of the three configurations ----------------------------
# Median timing of the whole gesture (grey) and of the dominant phase (purple),
# on the normalised pause axis (grey band = pause).
cfg_timeline <- df_repres %>%
  mutate(
    ph_start = case_when(dominant_phase == "Preparation" ~ prep_start_norm,
                         dominant_phase == "Stroke"      ~ stroke_start_norm,
                         dominant_phase == "Hold"        ~ hold_start_norm,
                         dominant_phase == "Retraction"  ~ retr_start_norm),
    ph_end   = case_when(dominant_phase == "Preparation" ~ prep_end_norm,
                         dominant_phase == "Stroke"      ~ stroke_end_norm,
                         dominant_phase == "Hold"        ~ hold_end_norm,
                         dominant_phase == "Retraction"  ~ retr_end_norm)
  ) %>%
  group_by(configuration) %>%
  summarise(n           = n(),
            g_start     = median(gesture_onset_norm,  na.rm = TRUE),
            g_end       = median(gesture_offset_norm, na.rm = TRUE),
            ph_start    = median(ph_start, na.rm = TRUE),
            ph_end      = median(ph_end,   na.rm = TRUE),
            .groups = "drop")
cfg_timeline

fig_cfg_timeline <- ggplot(cfg_timeline) +
  annotate("rect", xmin = 0, xmax = 1, ymin = -Inf, ymax = Inf, fill = "grey85") +
  annotate("text", x = 0.5, y = Inf, label = "Pause", fontface = "bold",
           size = 5, vjust = 1.5) +
  geom_vline(xintercept = c(0, 1), linetype = "dashed", colour = "grey40") +
  geom_segment(aes(x = g_start, xend = g_end, y = configuration, yend = configuration,
                   colour = "Whole gesture"), linewidth = 1.2) +
  geom_segment(aes(x = ph_start, xend = ph_end, y = configuration, yend = configuration,
                   colour = "Dominant phase"), linewidth = 5) +
  scale_colour_manual(
    values = c("Whole gesture" = "grey50", "Dominant phase" = "#4B3F8C"),
    breaks = c("Dominant phase", "Whole gesture"),
    guide  = guide_legend(override.aes = list(linewidth = c(5, 1.2)))
  ) +
  scale_y_discrete(expand = expansion(add = c(0.6, 0.9))) +
  coord_cartesian(xlim = c(-1.2, 3.1)) +
  labs(x = "Normalised time (0 = pause onset, 1 = pause offset)", y = NULL,
       colour = NULL) +
  theme_paper(size = 14) +
  theme(axis.text.y = element_text(face = "bold", size = 16),
        legend.position = "bottom",
        panel.grid = element_blank())

fig_cfg_timeline
save_fig(fig_cfg_timeline, "figure_configurations_timeline", width = 8, height = 4)


## ---- sec6
# 6. Preparation (anticipatory) ------------------------------------------------

## ---- sec6_1
## 6.1 Descriptive statistics: normalised preparation onset --------------------
# 0 = pause onset, 1 = pause offset (negative = preparation starts before the pause)
df_prep %>%
  group_by(pause_type) %>%
  summarise(n           = n(),
            mean_norm   = mean(prep_start_norm, na.rm = TRUE),
            sd_norm     = sd(prep_start_norm, na.rm = TRUE),
            median_norm = median(prep_start_norm, na.rm = TRUE),
            IQR_norm    = IQR(prep_start_norm, na.rm = TRUE),
            min_norm    = min(prep_start_norm, na.rm = TRUE),
            max_norm    = max(prep_start_norm, na.rm = TRUE))

## ---- sec6_2
## 6.2 Significance test between pause types -----------------------------------
df_prep %>%
  group_by(pause_type) %>%
  summarise(shapiro_p = shapiro.test(prep_start_norm)$p.value)

wilcox.test(prep_start_norm ~ pause_type, data = df_prep)

## ---- sec6_3
## 6.3 Absolute values: preparation onset relative to the end of the pause -----
# prep_to_pause_end_ms = time (ms) between preparation onset and pause offset
df_prep <- df_prep %>%
  mutate(prep_to_pause_end_ms = pause_end - (prep_start_norm * pause_dur_ms + pause_start))

df_prep %>%
  group_by(pause_type) %>%
  summarise(n      = n(),
            mean   = mean(prep_to_pause_end_ms, na.rm = TRUE),
            sd     = sd(prep_to_pause_end_ms, na.rm = TRUE),
            median = median(prep_to_pause_end_ms, na.rm = TRUE))

wilcox.test(prep_to_pause_end_ms ~ pause_type, data = df_prep, conf.int = TRUE)

# Position of the whole gesture relative to the pause, by pause type
# (begins_before = starts before the pause; ends_after = continues beyond its offset)
rel_summary(df_prep, pause_type)

## ---- sec6_4
## 6.4 Link with turn transition -----------------------------------------------
# Between-speaker pauses only: does preparation onset depend on pause duration?
# (exact = FALSE: with tied values R uses the asymptotic approximation anyway)
df_prep_between <- filter(df_prep, pause_type == "Between-speaker")

cor.test(df_prep_between$prep_start_norm,
         df_prep_between$pause_dur_ms,
         method = "spearman", exact = FALSE)

## ---- sec6_5
## 6.5 Figure ------------------------------------------------------------------
# Saved together with the retraction panel (see section 7)
fig_prep <- plot_norm_box(df_prep, "prep_start_norm",
                          "Normalised preparation onset", ylim = c(-1, 1.6))
fig_prep


## ---- sec7
# 7. Retraction (conclusive) ---------------------------------------------------

## ---- sec7_1
## 7.1 Descriptive statistics: normalised retraction offset --------------------
# 0 = pause onset, 1 = pause offset (> 1 = retraction ends after the pause)
df_retr %>%
  group_by(pause_type) %>%
  summarise(n           = n(),
            mean_norm   = mean(retr_end_norm),
            sd_norm     = sd(retr_end_norm),
            median_norm = median(retr_end_norm),
            IQR_norm    = IQR(retr_end_norm),
            min_norm    = min(retr_end_norm),
            max_norm    = max(retr_end_norm))

## ---- sec7_2
## 7.2 Significance test between pause types -----------------------------------
df_retr %>%
  group_by(pause_type) %>%
  summarise(shapiro_p = shapiro.test(retr_end_norm)$p.value)

wilcox.test(retr_end_norm ~ pause_type, data = df_retr)

# Position of the whole gesture relative to the pause, by pause type
# (ends_after = gesture continues beyond pause offset; spans_pause = spans it entirely)
rel_summary(df_retr, pause_type)

# Retraction itself ending after the pause offset (normalised offset > 1)
df_retr %>%
  group_by(pause_type) %>%
  summarise(n = n(), retraction_after_pause = sum(retr_end_norm > 1))

## ---- sec7_3
## 7.3 Is the retraction offset explained by pause duration? --------------------
# Between-speaker pauses only. Tests whether retractions ending closer to the
# end of the pause simply reflect longer/shorter pauses.
df_retr_between <- filter(df_retr, pause_type == "Between-speaker")

cor.test(df_retr_between$retr_end_norm,
         df_retr_between$pause_dur_ms,
         method = "spearman", exact = FALSE)

## ---- sec7_4
## 7.4 Figure: preparation onset (a) and retraction offset (b) -----------------
# Requires fig_prep from section 6
fig_retr <- plot_norm_box(df_retr, "retr_end_norm",
                          "Normalised retraction offset", ylim = c(-0.2, 1.8))  # adjust after checking whisker_top / min

fig_prep_retr <- (fig_prep | fig_retr) +
  plot_annotation(tag_levels = "a", tag_prefix = "(", tag_suffix = ")")

fig_prep_retr
save_fig(fig_prep_retr, "figure_prep_retr_combined", width = 10, height = 5)


## ---- sec8
# 8. Stroke and Hold (overlapping) ---------------------------------------------

## ---- sec8_1
## 8.1 Composition of the overlapping configuration ----------------------------
# Total number of pauses, and number with a dominant stroke / hold
nrow(df_overlapping)
df_overlapping %>% count(dominant_phase)
df_overlapping %>% count(dominant_phase, pause_type)

## ---- sec8_2
## 8.2 Whole gesture relative to the pause, by pause type ---------------------
# Overlapping configuration: gestures that begin before the pause, end after it,
# or span it entirely, by pause type (rel_summary() is defined in section 3).
# The comparison with the anticipatory and conclusive configurations is in
# section 5.2.
rel_summary(df_overlapping, pause_type)

## ---- sec8_3
## 8.3 Phase-level timing (dominant stroke and hold) ---------------------------
# Onset/offset of the dominant phase, normalised on the pause
# (0 = pause onset, 1 = pause offset)
df_stroke_hold <- df_repres %>%
  filter(dominant_phase %in% c("Stroke", "Hold")) %>%
  mutate(phase  = droplevels(dominant_phase),
         onset  = if_else(phase == "Stroke", stroke_start_norm, hold_start_norm),
         offset = if_else(phase == "Stroke", stroke_end_norm,   hold_end_norm))

df_stroke_hold %>%
  group_by(phase, pause_type) %>%
  summarise(n                  = n(),
            median_onset       = median(onset),
            IQR_onset          = IQR(onset),
            onset_before_pause = sum(onset < 0),
            onset_in_pause     = sum(onset >= 0 & onset <= 1),
            median_offset      = median(offset),
            IQR_offset         = IQR(offset),
            offset_after_pause = sum(offset > 1),
            .groups = "drop")

## ---- sec8_4
## 8.4 Figure: phase onset (a) and offset (b) ----------------------------------
make_phase_panel <- function(var, ylab, ylim) {
  # Boxplots only: extreme values are not drawn (outlier.shape = NA) but they
  # remain in the data and in all analyses.
  ggplot(df_stroke_hold, aes(x = phase, y = .data[[var]], fill = pause_type)) +
    geom_boxplot(alpha = 0.6, outlier.shape = NA, width = 0.6,
                 position = position_dodge(width = 0.75)) +
    geom_hline(yintercept = 0, linetype = "dotdash", colour = "red") +
    geom_hline(yintercept = 1, linetype = "dashed",  colour = "blue") +
    scale_fill_manual(values = pause_colors, name = "Pause type") +
    coord_cartesian(ylim = ylim) +
    labs(x = "Dominant phase", y = ylab) +
    theme_paper(size = 14)
}

fig_stroke_hold <- (make_phase_panel("onset",  "Normalised phase onset",  c(-1.2, 1.2)) |
                    make_phase_panel("offset", "Normalised phase offset", c(0, 3.2))) +
  plot_layout(guides = "collect") +
  plot_annotation(tag_levels = "a", tag_prefix = "(", tag_suffix = ")")

fig_stroke_hold
save_fig(fig_stroke_hold, "figure_stroke_hold_onset_offset", width = 9, height = 4.5)


## ---- sec9
# 9. PPC analyses --------------------------------------------------------------
# PPC = pause located at a point of possible completion (vs Non-PPC).

## ---- sec9_1
## 9.1 Distribution of configurations by PPC status ----------------------------
tab_cfg_ppc <- table(configuration = df_repres$configuration,
                     PPC           = df_repres$PPC)
tab_cfg_ppc

# Column percentages: distribution of configurations within each PPC status
# (each column must sum to 100)
round(prop.table(tab_cfg_ppc, margin = 2) * 100, 1)

# Overall association between configuration and PPC status (3 x 2)
fisher.test(tab_cfg_ppc)

# Each configuration vs all the others (Fisher's exact test).
# Odds ratio = odds of being a PPC pause in this configuration vs the others.
# PPC is put in the first column so that the odds ratio is the odds of PPC.
tab_ppc_first <- tab_cfg_ppc[, c("PPC", "Non-PPC")]

fisher_cfg <- map(rownames(tab_ppc_first), function(cfg) {
  tab_2x2 <- rbind(this   = tab_ppc_first[cfg, ],
                   others = colSums(tab_ppc_first) - tab_ppc_first[cfg, ])
  fisher.test(tab_2x2)
}) %>%
  set_names(rownames(tab_cfg_ppc))

tibble(configuration = names(fisher_cfg),
       odds_ratio    = map_dbl(fisher_cfg, ~ unname(.x$estimate)),
       ci_low        = map_dbl(fisher_cfg, ~ .x$conf.int[1]),
       ci_high       = map_dbl(fisher_cfg, ~ .x$conf.int[2]),
       p_value       = map_dbl(fisher_cfg, "p.value")) %>%
  mutate(p_holm = p.adjust(p_value, method = "holm"))   # correction for 3 tests

## ---- sec9_2
## 9.2 Gesture timing by PPC status, within each configuration -----------------
# Median [IQR] and Wilcoxon rank-sum test. With small groups and tied values,
# R may warn that exact p-values cannot be computed: this is expected.
summarise_ppc <- function(data, var) {
  data %>%
    group_by(PPC) %>%
    summarise(n      = n(),
              median = round(median(.data[[var]], na.rm = TRUE), 2),
              IQR    = round(IQR(.data[[var]], na.rm = TRUE), 2),
              .groups = "drop")
}

# Anticipatory: normalised preparation onset
summarise_ppc(df_anticipatory, "prep_start_norm")
wilcox.test(prep_start_norm ~ PPC, data = df_anticipatory)

# Conclusive: normalised retraction offset
summarise_ppc(df_conclusive, "retr_end_norm")
wilcox.test(retr_end_norm ~ PPC, data = df_conclusive)

# Overlapping: normalised gesture onset and offset
summarise_ppc(df_overlapping, "gesture_onset_norm")
wilcox.test(gesture_onset_norm ~ PPC, data = df_overlapping)

summarise_ppc(df_overlapping, "gesture_offset_norm")
wilcox.test(gesture_offset_norm ~ PPC, data = df_overlapping)


## ---- session
# Session info (for reproducibility) -------------------------------------------
sessionInfo()
