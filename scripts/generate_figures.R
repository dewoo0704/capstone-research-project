#!/usr/bin/env Rscript
suppressPackageStartupMessages({
  library(tidyverse)
  library(patchwork)
  library(scales)
})

args <- commandArgs(FALSE)
script_arg <- sub("^--file=", "", args[grepl("^--file=", args)])
project <- normalizePath(file.path(dirname(script_arg), ".."), mustWork = TRUE)
out_dir <- file.path(project, "results", "journal_figures")
dir.create(file.path(out_dir, "png"), recursive = TRUE, showWarnings = FALSE)
dir.create(file.path(out_dir, "pdf"), recursive = TRUE, showWarnings = FALSE)
dir.create(file.path(out_dir, "data"), recursive = TRUE, showWarnings = FALSE)
dir.create(file.path(project, "results", "figures"), recursive = TRUE, showWarnings = FALSE)

metrics_path <- file.path(project, "results/diagnostics/text_metrics_corrected.csv")
bert_path <- file.path(project, "results/diagnostics/Matched_BERT_Chunked_Results.csv")
event_path <- file.path(project, "results/tables/Figure3_event_changes.csv")
event_tests_path <- file.path(project, "results/tables/Figure3_outlet_welch_tests.csv")
fig2_path <- file.path(project, "results/diagnostics/preprocessing_pair_metrics.csv")

metrics <- read_csv(metrics_path, show_col_types = FALSE)
bert <- read_csv(bert_path, show_col_types = FALSE)
event <- read_csv(event_path, show_col_types = FALSE)
event_tests <- read_csv(event_tests_path, show_col_types = FALSE)
fig2_raw <- read_csv(fig2_path, show_col_types = FALSE)

stopifnot(n_distinct(metrics$Pair_ID) == 86L, nrow(bert) == 86L)
media_order <- c("Associated Press", "USA TODAY", "CNN", "Newsmax")
media_short <- c("Associated Press" = "AP", "USA TODAY" = "USA Today", "CNN" = "CNN", "Newsmax" = "Newsmax")
media_shapes <- c("Associated Press" = 16, "USA TODAY" = 15, "CNN" = 17, "Newsmax" = 18)
media_ltypes <- c("Associated Press" = "solid", "USA TODAY" = "dashed", "CNN" = "dotdash", "Newsmax" = "longdash")
component_shapes <- c("Overlap component" = 16, "Original component" = 15)
component_ltypes <- c("Overlap component" = "solid", "Original component" = "dashed")

theme_journal <- function(base_size = 12) {
  theme_classic(base_size = base_size, base_family = "sans") +
    theme(
      plot.title = element_text(size = base_size + 4, face = "plain", hjust = 0.5, margin = margin(b = 13)),
      plot.subtitle = element_text(size = base_size - 1, hjust = 0.5, margin = margin(b = 10), color = "grey25"),
      plot.caption = element_text(size = base_size - 3, hjust = 0, lineheight = 1.15, margin = margin(t = 10), color = "grey20"),
      axis.title = element_text(size = base_size),
      axis.text = element_text(size = base_size - 1, color = "black"),
      axis.line = element_line(linewidth = .55, color = "black"),
      axis.ticks = element_line(linewidth = .45, color = "black"),
      panel.grid.major.y = element_line(color = "grey82", linewidth = .35, linetype = "dotted"),
      panel.grid.major.x = element_blank(), panel.grid.minor = element_blank(),
      strip.background = element_blank(), strip.text = element_text(face = "bold", size = base_size - 1),
      legend.position = "top", legend.title = element_blank(),
      legend.text = element_text(size = base_size - 1),
      legend.key.width = unit(1.4, "cm"),
      panel.spacing = unit(1.1, "lines"),
      plot.margin = margin(14, 18, 14, 14)
    )
}

save_figure <- function(p, stem, width, height) {
  ggsave(file.path(out_dir, "png", paste0(stem, ".png")), p, width = width, height = height,
         dpi = 300, bg = "white", device = ragg::agg_png)
  ggsave(file.path(out_dir, "pdf", paste0(stem, ".pdf")), p, width = width, height = height,
         bg = "white", device = grDevices::pdf, useDingbats = FALSE)
  figure_number <- stringr::str_extract(stem, "[1-6]")
  ggsave(file.path(project, "results", paste0("f", figure_number, ".png")), p,
         width = width, height = height, dpi = 300, bg = "white", device = ragg::agg_png)
  ggsave(file.path(project, "results", "figures", paste0("f", figure_number, ".pdf")), p,
         width = width, height = height, bg = "white", device = grDevices::pdf, useDingbats = FALSE)
}

mean_ci <- function(x) {
  x <- x[is.finite(x)]; n <- length(x); m <- mean(x); se <- sd(x) / sqrt(n)
  tibble(n = n, mean = m, lower = m - qt(.975, n - 1) * se, upper = m + qt(.975, n - 1) * se)
}

# Figure 1: corrected lexical and semantic comparisons.
ttr_data <- metrics %>%
  filter(Text_Type %in% c("YT_Overall", "IG_Overlap")) %>%
  mutate(Media = factor(Media, levels = media_order),
         Stage = factor(Text_Type, levels = c("YT_Overall", "IG_Overlap"), labels = c("YouTube source", "Instagram overlap")))
ttr_summary <- ttr_data %>% group_by(Media, Stage) %>% summarise(mean_ci(TTR), .groups = "drop")

p1a <- ggplot(ttr_data, aes(Stage, TTR, group = Pair_ID)) +
  geom_line(color = "grey72", linewidth = .35, alpha = .6) +
  geom_point(color = "grey55", size = .85, alpha = .7) +
  stat_summary(aes(group = 1), fun = mean, geom = "line", color = "black", linewidth = 1) +
  stat_summary(aes(group = 1), fun = mean, geom = "point", shape = 21, fill = "white", color = "black", size = 2.8, stroke = .8) +
  facet_wrap(~Media, nrow = 1, labeller = as_labeller(media_short)) +
  scale_x_discrete(labels = c("YouTube source" = "YT full", "Instagram overlap" = "IG overlap")) +
  scale_y_continuous(limits = c(0, 1), breaks = seq(0, 1, .2)) +
  labs(title = "A. Lexical diversity (TTR)", x = NULL, y = "Type-token ratio") + theme_journal(8.5) +
  theme(legend.position = "none")

make_bert_panel <- function(column, label, title) {
  d <- bert %>% transmute(Pair_ID, Media = factor(Media, levels = media_order),
                           Reference = 0, Selected = .data[[column]]) %>%
    pivot_longer(c(Reference, Selected), names_to = "Stage", values_to = "Distance") %>%
    mutate(Stage = factor(Stage, levels = c("Reference", "Selected")))
  ggplot(d, aes(Stage, Distance, group = Pair_ID)) +
    geom_line(color = "grey72", linewidth = .35, alpha = .6) +
    geom_point(color = "grey55", size = .85, alpha = .7) +
    stat_summary(aes(group = 1), fun = mean, geom = "line", color = "black", linewidth = 1) +
    stat_summary(aes(group = 1), fun = mean, geom = "point", shape = 21,
                 fill = "white", color = "black", size = 2.8, stroke = .8) +
    facet_wrap(~Media, nrow = 1, labeller = as_labeller(media_short)) +
    scale_x_discrete(labels = c("Reference" = "YT full", "Selected" = label)) +
    scale_y_continuous(limits = c(0, 1), breaks = seq(0, 1, .25)) +
    labs(title = title, x = NULL, y = "Semantic distance\n(1 - cosine similarity)") +
    theme_journal(8.5) + theme(legend.position = "none")
}
p1b <- make_bert_panel("Chunked_Semantic_Distance", "IG full", "B. Semantic distance (BERT): complete Reel")
p1c <- make_bert_panel("Chunked_Overlap_Semantic_Distance", "IG overlap", "C. Semantic distance (BERT): retained overlap")
p1 <- p1a / p1b / p1c + plot_annotation(title = NULL, caption = NULL, theme = theme_journal(9))
save_figure(p1, "Figure_1_journal", 6.5, 8.0)
write_csv(ttr_summary, file.path(out_dir, "data", "Figure_1A_summary.csv"))
for (spec in list(c("Chunked_Semantic_Distance", "B"), c("Chunked_Overlap_Semantic_Distance", "C"))) {
  summary <- bert %>% mutate(Media = factor(Media, levels = media_order)) %>%
    group_by(Media) %>% summarise(mean_ci(.data[[spec[1]]]), .groups = "drop")
  write_csv(summary, file.path(out_dir, "data", paste0("Figure_1", spec[2], "_summary.csv")))
}

# Figure 2: remove punctuation only; retain numbers and symbols, as requested.
fig2 <- fig2_raw %>%
  filter(Scheme == "Remove punctuation only; keep symbols and numbers",
         Text_Type %in% c("YT_Overall", "IG_Overall", "IG_Overlap")) %>%
  mutate(Media = factor(Media, levels = media_order))
fig2_wide <- fig2 %>% select(Pair_ID, Media, Text_Type, Intensity) %>%
  pivot_wider(names_from = Text_Type, values_from = Intensity)
paired_stat <- function(a, b, comparison) {
  ok <- is.finite(a) & is.finite(b); d <- a[ok] - b[ok]; tt <- t.test(a[ok], b[ok], paired = TRUE)
  tibble(Comparison = comparison, N = sum(ok), Mean_IG = mean(a[ok]), Mean_YT = mean(b[ok]),
         Difference = mean(d), CI_Lower = tt$conf.int[1], CI_Upper = tt$conf.int[2],
         t = unname(tt$statistic), df = unname(tt$parameter), p = tt$p.value)
}
f2stats <- bind_rows(
  paired_stat(fig2_wide$IG_Overall, fig2_wide$YT_Overall, "A. Complete Reel vs. source"),
  paired_stat(fig2_wide$IG_Overlap, fig2_wide$YT_Overall, "B. Overlap component vs. source")
)
write_csv(f2stats, file.path(out_dir, "data", "Figure_2_paired_tests.csv"))

make_f2_panel <- function(ig_type, panel_title) {
  d <- fig2 %>% filter(Text_Type %in% c("YT_Overall", ig_type)) %>%
    mutate(Stage = factor(Text_Type, levels = c("YT_Overall", ig_type),
                          labels = c("YT full", ifelse(ig_type == "IG_Overall", "IG full", "IG overlap"))))
  ggplot(d, aes(Stage, 100 * Intensity, group = Pair_ID)) +
    geom_line(color = "grey72", linewidth = .35, alpha = .55) +
    geom_point(color = "grey55", size = .85, alpha = .65) +
    stat_summary(aes(group = 1), fun = mean, geom = "line", color = "black", linewidth = 1) +
    stat_summary(aes(group = 1), fun = mean, geom = "point", shape = 21, fill = "white", color = "black", size = 3, stroke = .8) +
    facet_wrap(~Media, nrow = 1, labeller = as_labeller(media_short)) +
    labs(title = panel_title, x = NULL, y = "Sentiment-bearing tokens (%)") + theme_journal(8) +
    theme(legend.position = "none")
}
p2a <- make_f2_panel("IG_Overall", "A. Complete Reels and source videos")
p2b <- make_f2_panel("IG_Overlap", "B. Repurposed overlap and source videos")
p2 <- p2a / p2b + plot_annotation(
  title = NULL,
  caption = NULL,
  theme = theme_journal(9))
save_figure(p2, "Figure_2_journal", 6.5, 6.4)
write_csv(fig2, file.path(out_dir, "data", "Figure_2_plot_data.csv"))

# Figure 3: event-minus-baseline estimates with Welch 95% intervals.
f3 <- event_tests %>% filter(Measure %in% c("Intensity", "TTR")) %>%
  mutate(Media = factor(Media, levels = rev(media_order)),
         Component = factor(Text_Type, levels = c("IG_Overlap", "IG_Overall", "IG_Original"),
                            labels = c("Overlap component", "Complete Reel", "Original component")),
         Panel = recode(Measure, Intensity = "A. Change in sentiment intensity", TTR = "B. Change in lexical diversity"),
         Difference_plot = if_else(Measure == "Intensity", 100 * Difference, Difference),
         Lower_plot = if_else(Measure == "Intensity", 100 * CI_Lower, CI_Lower),
         Upper_plot = if_else(Measure == "Intensity", 100 * CI_Upper, CI_Upper),
         Direction = factor(if_else(Difference_plot >= 0, "Increase", "Decrease"), levels = c("Increase", "Decrease")))
p3 <- ggplot(f3, aes(Difference_plot, Media, shape = Component, color = Direction)) +
  geom_vline(xintercept = 0, color = "grey35", linewidth = .55) +
  geom_errorbarh(aes(xmin = Lower_plot, xmax = Upper_plot), height = .12, linewidth = .5,
                 position = position_dodge(width = .55)) +
  geom_point(size = 2.5, position = position_dodge(width = .55)) +
  facet_wrap(~Panel, scales = "free_x", nrow = 1) +
  scale_y_discrete(labels = c("Associated Press" = "Associated\nPress", "USA TODAY" = "USA TODAY", "CNN" = "CNN", "Newsmax" = "Newsmax")) +
  scale_shape_manual(values = c(16, 15, 17), labels = c("Overlap", "Complete Reel", "Original")) +
  scale_color_manual(values = c("Increase" = "#B13A3A", "Decrease" = "#2E65A3")) +
  guides(color = guide_legend(nrow = 1, order = 1), shape = guide_legend(nrow = 1, order = 2)) +
  labs(title = NULL,
       subtitle = "Event-window mean minus baseline mean",
       x = "Estimated change\n(percentage points for sentiment; TTR units for lexical diversity)", y = NULL,
       caption = NULL) + theme_journal(8.5) +
  theme(legend.box = "vertical")
save_figure(p3, "Figure_3_journal", 6.5, 5.3)
write_csv(f3, file.path(out_dir, "data", "Figure_3_plot_data.csv"))

# Figure 4: overlap share and complete-Reel sentiment intensity.
f4wide <- metrics %>% select(Pair_ID, Media, Text_Type, Tokens, Intensity) %>%
  pivot_wider(names_from = Text_Type, values_from = c(Tokens, Intensity)) %>%
  transmute(Pair_ID, Media = factor(Media, levels = media_order),
            Overlap_Ratio = Tokens_IG_Overlap / (Tokens_IG_Overlap + Tokens_IG_Original),
            Reel_Intensity = Intensity_IG_Overall) %>% filter(is.finite(Overlap_Ratio), is.finite(Reel_Intensity))
ct <- cor.test(f4wide$Overlap_Ratio, f4wide$Reel_Intensity)
f4stat <- tibble(N = nrow(f4wide), Pearson_r = unname(ct$estimate), CI_Lower = ct$conf.int[1], CI_Upper = ct$conf.int[2], p = ct$p.value)
p4 <- ggplot(f4wide, aes(100 * Overlap_Ratio, 100 * Reel_Intensity, shape = Media)) +
  geom_point(size = 2.15, alpha = .72, fill = "white", color = "black", stroke = .7) +
  geom_smooth(aes(group = 1), method = "lm", formula = y ~ x, se = TRUE,
              color = "grey20", fill = "grey80", linewidth = .8, linetype = "solid") +
  scale_shape_manual(values = media_shapes, labels = media_short) +
  labs(title = NULL,
       subtitle = sprintf("Pearson r = %.2f, 95%% CI [%.2f, %.2f], p = %.3f", f4stat$Pearson_r, f4stat$CI_Lower, f4stat$CI_Upper, f4stat$p),
       x = "Reel tokens identified as overlapping with the YouTube source (%)",
       y = "Complete-Reel sentiment-bearing tokens (%)",
       caption = NULL) + theme_journal(9)
save_figure(p4, "Figure_4_journal", 6.5, 5.2)
write_csv(f4wide, file.path(out_dir, "data", "Figure_4_plot_data.csv")); write_csv(f4stat, file.path(out_dir, "data", "Figure_4_correlation.csv"))

# Figure 5: corrected complete-Reel outcome and nonempty components.
f5 <- metrics %>% select(Pair_ID, Media, Text_Type, Intensity, Tokens) %>%
  pivot_wider(names_from = Text_Type, values_from = c(Intensity, Tokens)) %>%
  filter(Tokens_IG_Original > 0, Tokens_IG_Overlap > 0) %>%
  select(Pair_ID, Media, Complete_Reel = Intensity_IG_Overall,
         `Overlap component` = Intensity_IG_Overlap, `Original component` = Intensity_IG_Original) %>%
  pivot_longer(c(`Overlap component`, `Original component`), names_to = "Component", values_to = "Component_Intensity") %>%
  mutate(Media = factor(Media, levels = media_order), Component = factor(Component, levels = names(component_shapes)))
p5 <- ggplot(f5, aes(100 * Component_Intensity, 100 * Complete_Reel, shape = Component, linetype = Component)) +
  geom_point(size = 1.65, alpha = .65, color = "grey25", fill = "white") +
  geom_smooth(aes(fill = Component), method = "lm", formula = y ~ x, se = TRUE,
              linewidth = .8, color = "grey20", alpha = .16) +
  facet_wrap(~Media, nrow = 2, ncol = 2, labeller = as_labeller(media_short)) +
  scale_shape_manual(values = component_shapes) + scale_linetype_manual(values = component_ltypes) +
  scale_fill_manual(values = c("Overlap component" = "grey55", "Original component" = "grey75"), guide = "none") +
  labs(title = NULL,
       x = "Component sentiment-bearing tokens (%)", y = "Complete-Reel sentiment-bearing tokens (%)",
       caption = NULL) + theme_journal(9)
save_figure(p5, "Figure_5_journal", 6.5, 6.3)
write_csv(f5, file.path(out_dir, "data", "Figure_5_plot_data.csv"))

# Figure 6: accurately label the original one-SD threshold rule.
f6wide <- metrics %>% filter(Text_Type %in% c("YT_Overall", "IG_Overlap")) %>%
  select(Pair_ID, Media, Text_Type, Net_Sentiment) %>% pivot_wider(names_from = Text_Type, values_from = Net_Sentiment) %>%
  mutate(Delta = IG_Overlap - YT_Overall)
threshold <- sd(f6wide$Delta, na.rm = TRUE)
f6sum <- f6wide %>%
  mutate(Category = case_when(Delta > threshold ~ "Increase > 1 SD", Delta < -threshold ~ "Decrease > 1 SD", TRUE ~ "Within ±1 SD"),
         Category = factor(Category, levels = c("Increase > 1 SD", "Within ±1 SD", "Decrease > 1 SD")),
         Media = factor(Media, levels = media_order)) %>%
  count(Media, Category, .drop = FALSE) %>% group_by(Media) %>% mutate(Proportion = n / sum(n)) %>% ungroup()
p6 <- ggplot(f6sum, aes(Media, 100 * Proportion, fill = Category)) +
  geom_col(width = .62, color = "white", linewidth = .6) +
  geom_text(aes(label = if_else(Proportion >= .05, sprintf("%.0f%%", 100 * Proportion), "")),
            position = position_stack(vjust = .5), size = 3.6, color = "white", fontface = "bold") +
  scale_fill_manual(values = c("Increase > 1 SD" = "#2F7D4A", "Within ±1 SD" = "#737373", "Decrease > 1 SD" = "#B13A3A")) +
  scale_x_discrete(labels = media_short) + scale_y_continuous(limits = c(0, 100), breaks = seq(0, 100, 20), expand = expansion(mult = c(0, .02))) +
  labs(title = NULL,
       x = NULL, y = "Matched pairs (%)",
       caption = NULL) + theme_journal(9)
save_figure(p6, "Figure_6_journal", 6.5, 5.2)
write_csv(f6sum, file.path(out_dir, "data", "Figure_6_summary.csv"))

# A compact preview sheet for visual QA only.
preview <- ((p1 + plot_annotation(title = NULL, caption = NULL)) / (p2 + plot_annotation(title = NULL, caption = NULL)) /
              (p3 + labs(caption = NULL)) / (p4 + labs(caption = NULL)) / (p5 + labs(caption = NULL)) / (p6 + labs(caption = NULL))) +
  plot_annotation(title = "Journal-style figure set: visual review sheet")
ggsave(file.path(out_dir, "Figure_set_preview.png"), preview, width = 12, height = 31, dpi = 180, bg = "white", device = ragg::agg_png)

writeLines(c(
  "All figures are generated from the locally corrected 86-pair dataset.",
  "Figure 2 removes punctuation while retaining numbers and symbols; its numerator and denominator use the same token stream.",
  "Figures 1 and 3-6 use the corrected main metrics (punctuation, symbols, and numbers removed), matching the corrected replication package.",
  "Figure 1 uses chunked full-transcript BERT semantic distance.",
  "Figure 3 uses the January 7-14, 2026 Instagram UTC event window and Welch confidence intervals.",
  "Figure 4 defines overlap share by cleaned token counts rather than character counts.",
  "Figure 5 uses actual complete-Reel sentiment intensity and excludes empty components.",
  "Figure 6 retains the original one-SD classification rule but labels it as thresholded net-sentiment change rather than a polarity pivot."
), file.path(out_dir, "METHOD_NOTES.txt"))

cat("Generated Figures 1-6 in", out_dir, "\n")
