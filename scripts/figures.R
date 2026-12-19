out_dir='output'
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

# Figure 2: remove punctuation only; retain numbers and symbols.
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
f3 <- bind_rows(event_tests %>% filter(Measure == "Intensity"), bert_event) %>%
  mutate(Media = factor(Media, levels = rev(media_order)),
         Component = factor(Text_Type, levels = c("IG_Overlap", "IG_Overall", "IG_Original"),
                            labels = c("Overlap component", "Complete Reel", "Original component")),
         Panel = recode(Measure, Intensity = "A. Change in sentiment intensity", BERT = "B. Change in semantic distance (BERT)"),
         Difference_plot = if_else(Measure == "Intensity", 100 * Difference, Difference),
         Lower_plot = if_else(Measure == "Intensity", 100 * CI_Lower, CI_Lower),
         Upper_plot = if_else(Measure == "Intensity", 100 * CI_Upper, CI_Upper),
         Direction = factor(if_else(Difference_plot >= 0, "Increase", "Decrease"), levels = c("Increase", "Decrease")))
p3 <- ggplot(f3, aes(Difference_plot, Media, shape = Component, color = Direction)) +
  geom_vline(xintercept = 0, color = "grey35", linewidth = .55) +
  geom_errorbar(orientation='y', aes(xmin = Lower_plot, xmax = Upper_plot), width = .12, linewidth = .5,
                 position = position_dodge(width = .55)) +
  geom_point(size = 2.5, position = position_dodge(width = .55)) +
  facet_wrap(~Panel, scales = "free_x", nrow = 1) +
  scale_y_discrete(labels = c("Associated Press" = "Associated\nPress", "USA TODAY" = "USA TODAY", "CNN" = "CNN", "Newsmax" = "Newsmax")) +
  scale_shape_manual(values = c(16, 15, 17), labels = c("Overlap", "Complete Reel", "Original")) +
  scale_color_manual(values = c("Increase" = "#B13A3A", "Decrease" = "#2E65A3")) +
  guides(color = guide_legend(nrow = 1, order = 1), shape = guide_legend(nrow = 1, order = 2)) +
  labs(title = NULL,
       subtitle = "Event-window mean minus baseline mean",
       x = "Estimated change\n(percentage points for sentiment; distance units for BERT)", y = NULL,
       caption = NULL) + theme_journal(8.5) +
  theme(legend.box = "vertical")
save_figure(p3, "Figure_3_journal", 6.5, 5.3)
write_csv(f3, file.path(out_dir, "data", "Figure_3_plot_data.csv"))

# Figure 4
root='output/data'
w<-read_data('output/data/text.csv') %>% filter(Text_Type %in% c('IG_Overall','IG_Overlap','IG_Original')) %>% left_join(arousal,by=c('Pair_ID','Text_Type')) %>% select(Pair_ID,Media,Text_Type,Tokens,Intensity,Arousal) %>% pivot_wider(names_from=Text_Type,values_from=c(Tokens,Intensity,Arousal)) %>% filter(Tokens_IG_Original>0,Tokens_IG_Overlap>0)
stopifnot(nrow(w)==77)
d<-map_dfr(c('Intensity','Arousal'),function(measure){map_dfr(c('IG_Overlap','IG_Original'),function(component){w %>% transmute(Pair_ID,Media,Measure=ifelse(measure=='Intensity','Sentiment intensity','Lexical arousal'),Component=ifelse(component=='IG_Overlap','Overlap','Original'),X=.data[[paste0(measure,'_',component)]],Y=.data[[paste0(measure,'_IG_Overall')]])})}) %>% group_by(Media,Measure,Component) %>% mutate(X_z=as.numeric(scale(X)),Y_z=as.numeric(scale(Y))) %>% ungroup()
stopifnot(all(is.finite(d$X_z)),all(is.finite(d$Y_z)))
d<-d %>% mutate(Media=factor(Media,levels=c('Associated Press','USA TODAY','CNN','Newsmax')),Measure=factor(Measure,levels=c('Sentiment intensity','Lexical arousal')),Component=factor(Component,levels=c('Overlap','Original')))
ct<-d %>% group_by(Media,Measure,Component) %>% group_modify(~{tt<-cor.test(.x$X,.x$Y);tibble(N=nrow(.x),r=unname(tt$estimate),p=tt$p.value)})
write_csv(d,file.path(root,'plot_data.csv'));write_csv(ct,file.path(root,'correlations.csv'))
p<-ggplot(d,aes(X_z,Y_z,color=Measure,linetype=Component,shape=Component,group=interaction(Measure,Component)))+geom_hline(yintercept=0,color='grey85',linewidth=.3)+geom_vline(xintercept=0,color='grey85',linewidth=.3)+geom_point(alpha=.12,size=1.0)+geom_smooth(method='lm',formula=y~x,se=TRUE,fill='grey65',alpha=.08,linewidth=1.1)+facet_wrap(~Media,nrow=2,ncol=2,labeller=as_labeller(c('Associated Press'='AP','USA TODAY'='USA Today','CNN'='CNN','Newsmax'='Newsmax')))+scale_color_manual(values=c('Sentiment intensity'='#B13A3A','Lexical arousal'='#2468A2'))+scale_linetype_manual(values=c(Overlap='solid',Original='dashed'))+scale_shape_manual(values=c(Overlap=16,Original=15))+labs(x='Component score (within-outlet z-score)',y='Complete-Reel score (within-outlet z-score)',color=NULL,linetype=NULL,shape=NULL)+theme_classic(base_size=10)+theme(legend.position='top',legend.box='vertical',legend.key.width=unit(1.4,'cm'),strip.background=element_blank(),strip.text=element_text(face='bold'),panel.grid.major.y=element_line(color='grey85',linetype='dotted',linewidth=.3),panel.spacing=unit(1,'lines'))+guides(color=guide_legend(order=1,override.aes=list(linetype=1,shape=NA)),linetype=guide_legend(order=2,override.aes=list(color='grey25')),shape=guide_legend(order=2))
save_figure(p,"Figure_4_journal",6.5,6.3)
