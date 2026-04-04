rm(list=ls()) #Clears environment

library(quanteda)
library(quanteda.textmodels)
library(quanteda.textstats)
library(readr)
library(tidyverse)
library(ggthemes)
library(gridExtra)

# Reading Data
df_matched <- read.csv("/Users/wushengde/Desktop/matched_pairs.csv")
df_ig <- read.csv("/Users/wushengde/Desktop/Instagram_politics_reels.csv")
df_yt <- read.csv("/Users/wushengde/Desktop/Youtube_politics_videos.csv")

# Merging data into one single table 
df_final_fixed <- map_df(1:nrow(df_matched), function(i) {
    ig_url <- df_matched$IG_URL[i]
    yt_url <- df_matched$YT_URL[i]
    media  <- df_matched$Media[i]
    date_val <- as.Date(substr(df_matched$IG_Time[i], 1, 10))
    
    ig_text <- df_ig %>% filter(url == ig_url) %>% pull(transcript)
    yt_text <- df_yt %>% filter(url == yt_url) %>% pull(transcript)
    
    if (length(ig_text) == 0 || length(yt_text) == 0) return(NULL)
    
    ig_sents <- unlist(strsplit(ig_text, "[.!?\n]")) %>% str_trim() %>% .[. != ""]
    yt_clean <- str_replace_all(tolower(yt_text), "[[:punct:]]", "")
    
    overlap_idx <- sapply(ig_sents, function(s) {
        s_clean <- str_replace_all(tolower(s), "[[:punct:]]", "")
        str_detect(yt_clean, fixed(s_clean))
    })
    
    tibble(
        Pair_ID   = paste0("PAIR_", i),
        Media     = media,
        Date      = date_val,
        IG_URL    = ig_url,
        Text_Type = c("IG_Overlap", "IG_Original", "YT_Overall"),
        Content   = c(
            paste(ig_sents[overlap_idx], collapse = " "),
            paste(ig_sents[!overlap_idx], collapse = " "),
            yt_text
        )
    )
})


##################### 2. Using quanteda to calculate content sensational framing #####################
#####################(positivity, negativity, and intensity) #####################
corp <- corpus(df_final_fixed, text_field = "Content")
dfm_res <- tokens(corp, remove_punct = TRUE) %>%
    tokens_lookup(dictionary = data_dictionary_LSD2015) %>%
    dfm() %>%
    convert(to = "data.frame")

df_analysis <- df_final_fixed %>%
    mutate(
        Positive = dfm_res$positive,
        Negative = dfm_res$negative,
        Intensity = (Positive + Negative) / (str_count(Content, "\\w+") + 1) * 100
    )


##################### 3. Contribution Analysis (Figure 5) #####################
# Establishing Pair-Level Dataset
df_pairs <- df_final_fixed %>%
    select(Pair_ID, Media, Date, Text_Type, Content) %>%
    pivot_wider(names_from = Text_Type, values_from = Content) %>%
    rename(
        Overlap_Txt = IG_Overlap,
        Original_Txt = IG_Original,
        Overall_Txt = YT_Overall
    )

# Define Sensation Intensity
# How many tokens in corpus are sensational, combining positive & negative
calc_lsd_intensity <- function(text_vector) {
    corp <- corpus(text_vector)
    toks <- tokens(corp, remove_punct = TRUE) %>%
        tokens_lookup(dictionary = data_dictionary_LSD2015)
    dfm_res <- dfm(toks) %>% convert(to = "data.frame")
    total_words <- ntoken(corp)
    (dfm_res$positive + dfm_res$negative) / (total_words + 1)
}

# Calculation
df_final_results <- df_pairs %>%
    mutate(
        Intensity_Overall = calc_lsd_intensity(Overall_Txt),
        Intensity_Overlap = calc_lsd_intensity(Overlap_Txt),
        Intensity_Original = calc_lsd_intensity(Original_Txt)
    ) %>%
    filter(nchar(Original_Txt) > 5)

df_plot <- df_final_results %>%
    pivot_longer(
        cols = c(Intensity_Overlap, Intensity_Original),
        names_to = "Component",
        values_to = "Component_Score"
    ) %>%
    mutate(
        Component = recode(
            Component,
            "Intensity_Overlap" = "Sourced Content (Overlap)",
            "Intensity_Original" = "Editorial Framing (Original)"
        )
    )

# Plot the Result 
p_comparison <- ggplot(df_plot, aes(
    x = Component_Score, y = Intensity_Overall,
    color = Component, fill = Component
)) +
    geom_point(alpha = 0.2, size = 1) +
    geom_smooth(method = "lm", alpha = 0.15, linewidth = 1) +
    facet_wrap(~ Media, scales = "free_x") +
    theme_bw(base_family = "serif") +
    scale_color_manual(values = c(
        "Sourced Content (Overlap)" = "#2c3e50",
        "Editorial Framing (Original)" = "#e74c3c"
    )) +
    scale_fill_manual(values = c(
        "Sourced Content (Overlap)" = "#2c3e50",
        "Editorial Framing (Original)" = "#e74c3c"
    )) +
    labs(
        title = "Figure 5: Contribution Analysis",
        x = "Isolated Component Intensity",
        y = "Overall IG Video Intensity",
        color = "Component Type",
        fill = "Component Type"
    ) +
    theme(
        strip.text = element_text(face = "bold", size = 10),
        legend.position = "bottom",
        plot.title = element_text(size = 14, face = "bold"),
        panel.grid.minor = element_blank()
    )

print(p_comparison)


##################### 4. Overlap Ratio vs. Overall IG Sensational Framing (Figure 4) #####################
# Construct Pair-Level Dataset for Instagram
df_full_ig_analysis <- df_final_fixed %>%
    filter(Text_Type %in% c("IG_Overlap", "IG_Original")) %>%
    group_by(Pair_ID) %>%
    summarise(
        Media = first(Media),
        Full_Content = paste(Content, collapse = " "),
        len_overlap  = sum(nchar(Content[Text_Type == "IG_Overlap"]), na.rm = TRUE),
        len_original = sum(nchar(Content[Text_Type == "IG_Original"]), na.rm = TRUE),
        Overlap_Ratio = len_overlap / (len_overlap + len_original + 1),
        .groups = "drop"
    )
# Compute Overall Sentiment Intensity
corp_full <- corpus(df_full_ig_analysis, text_field = "Full_Content")
dfm_full <- tokens(corp_full) %>%
    tokens_lookup(dictionary = data_dictionary_LSD2015) %>%
    dfm()

df_full_ig_analysis$Overall_Intensity <- as.numeric(
    (dfm_full[, "positive"] + dfm_full[, "negative"]) / ntoken(corp_full)
)
# Correlation Analysis
stats_res <- cor.test(df_full_ig_analysis$Overlap_Ratio, df_full_ig_analysis$Overall_Intensity)
stat_label <- paste0(
    "Pearson's R = ", round(stats_res$estimate, 3),
    ", p = ", signif(stats_res$p.value, 3)
)
# Plotting
media_order <- c("Associated Press", "USA TODAY", "CNN", "Newsmax")
media_palette <- c(
    "CNN" = "#FFC107", "Newsmax" = "#E91E63",
    "Associated Press" = "#2196F3", "USA TODAY" = "#4CAF50"
)
media_shapes <- c(
    "Associated Press" = 16, "USA TODAY" = 17, "CNN" = 15, "Newsmax" = 18
)

p_scatter_final <- df_full_ig_analysis %>%
    mutate(Media = factor(trimws(Media), levels = media_order)) %>%
    filter(!is.na(Media)) %>%
    ggplot(aes(x = Overlap_Ratio, y = Overall_Intensity, color = Media, shape = Media)) +
    geom_point(size = 4, alpha = 0.7) +
    geom_smooth(aes(group = 1), method = "lm", color = "black", linetype = "dashed", se = TRUE, alpha = 0.1) +
    scale_color_manual(values = media_palette) +
    scale_shape_manual(values = media_shapes) +
    scale_x_continuous(labels = scales::percent_format()) +
    theme_minimal() +
    labs(
        title = "Figure 4: Overlap vs. Overall Sensation Intensity",
        subtitle = stat_label,
        x = "Content Overlap Ratio",
        y = "Full Video Sentiment Intensity",
        color = "News Organizaitons",
        shape = "News Organizaitons"
    ) +
    theme(
        plot.title = element_text(face = "bold", size = 16),
        plot.subtitle = element_text(size = 12, color = "grey30", face = "italic"),
        legend.position = "bottom",
        panel.grid.minor = element_blank()
    )

print(p_scatter_final)

##################### 5. Sensaitonal Framing by News Outlet (Figure 2) #####################
# Compute Textual Features
corp_all <- corpus(df_final_fixed, text_field = "Content")
tokens_all <- tokens(corp_all, remove_punct = TRUE, remove_symbols = TRUE, remove_numbers = TRUE)
dfm_sent <- tokens_all %>% tokens_lookup(dictionary = data_dictionary_LSD2015) %>% dfm()

df_work <- df_final_fixed %>%
    mutate(
        Total_Words = ntoken(corp_all),
        Intensity = as.numeric((dfm_sent[, "positive"] + dfm_sent[, "negative"]) / (Total_Words + 1)),
        Net_Sentiment = as.numeric((dfm_sent[, "positive"] - dfm_sent[, "negative"]) / (Total_Words + 1)),
        TTR = textstat_lexdiv(tokens_all, measure = "TTR")$TTR,
        Type_Clean = trimws(Text_Type)
    )

# Information Loss (TTR)
data_h1 <- df_work %>%
    filter(Type_Clean %in% c("YT_Overall", "IG_Overlap")) %>%
    group_by(Pair_ID, Media, Type_Clean) %>%
    summarise(Val = mean(TTR, na.rm = TRUE), .groups = "drop") %>%
    mutate(Type_Clean = factor(Type_Clean, levels = c("YT_Overall", "IG_Overlap")))

# Sensational Framing 1: YT Overall vs. IG Overall
data_h2_overall <- df_work %>%
    mutate(Compare_Group = case_when(
        Type_Clean == "YT_Overall" ~ "YT_Full",
        Type_Clean %in% c("IG_Overlap", "IG_Original") ~ "IG_Full",
        TRUE ~ NA_character_
    )) %>%
    filter(!is.na(Compare_Group)) %>%
    group_by(Pair_ID, Media, Compare_Group) %>%
    summarise(Val = mean(Intensity, na.rm = TRUE), .groups = "drop") %>%
    group_by(Pair_ID) %>%
    filter(n() == 2) %>%
    ungroup() %>%
    mutate(Compare_Group = factor(Compare_Group, levels = c("YT_Full", "IG_Full")))

# Sensational Framing 2: YT Overall vs. IG Overlap
data_h2_selection <- df_work %>%
    filter(Type_Clean %in% c("YT_Overall", "IG_Overlap")) %>%
    group_by(Pair_ID, Media, Type_Clean) %>%
    summarise(Val = mean(Intensity, na.rm = TRUE), .groups = "drop") %>%
    mutate(Type_Clean = factor(Type_Clean, levels = c("YT_Overall", "IG_Overlap")))

# Poltting
color_set <- c(
    "CNN" = "#FFC107",
    "Newsmax" = "#E91E63",
    "Associated Press" = "#2196F3",
    "USA TODAY" = "#4CAF50"
)

draw_slope_fixed <- function(data, x_var, title, y_lab, x_labels) {
    ggplot(data, aes(x = !!sym(x_var), y = Val, group = Pair_ID, color = Media)) +
        geom_line(alpha = 0.35, size = 0.4) +
        geom_point(alpha = 0.5, size = 1.2) +
        stat_summary(aes(group = 1), fun = mean, geom = "line",
                     color = "black", size = 0.8, alpha = 0.95) +
        stat_summary(aes(group = 1), fun = mean, geom = "point",
                     color = "black", size = 2) +
        facet_wrap(~Media, nrow = 1) +
        scale_x_discrete(labels = x_labels) +
        scale_color_manual(values = color_set) +
        theme_minimal(base_size = 12) +
        labs(title = title, x = NULL, y = y_lab) +
        theme(
            legend.position = "none",
            plot.title = element_text(face = "bold"),
            panel.grid.minor = element_blank()
        )
}

p2 <- draw_slope_fixed(
    data_h2_overall, "Compare_Group", "A. Overall Sensation", "Intensity Score",
    c("YT_Full" = "YT Full", "IG_Full" = "IG Full")
)

p3 <- draw_slope_fixed(
    data_h2_selection, "Type_Clean", "B. Overlap Sensation", "Intensity Score",
    c("YT_Overall" = "YT Full", "IG_Overlap" = "IG Overlap")
)

combined_fig <- wrap_plots(p2, p3, ncol = 1) +
    plot_annotation(
        title = "Figure 2",
        theme = theme(plot.title = element_text(size = 18, face = "bold", hjust = 0.5))
    )

print(combined_fig)

##################### 6. t-Test Statistical Results #####################
# Doble Check: Re-calculating TTR and Sentiment Intensity
corp_all <- corpus(df_final_fixed, text_field = "Content")
tokens_all <- tokens(corp_all)
dfm_sentiment <- tokens_all %>% 
    tokens_lookup(dictionary = data_dictionary_LSD2015) %>% 
    dfm()

df_work <- df_final_fixed %>%
    mutate(
        Intensity = as.numeric((dfm_sentiment[, "positive"] + dfm_sentiment[, "negative"]) / ntoken(corp_all)),
        TTR = textstat_lexdiv(tokens_all, measure = "TTR")$TTR,
        Type_Clean = trimws(Text_Type)
    )

# Info Loss
data_h1 <- df_work %>%
    filter(Type_Clean %in% c("YT_Overall", "IG_Overlap")) %>%
    group_by(Pair_ID, Media, Type_Clean) %>%
    summarise(Val = mean(TTR, na.rm = TRUE), .groups = "drop") %>%
    # 強制設定順序：YouTube 為基準點 (左)，IG 為對照組 (右)
    mutate(Type_Clean = factor(Type_Clean, levels = c("YT_Overall", "IG_Overlap")))

# Sentiment
data_h2 <- df_work %>%
    filter(Type_Clean %in% c("YT_Overall", "IG_Overlap")) %>%
    group_by(Pair_ID, Media, Type_Clean) %>%
    summarise(Val = mean(Intensity, na.rm = TRUE), .groups = "drop") %>%
    mutate(Type_Clean = factor(Type_Clean, levels = c("YT_Overall", "IG_Overlap")))


# t-Test
run_paired_t <- function(data, val_col) {
    wide_df <- data %>%
        select(Pair_ID, Type_Clean, !!sym(val_col)) %>%
        pivot_wider(names_from = Type_Clean, values_from = !!sym(val_col)) %>%
        drop_na()
    t_res <- t.test(wide_df$IG_Overlap, wide_df$YT_Overall, paired = TRUE)
    return(t_res)
}

cat("\n---Info Loss: YT vs IG Overlap ---\n")
h1_stat <- run_paired_t(data_h1, "Val")
print(h1_stat)

cat("\n--- Sentiment: YT vs IG Overlap ---\n")
h2_stat <- run_paired_t(data_h2, "Val")
print(h2_stat)


df_h2_paired <- df_work %>%
    mutate(Platform_Group = case_when(
        Type_Clean == "YT_Overall" ~ "YT_Full",
        Type_Clean %in% c("IG_Overlap", "IG_Original") ~ "IG_Full",
        TRUE ~ NA_character_
    )) %>%
    filter(!is.na(Platform_Group)) %>%
    group_by(Pair_ID, Platform_Group) %>%
    summarise(Intensity = mean(Intensity, na.rm = TRUE), .groups = "drop") %>%
    pivot_wider(names_from = Platform_Group, values_from = Intensity) %>%
    drop_na(YT_Full, IG_Full)

# 2. 執行配對樣本 t 檢定
h2_t_test <- t.test(df_h2_paired$IG_Full, 
                    df_h2_paired$YT_Full, 
                    paired = TRUE)

cat("\n--- Sentiment: YT vs IG Overall ---\n")
print(h2_t_test)

##################### 7. Stress Week Analysis (Figure 3) #####################
# Setting Up Time Period for Stress Week
event_start <- as.Date("2026-01-07")
event_end   <- event_start + 7

df_media_window <- df_work %>%
    mutate(
        Date = as.Date(Date),
        Time_Frame = if_else(Date >= event_start & Date <= event_end, "Stress_Week", "Baseline"),
        Intensity = as.numeric(Intensity),
        TTR = as.numeric(TTR)
    ) %>%
    filter(!is.na(Intensity))

media_stats <- df_media_window %>%
    group_by(Media, Text_Type, Time_Frame) %>%
    summarise(
        Mean_Intensity = mean(Intensity, na.rm = TRUE),
        Mean_TTR = mean(TTR, na.rm = TRUE),
        Count = n(),
        .groups = "drop"
    )
print(media_stats)

df_surges <- df_work %>%
    mutate(
        Date = as.Date(as.character(Date)),
        Time_Frame = if_else(Date >= event_start & Date <= event_end, "Stress", "Base"),
        Intensity = as.numeric(Intensity),
        TTR = as.numeric(TTR)
    ) %>%
    group_by(Media, Type_Clean, Time_Frame) %>%
    summarise(
        m_int = mean(Intensity, na.rm = TRUE),
        m_ttr = mean(TTR, na.rm = TRUE),
        .groups = "drop"
    ) %>%
    pivot_wider(names_from = Time_Frame, values_from = c(m_int, m_ttr)) %>%
    mutate(
        Emotional_Surge = m_int_Stress - m_int_Base,
        Detail_Surge = m_ttr_Stress - m_ttr_Base
    )

# Plotting Heat Maps
df_plot_heat <- df_surges %>%
    rename(Text_Type = Type_Clean) %>%
    mutate(Text_Type = str_replace(Text_Type, "YT_Overall", "IG_Overall")) %>%
    select(Media, Text_Type, Emotional_Surge, Detail_Surge)

p1 <- ggplot(df_plot_heat, aes(x = Text_Type, y = Media, fill = Emotional_Surge)) +
    geom_tile(color = "white", linewidth = 0.8) +
    scale_fill_gradient2(low = "#4575b4", mid = "white", high = "#d73027", midpoint = 0) +
    theme_minimal(base_family = "serif") +
    labs(title = "Sentiment Surge", fill = "ΔIntensity", x = NULL, y = "News Media") +
    theme(
        axis.text.x = element_text(angle = 40, hjust = 1, size = 10),
        plot.title = element_text(face = "bold")
    )

p2 <- ggplot(df_plot_heat, aes(x = Text_Type, y = Media, fill = Detail_Surge)) +
    geom_tile(color = "white", linewidth = 0.8) +
    scale_fill_gradient2(low = "#762a83", mid = "white", high = "#1b7837", midpoint = 0) +
    theme_minimal(base_family = "serif") +
    labs(title = "Information Surge", fill = "ΔTTR", x = NULL, y = NULL) +
    theme(
        axis.text.x = element_text(angle = 40, hjust = 1, size = 10),
        axis.text.y = element_blank(),
        plot.title = element_text(face = "bold")
    )

final_heatmap <- p1 + p2 +
    plot_layout(widths = c(1.1, 1)) +
    plot_annotation(
        title = "Figure 3",
        theme = theme(plot.title = element_text(size = 18, face = "bold", hjust = 0.5))
    )

print(final_heatmap)

##################### 8. Sentiment Pivot Analysis (Figure 6) #####################
df_work <- df_final_fixed %>%
    mutate(
        Total_Words = ntoken(corp_all),
        Intensity = as.numeric((dfm_sent[, "positive"] + dfm_sent[, "negative"]) / (Total_Words + 1)),
        Net_Sentiment = as.numeric((dfm_sent[, "positive"] - dfm_sent[, "negative"]) / (Total_Words + 1)),
        TTR = textstat_lexdiv(tokens_all, measure = "TTR")$TTR,
        Type_Clean = trimws(Text_Type)
    )

df_ig_overall <- df_work %>%
    filter(Type_Clean %in% c("IG_Overlap", "IG_Original")) %>%
    group_by(Pair_ID, Media, Date) %>%
    summarise(
        Net_Sentiment = mean(Net_Sentiment, na.rm = TRUE), 
        Text_Type = "IG_Overall",
        .groups = "drop"
    )

df_final_metrics <- bind_rows(df_work, df_ig_overall)

# Pivot Calculation
df_pivot_analysis <- df_final_metrics %>%
    filter(Text_Type %in% c("YT_Overall", "IG_Overlap")) %>%
    select(Pair_ID, Media, Date, Text_Type, Net_Sentiment) %>%
    pivot_wider(names_from = Text_Type, values_from = Net_Sentiment) %>%
    mutate(
        Sentiment_Delta = IG_Overlap - YT_Overall,
        Threshold = sd(Sentiment_Delta, na.rm = TRUE),
        Consistency_Group = case_when(
            Sentiment_Delta > Threshold  ~ "Positive_Pivot",
            Sentiment_Delta < -Threshold ~ "Negative_Pivot",
            TRUE                         ~ "Consistent"
        )
    )

# Plotting
consistency_summary <- df_pivot_analysis %>%
    count(Media, Consistency_Group) %>%
    group_by(Media) %>%
    mutate(Percentage = n / sum(n))

p_bar <- ggplot(consistency_summary, aes(x = Media, y = Percentage, fill = Consistency_Group)) +
    geom_bar(stat = "identity", width = 0.6) +
    scale_y_continuous(labels = scales::percent) +
    scale_fill_manual(values = c("Consistent" = "gray85", 
                                 "Positive_Pivot" = "#3182bd", 
                                 "Negative_Pivot" = "#de2d26")) +
    theme_minimal() +
    labs(title = "Proportion of Sentiment Pivots by Media",
         x = NULL, y = "Percentage of Content") +
    theme(legend.position = "bottom")

print(p_bar)

##################### 9. Info Loss + BERT (Figure 1) #####################
library(tidyverse)
# Plotting Format Setting
color_set <- c("CNN"="#FFC107", "Newsmax"="#E91E63", 
               "Associated Press"="#2196F3", "USA TODAY"="#4CAF50")

draw_slope_p22 <- function(data, x_var, y_var, group_var, title, subtitle, y_lab, x_labels) {
    ggplot(data, aes(x = !!sym(x_var), y = !!sym(y_var), group = !!sym(group_var), color = Media)) +
        geom_line(alpha = 0.35, linewidth = 0.4) +
        geom_point(alpha = 0.5, size = 1.2) +
        
        stat_summary(aes(group = 1), fun = mean, geom = "line", 
                     color = "black", linewidth = 0.8, alpha = 0.95) +
        stat_summary(aes(group = 1), fun = mean, geom = "point", 
                     color = "black", size = 2) +
        
        facet_wrap(~Media, nrow = 1) +
        scale_x_discrete(labels = x_labels) +
        scale_color_manual(values = color_set) +
        
        theme_minimal(base_size = 13) +
        theme(
            legend.position = "none",
            plot.title = element_text(face = "bold", size = 14),
            plot.subtitle = element_text(size = 11, color = "gray30", margin = margin(b = 10)),
            strip.background = element_blank(),
            strip.text = element_text(face = "bold", size = 12),
            panel.grid.minor = element_blank(),
            panel.spacing = unit(1.5, "lines"),
            axis.title.y = element_text(face = "bold", margin = margin(r = 10)),
            axis.text.x = element_text(face = "bold")
        ) +
        labs(title = title, subtitle = subtitle, x = NULL, y = y_lab)
}

# P1: TTR
p1 <- draw_slope_fixed(data_h1, "Type_Clean", "A. Info Loss: TTR", "TTR Score", 
                       c("YT_Overall"="YT Full", "IG_Overlap"="IG Overlap"))

# P2: BERT
df_matched <- read.csv("/Users/wushengde/Desktop/Matched_Full_BERT_Results_Final.csv")

colnames(df_matched) <- make.names(colnames(df_matched)) %>% str_replace_all("\\.", "_")

df_plot <- df_matched %>%
    filter(!is.na(Information_Loss)) %>%
    mutate(
        Pair_ID = row_number(), 
        YT_Loss = 0 
    ) %>%
    select(Pair_ID, Media, YT_Loss, Information_Loss) %>%
    pivot_longer(cols = c(YT_Loss, Information_Loss), 
                 names_to = "Stage", 
                 values_to = "Loss") %>%
    mutate(Stage = factor(Stage, 
                          levels = c("YT_Loss", "Information_Loss")))

p22 <- draw_slope_p22(
    data = df_plot, 
    x_var = "Stage", 
    y_var = "Loss", 
    group_var = "Pair_ID",
    title = "B. Info Loss: BERT",
    subtitle = "Visualizing the semantic distance (1 - Cosine Similarity) from YouTube origin to Instagram clips.",
    y_lab = "Information Loss Score",
    x_labels = c("YT_Loss" = "YT Full", "Information_Loss" = "IG Overlap")
)

combined_fig_2 <- (p1 / p22) + 
    plot_annotation(
        title = "Figure 1",
        theme = theme(plot.title = element_text(size = 18, face = "bold", hjust = 0.5))
    )

print(combined_fig_2)











