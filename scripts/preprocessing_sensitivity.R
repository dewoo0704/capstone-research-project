#!/usr/bin/env Rscript
suppressPackageStartupMessages({
  library(quanteda)
  library(readr)
  library(dplyr)
  library(tidyr)
  library(purrr)
})

args <- commandArgs(FALSE)
script_file <- sub("^--file=", "", args[grepl("^--file=", args)])
root <- normalizePath(file.path(dirname(script_file), ".."), mustWork = TRUE)
input <- file.path(root, "results/diagnostics/text_metrics_corrected.csv")

d <- read_csv(input, show_col_types = FALSE) %>%
  filter(Text_Type %in% c("YT_Overall", "IG_Overall", "IG_Overlap"))

schemes <- list(
  list(name = "Keep punctuation, symbols and numbers", punct = FALSE, symbols = FALSE, numbers = FALSE),
  list(name = "Remove punctuation only; keep symbols and numbers", punct = TRUE, symbols = FALSE, numbers = FALSE),
  list(name = "Remove punctuation, symbols and numbers", punct = TRUE, symbols = TRUE, numbers = TRUE)
)

pair_metrics <- map_dfr(schemes, function(s) {
  toks <- tokens(d$Content, remove_punct = s$punct, remove_symbols = s$symbols,
                 remove_numbers = s$numbers) %>% tokens_tolower()
  denominator <- ntoken(toks)
  hits <- dfm(tokens_lookup(toks, dictionary = data_dictionary_LSD2015))
  sentiment_hits <- as.numeric(hits[, "positive"] + hits[, "negative"])
  d %>% transmute(
    Scheme = s$name, Pair_ID, Media, YT_URL, Text_Type,
    Denominator = denominator, Sentiment_Hits = sentiment_hits,
    Intensity = ifelse(denominator > 0, sentiment_hits / denominator, NA_real_)
  )
})

comparison <- pair_metrics %>% group_by(Scheme) %>% group_modify(~{
  wide <- .x %>% select(Pair_ID, Text_Type, Intensity) %>%
    pivot_wider(names_from = Text_Type, values_from = Intensity)
  map_dfr(c("IG_Overall", "IG_Overlap"), function(kind) {
    ig <- wide[[kind]]; yt <- wide$YT_Overall
    ok <- is.finite(ig) & is.finite(yt)
    test <- t.test(ig[ok], yt[ok], paired = TRUE)
    tibble(
      Comparison = ifelse(kind == "IG_Overall", "Figure2A: full Reel vs full YouTube",
                          "Figure2B: overlap vs full YouTube"),
      N = sum(ok), Mean_IG_Percent = 100 * mean(ig[ok]), Mean_YT_Percent = 100 * mean(yt[ok]),
      Mean_Difference_PP = 100 * mean(ig[ok] - yt[ok]),
      SE_PP = 100 * sd(ig[ok] - yt[ok]) / sqrt(sum(ok)),
      CI_Lower_PP = 100 * test$conf.int[1], CI_Upper_PP = 100 * test$conf.int[2],
      t = unname(test$statistic), df = unname(test$parameter), p = test$p.value
    )
  })
}) %>% ungroup()

stopifnot(nrow(comparison) == 6, all(comparison$N == 86))
write_csv(pair_metrics, file.path(root, "results/diagnostics/preprocessing_pair_metrics.csv"))
write_csv(comparison, file.path(root, "results/tables/Figure2_preprocessing_comparison.csv"))
print(comparison, width = Inf)
