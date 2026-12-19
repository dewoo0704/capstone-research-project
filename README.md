# The Second Cut: Cross-Platform Repurposing of Political News Videos

Jay Sheng-Te Wu · Replication package

What do newsrooms retain when they cut a longer YouTube report into an Instagram Reel? This package compares 86 matched pairs from the Associated Press, CNN, Newsmax and USA TODAY. The unit of analysis is the pair. The 86 Reels link to 84 distinct YouTube URLs.

## Reproduce the paper

From the repository root, install the R packages once and run the analysis.

```sh
Rscript -e 'install.packages(c("tidyverse","quanteda","quanteda.textstats","patchwork","ragg"), repos="https://cloud.r-project.org")'
Rscript run_all.R
```

The default run works offline after installation. It partitions the transcripts, computes lexical measures and sentiment, reads archived document-level arousal and distance scores, estimates the comparisons and checks selected values against the paper. Allow write access to the working directory. Results go to the ignored `output/` folder. Each run overwrites its own outputs. See `output/session.txt` for the active R environment.

Tested with R 4.4.1, quanteda 4.3.1, quanteda.textstats 0.97.2, tidyverse 2.0.0, dplyr 1.2.0, ggplot2 4.0.2, patchwork 1.3.2 and ragg 1.5.0. Use dplyr 1.1.1 or newer. Font rendering may vary across systems.

## Manuscript guide

The [four reference figures](figures/) follow the paper's numbering. The script writes 300 dpi PNGs and vector PDFs under `output/png/` and `output/pdf/`. Table numbers below correspond to `output/tables/Table_<number>.csv`. Supporting estimates are in `output/data/`.

| Item | Sample and calculation |
|---|---|
| [Figure 1](figures/figure_1.png) and Table 1 (p. 17) | Figure 1A compares source and overlap type-token ratios. Figure 1B and 1C correspond to Table 1A and 1B. Distances are one minus cosine similarity to the source. Zero is the source compared with itself. Two-sided one-sample t-tests against zero give pooled means of 0.219 for complete Reels and 0.308 for overlap (86 pairs each). Distance does not count omitted facts. |
| [Figure 2](figures/figure_2.png) | Positive plus negative LSD2015 matches divided by tokens in the same stream, plotted as percentages. Paired two-sided tests compare complete Reels and overlap with their respective sources (86 each). |
| Table 2 (p. 19) | NRC-VAD lexical arousal. Each difference is Instagram minus its paired YouTube source, with a two-sided paired t-test and 95% CI. Original content excludes nine empty components **and their corresponding sources** (77 pairs). |
| [Figure 3](figures/figure_3.png) and Table A3 (p. 31) | Event minus baseline within outlet, with two-sided independent-samples Welch tests and 95% CIs. Panel A shows percentage-point changes in sentiment. Panel B shows distance units for all three Instagram texts. A3 reports only the complete-Reel series in B. B/S means baseline/stress. A positive delta means greater distance during the event. |
| [Figure 4](figures/figure_4.png) | 77 Reels with both components. Within-outlet standardized component and complete-Reel scores, linear fits with 95% confidence bands and Pearson correlations in correlations.csv. Components contribute to the whole, so these correlations cannot identify editorial intent. |
| Table A1 (p. 30) | 24 outlet counts transcribed from the manuscript. The script checks row sums and totals (1,214 Instagram, 3,321 YouTube). The available platform exports do not cover the entire inventory. Zeros are preserved as reported. |
| Table A2 (p. 30) | Transcript token counts, sample SDs and means over pairs. Use default quanteda tokens for full YouTube transcripts. For Instagram, sum overlap and original token counts after sentence splitting. This drops sentence delimiters on Instagram. These descriptive counts differ from cleaned analytical denominators. |

All tests use unrounded inputs. For Tables 1 and A3, one, two and three stars denote p below .05, .01 and .001. Counts reflect pairs even when the same YouTube URL occurs twice. The event window covers January 7–14, 2026 inclusive, by Instagram posting date in UTC. Baseline covers all other sample dates. The analysis ignores the legacy Period and Information_Loss columns.

## Data and scope

- [data/raw](data/raw/) preserves the four supplied CSVs. The analysis starts with Full_Content_YT and Full_Content_IG in Matched_Full_BERT_Results_Final.csv. Transcripts were generated with Whisper and corrected for punctuation and typos using GPT-5.2. The two platform exports and matched_pairs.csv provide provenance. Collection, transcription, political classification and candidate selection are upstream of this workflow.
- [data/reference](data/reference/) contains the URL crosswalk, the Table A1 inventory and archived scores. Pair_ID is assigned by joining both URLs. [text.R](scripts/text.R) checks the posting interval (0–48 hours) and at least eight consecutive shared lowercased alphanumeric tokens. Same-outlet attribution comes from the supplied pairs. See pair_audit.csv for the individual checks.
- IG_Overall is the complete Reel and YT_Overall is the full source. Split the Reel at periods, question marks, exclamation marks and newlines. A segment that occurs verbatim in the source after lowercasing and punctuation removal goes into IG_Overlap. The rest forms IG_Original. Original describes the matching outcome and does not establish authorship. The eight-word eligibility check is separate from this partition.
- [scores.R](scripts/scores.R), [tables.R](scripts/tables.R), [figures.R](scripts/figures.R) and [check.R](scripts/check.R) run in that order after text processing. common_sample.csv compares all three semantic distances on the same 77 pairs.

### Processing detail for reviewers

The methods describe retaining numbers and symbols for sentiment. Figure 2 follows this rule. To reproduce the submitted Figures 3A and 4, the default analysis also removes standalone numbers and symbols, as in the TTR and arousal calculations. The script exports sensitivity.csv, event_punctuation_only.csv and correlations_punctuation_only.csv so readers can apply the Figure 2 rule across sentiment comparisons. These alternatives do not replace the manuscript figures.

## Recompute the archived scores (optional)

Both switches work independently. Obtain the NRC-VAD Lexicon v2.1 unigram TSV from the [lexicon author](https://saifmohammad.com/WebPages/nrc-vad.html) under its terms. The dictionary itself is excluded. Supply a path to the file with term and arousal columns. Each exact lowercase unigram match contributes its rating once per occurrence. Unmatched words are excluded. The output includes matched counts and coverage.

```sh
NRC_VAD="/path/to/unigrams-NRC-VAD-Lexicon-v2.1.txt" Rscript run_all.R
```

For Sentence-BERT, use Python 3.10 and allow a model download on first use. [bert.py](scripts/bert.py) pins the all-MiniLM-L6-v2 revision, splits transcripts into nonoverlapping chunks of up to 254 WordPieces, normalizes chunk embeddings, weights them by token count and normalizes the resulting document vector. It checks the recomputed distances against the archived scores (absolute tolerance 0.00001).

```sh
python3.10 -m venv .venv
.venv/bin/python -m pip install -r requirements.txt
REBUILD_BERT=1 PYTHON=.venv/bin/python Rscript run_all.R
```

Earlier notebooks, historical figures and formatted table drafts remain available in the [previous revision](https://github.com/dewoo0704/capstone-research-project/tree/ef04e2a27dd67ee4be94f75f182ef79d18828e1f).
