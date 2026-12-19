# The Second Cut: Cross-Platform Repurposing of Political News Videos

Jay Sheng-Te Wu · Replication package

The sample comprises 86 Instagram Reels matched to 84 YouTube videos from the Associated Press, CNN, Newsmax and USA TODAY. Each observation is a Reel–YouTube pair.

## Replication

Run these commands from the repository root. Install the R packages only once.

```sh
Rscript -e 'install.packages(c("tidyverse","quanteda","quanteda.textstats","patchwork","ragg"), repos="https://cloud.r-project.org")'
Rscript run_all.R
```

[run_all.R](run_all.R) uses archived Sentence-BERT distances and NRC-VAD scores by default. After installation, the analysis runs offline in R. It checks selected results against the manuscript and saves software versions in `output/session.txt`.

## Files and outputs

| Location | Contents |
|---|---|
| [data/raw/](data/raw/) | Platform exports and matched pairs. The analysis reads transcripts from `Matched_Full_BERT_Results_Final.csv`. |
| [data/reference/](data/reference/) | Pair identifiers, outlet counts from Table A1 and archived scores |
| [scripts/](scripts/) | Text processing, scoring, estimation, plotting and verification, in execution order |
| [figures/](figures/) | Manuscript Figures 1–4 |
| `output/` | Generated tables (CSV), figures (PNG and PDF) and supporting estimates in `data/` |

## Guide to results

| Manuscript | Analysis |
|---|---|
| Figure 1 and Table 1 | Lexical diversity (Figure 1A) and semantic distance from the YouTube source (Figure 1B–C and Table 1) |
| Figure 2 | Paired comparisons of sentiment intensity |
| Table 2 | Paired differences in lexical arousal (Instagram minus YouTube). Nine pairs lack original content, leaving 77 for that comparison. |
| Figure 3 and Table A3 | Event minus baseline by outlet, using Welch tests. Table A3 covers complete Reels in Figure 3B. The event window is January 7–14, 2026 (Instagram posting date, UTC). |
| Figure 4 | Within-outlet correlations for 77 Reels with both overlap and original content |
| Tables A1 and A2 | Outlet counts and transcript lengths. Instagram lengths sum the two components after sentence splitting. |

Figure 2 retains numbers and symbols. Figures 3A and 4 exclude them. For estimates using the Figure 2 rule throughout, see `event_punctuation_only.csv` and `correlations_punctuation_only.csv` in `output/data/`.

<details>
<summary>Software versions and optional score reconstruction</summary>

Tested with R 4.4.1, quanteda 4.3.1, quanteda.textstats 0.97.2, tidyverse 2.0.0, dplyr 1.2.0, ggplot2 4.0.2, patchwork 1.3.2 and ragg 1.5.0. Use dplyr 1.1.1 or newer.

**Lexical arousal.** Download the [NRC-VAD v2.1 unigram file](https://saifmohammad.com/WebPages/nrc-vad.html) separately and specify its path.

```sh
NRC_VAD="/path/to/unigrams-NRC-VAD-Lexicon-v2.1.txt" Rscript run_all.R
```

**Semantic distance.** Use Python 3.10. The first run downloads the model revision specified in [bert.py](scripts/bert.py).

```sh
python3.10 -m venv .venv
.venv/bin/python -m pip install -r requirements.txt
REBUILD_BERT=1 PYTHON=.venv/bin/python Rscript run_all.R
```

</details>
