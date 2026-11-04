# Cross-Platform News Repurposing

This replication package studies how four U.S. news outlets repurpose long-form YouTube videos as Instagram Reels. The corrected workflow uses 86 matched pairs and distinguishes the complete Reel from the sentence-overlap component.

## Main corrections

- Event windows use the Instagram publication time in UTC. The stress window is January 7–14, 2026, inclusive.
- Text metrics use the same token stream for the sentiment numerator and denominator.
- Figure 2 removes punctuation while retaining numbers and symbols. Its paired tests use the 86 matched pairs.
- Sentence-BERT is applied to full transcripts through token-safe chunking and length-weighted document embeddings, avoiding silent truncation.
- Semantic results are described as semantic distance or information loss; they do not directly count omitted facts.

## Repository structure

- `data/`: source and matched-pair data.
- `scripts/capstone.R`: corrected text, event-window, table, and diagnostic analysis.
- `scripts/preprocessing_sensitivity.R`: Figure 2 preprocessing comparison.
- `scripts/chunked_bert.py`: full-transcript Sentence-BERT analysis.
- `scripts/generate_figures.R`: publication-ready Figures 1–6.
- `results/f1.png`–`results/f6.png`: 300 dpi figures sized for a U.S. Letter text block.
- `results/figures/`: vector PDF versions.
- `results/diagnostics/` and `results/tables/`: derived data used by the figures and manuscript tables.

## Reproduce the analysis

Run commands from the repository root:

```bash
Rscript scripts/capstone.R
Rscript scripts/preprocessing_sensitivity.R
python3 scripts/chunked_bert.py
Rscript scripts/generate_figures.R
```

The R workflow requires `tidyverse`, `quanteda`, `lubridate`, `patchwork`, `scales`, and `ragg`. The Python workflow requires `numpy`, `pandas`, `scipy`, `torch`, `transformers`, `sentence-transformers`, and `matplotlib`. The BERT script uses `sentence-transformers/all-MiniLM-L6-v2` at the pinned model revision and runs locally on CPU; download that model to the Hugging Face cache before running in offline mode.

The notebooks and original Word tables are retained as archival materials. The scripts and CSV files listed above contain the corrected analysis used for the current figures and reported values.
