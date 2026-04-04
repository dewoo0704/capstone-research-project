
# Ninety Second Politics: Cross Platform Repurposing of Political News

## 📌 Project Overview
This repository contains the data, code, and analysis for the study, which examines how U.S. news outlets trim and repurpose long-form YouTube videos into Instagram Reels. The research investigates the supply side of short-form video news, focusing on how platform constraints influence **information loss** and **sensational framing**.

## 🔍 Key Research Findings
* **Information Distillation:** Trimming reduces redundancy, resulting in clips with higher lexical density (TTR) that appear more polished.
* **Semantic Drift:** Despite higher density, there is statistically significant information loss (averaging 0.25) as background narratives and context are removed to fit time limits.
* **Sensationalism Surge:** Repurposed clips show a modest but consistent increase in sensational framing compared to their original YouTube sources.
* **Partisan Gatekeeping:** Evidence suggests that sensational framing rises most clearly when an event (e.g., the Minneapolis ICE incident) is politically unfavorable to an outlet's aligned audience.

## 📂 Repository Structure
Following best practices for reproducible research, this project is organized as follows:
* `/data`: Contains raw transcripts and metadata collected via Instagram scrapers and the YouTube API.
* `/scripts`: R scripts for text preprocessing and dictionary-based analysis using the `quanteda` package.
* `/notebooks`:
    * `capstone.Rmd`: Statistical tests for Lexical Diversity (TTR) and sentiment intensity.
    * `BERT_capstone.ipynb`: Python implementation of **Sentence-BERT (all-MiniLM-L6-v2)** to calculate Cosine Similarity and semantic loss[cite: 198, 200].
* `/results`: Visualizations including TTR comparison plots, semantic drift charts, and sentiment heatmaps.

## 🛠️ Methodology & Tools
* **Transcription:** All video audio was processed using **OpenAI Whisper (GPT-5.2 model)** to ensure high-quality, consistent transcripts.
* **Sentiment Analysis:** Utilized the **Lexicoder Sentiment Dictionary (LSD2015)** to quantify emotional density.
* **Information Loss:** Employed **Sentence-BERT** to map text into continuous vector spaces for measuring contextual integrity[cite: 198, 199].

## 📝 Citation & Contact
* **Author:** Jay Sheng-Te Wu
* **Date:** April 2026
* **Keywords:** Short-Form Video, Platform Repurposing, Political News, Information Loss, Sensational Framing.
* **Note:** The author is a master’s student in Political Science at Columbia University. This study was completed as a master’s capstone paper under the supervision of faculty advisors.

