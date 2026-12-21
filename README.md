# GESTPAUS---Reproductibility-materials

Code accompanying the article **Gesture-Pause Timing as a Cue for Turn Management in Multiparty Interaction** (Philosophical Transactions B, under review).

The repository contains (1) the Python script that extracts pause and gesture measures from ELAN annotation files, and (2) the R script that cleans the extracted data, runs all statistical analyses of the paper and produces its figures.

## Repository content

| File | Description |
|---|---|
| `extract_gesture_pause.py` | Extraction of pauses, gestures and phase measures from the ELAN files |
| `analysis.R` | Full R pipeline: data preparation, analyses, figures |
| `analysis_report.Rmd` | Runs `analysis.R` and renders every table, test and figure in one HTML report |
| `GESTPAUS.Rproj` | RStudio project (sets the working directory to the project root) |
| `requirements.txt` | Python dependencies |

## How to run

**Statistical analyses (R)**: the processed dataset (df_gestpause.csv), available upon request, must be placed in the data/ directory before running the analyses.

1. Open `GESTPAUS.Rproj` in RStudio (or set the working directory to the project root).
2. Run `analysis.R` from top to bottom (Ctrl/Cmd + Alt + R). Figures are saved in `figures/`.
3. Optional: knit `analysis_report.Rmd` to get all outputs in a single HTML file.

Warnings that are expected: "package built under R version 4.5.3" (harmless), and "cannot compute exact p-value with ties" for some Wilcoxon tests (R then uses the normal approximation).

**Extraction (Python)**: requires the ELAN files, which are not distributed here.

```
python3 -m install -r requirements.txt
python3 extract_gesture_pause.py --input-dir <folder with .eaf files> --output-dir <output folder>
```

## Software

- R 4.5.0 with `tidyverse` 2.0.0, `patchwork` 1.3.0, `TOSTER` 0.8.6, `BayesFactor` 0.9.12-4.8 (requires `Rcpp` >= 1.1.1; tested with 1.1.2). To render the report: `rmarkdown`, `knitr`.
- Python [3.11.3] with `pympi-ling` and `pandas`.

The full `sessionInfo()` is printed at the end of `analysis.R`.

## Data

Annotations come from the MULTISIMO corpus (https://aclanthology.org/L18-1466/). The analysed sections are the introduction and the three questions of the report task: 1160 pauses (426 within-speaker, 734 between-speaker), of which 122 overlap with at least one representational gesture. These pauses give **126 gesture-pause overlaps**, which are the rows of `df_gestpause.csv` and the unit of analysis (four pauses overlap with two gestures; a gesture overlapping two pauses is counted once per pause).

`df_gestpause.csv` uses a comma as field separator and a period as decimal mark.

| Variable | Description |
|---|---|
| `source_file`, `section` | ELAN file and section of the task |
| `pause_start`, `pause_end`, `pause_dur_ms` | Pause onset, offset (ms) and duration |
| `pause_type` | `turn-shift` (between-speaker) or `turn-hold` (within-speaker) |
| `speaker_before`, `speaker_after`, `speaker_gesture`, `gesture_role` | Speakers around the pause, speaker producing the gesture, and whether this speaker is the one before or after the pause |
| `to_check` | Pause next to overlapping speech (combined speaker label), flagged for manual validation; all flagged cases were checked and are kept |
| `gesture_type`, `gesture_start`, `gesture_end` | Gesture category and boundaries (ms) |
| `dominant_phase` | Gesture phase with the largest overlap with the pause (preparation, stroke, hold, retraction) |
| `overlap_*_pct` | Proportion of the pause covered by each phase |
| `gesture_onset_normalised`, `gesture_offset_normalised` | Gesture onset and offset relative to the pause boundaries (0 = pause onset, 1 = pause offset) |
| `*_start_norm`, `*_end_norm` | First onset / last offset of each phase type, relative to the pause (0 = pause onset, 1 = pause offset; negative = before, above 1 = after) |
| `PPC` | Pause at a point of possible completion (`PPC`) or not (`Non-PPC`) |

Derived in `analysis.R`: normalised gesture onset and offset, position of the gesture relative to the pause (begins before, ends after, spans the pause), and the **configuration** (anticipatory = dominant preparation, conclusive = dominant retraction, overlapping = dominant stroke or hold).

### Extraction criteria (`extract_gesture_pause.py`)

- **Pauses**: intervals labelled `(no speaker)` on the `Turns` tier that fall entirely within a relevant section. In the original annotation they correspond to silences longer than 200 ms (the script applies no minimum duration). `report - Queation 3` is a misspelled section label in one session of the original corpus; it is kept on purpose so that this session is included (`analysis.R` recodes it to `Question 3`). `report - Closing` yields no pause (very short sections, mostly the moderator thanking the participants). The original annotation of short pauses may not be exhaustive.
- **Pause type**: within-speaker (`turn-hold`) if the speaker before and after the pause is the same, between-speaker (`turn-shift`) otherwise.
- **Gestures**: only the gestures of the speaker(s) producing the turn before and/or after the pause (tiers `Gestures_{speaker}`), retained if they overlap the pause by at least 1 ms. Beat gestures and `N/A` annotations are excluded (`EXCLUDED_GESTURE_TYPES`). In the dataset used for the paper this exclusion was originally done manually in a spreadsheet; the script reproduces it.
- **Gesture phases** (`Gesture_Phase` tier): preparation, stroke, hold (including post-stroke hold) and retraction, restricted to phases contained in the gesture interval. Boundaries are the first onset and the last offset of each phase type within the gesture.
- **Outputs**: one row per gesture-pause overlap (df_gestpause.csv), one row per pause (df_all_pauses.csv, generated for verification purposes and not used by analysis.R) and a processing log (df_gestpause_LOG.csv). The script also prints the section labels it does not use, to spot spelling variants.

### Manual steps (not performed by the scripts)

- Pause boundaries were checked manually against the acoustic signal and corrected in the `.eaf` files; the resulting pause classification (within / between speaker) was checked manually, in particular for overlapping speech.
- Gesture phases were annotated manually in ELAN following Wagner et al. (2014).
- `PPC`: each pause was manually assessed to determine whether it occurred at a point of possible completion, based on syntactic, lexical, pragmatic and prosodic cues, using the transcription and the audio signal. The resulting PPC column was manually added to the extracted dataset (df_gestpause.csv). This annotation step is not automated by the Python script.

## Analyses (`analysis.R`)

| Section | Content | Main outputs |
|---|---|---|
| 1 | Data preparation, integrity checks | counts of overlaps, pauses and distinct gestures |
| 2 | Overview of gesture-pause overlap: overlap rate by pause type, then pause duration by pause type (each pause counted once) | chi-squared test, Wilcoxon test, Bayesian t-test, TOST, density figure |
| 3 | Gesture timing relative to pause boundaries | percentages, Fisher tests |
| 4 | Distribution of dominant phases by pause type | chi-squared test, bar figure |
| 5 | Gesture configurations | counts, position relative to the pause, share of the pause covered, figures |
| 6 | Preparation (anticipatory configuration) | Wilcoxon tests, Spearman correlation, boxplot |
| 7 | Retraction (conclusive configuration) | Wilcoxon tests, Spearman correlation, boxplot |
| 8 | Stroke and hold (overlapping configuration) | descriptives, boxplots |
| 9 | Points of possible completion (PPC) | Fisher tests with Holm correction, Wilcoxon tests |

Statistical details:

- Pause duration is compared across pause types with a Wilcoxon rank-sum test (Hodges-Lehmann estimate and 95% CI, between-speaker minus within-speaker). With tied values R uses the normal approximation.
- The Bayesian t-test is run on log-transformed durations with the default JZS prior (Cauchy, scale = 0.707) using `BayesFactor::ttestBF`; BF01 is the inverse of the BF10 returned by the package.
- The equivalence test (TOST) is run on log-transformed durations (Welch t-test) with bounds of +/- log(1.25), i.e. a duration ratio between 0.80 and 1.25. The reported p-value is the larger of the two one-sided tests.
- Overlap rates and pause durations are computed on pauses, each pause counted once (122 distinct pauses; overlap rates are divided by the corpus totals above). All other analyses use the 126 gesture-pause overlaps as observations.
- In section 9, odds ratios are the odds of PPC in a configuration versus the others; p-values are also given with Holm correction for the three comparisons.

## Figures

| File in `figures/` | Figure in the paper |
|---|---|
| `figure_pause_duration` | Fig. 3 |
| `figure_dominant_phases` | Fig. 4a |
| `figure_configurations_timeline` | Fig. 4b |
| `figure_prep_retr_combined` | Fig. 5 (a, b) |
| `figure_stroke_hold_onset_offset` | Fig. 6 |
| `figure_configurations_positions` | Supplementary material |

Each figure is saved as PDF and EPS (the EPS format does not support transparency).

## Data availability

The Python extraction script and the R analysis code are available in this repository.

The processed dataset (df_gestpause.csv) required to reproduce the statistical analyses and figures reported in the paper is available from the corresponding author upon request.

The ELAN annotation files (.eaf), including the manual corrections and additional annotations, are not currently redistributed in this repository. Access to these files is subject to the applicable data-sharing conditions of the MULTISIMO corpus.

## Licence

The source code in this repository is released under the MIT License (see the LICENSE file). This licence applies to the code only and does not extend to the MULTISIMO corpus, its annotations or the derived datasets.

## Citation

CHARUAU, D. & HARTE, N. (under review). Gesture-Pause Timing as a Cue for Turn Management in Multiparty Interaction. Philosophical Transactions B.

## Contact

Delphine Charuau, Trinity College Dublin, charuaud@tcd.ie
