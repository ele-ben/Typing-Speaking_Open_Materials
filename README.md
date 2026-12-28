# Data and analysis code

Data and code for the manuscript "Co-activation of phonology and orthography in written language switching can increase between-language interference" and its Supplementary Materials.
Benini, Philipp, Roembke

## How to run
1. Open `TySp.Rproj` in RStudio (or set this folder as the working directory).
2. Open `analyses/analyses_exp1+2_clean.R`, set `exp = "Exp1"` or `exp = "Exp2"`, and run it line by line or with `source(..., echo = TRUE)`. Run it once per experiment.

Figures are saved in `figures/`.

## Files
All csv files use `;` as separator and `,` as decimal mark (`read.csv2`).

| File | Content |
|---|---|
| `analyses/analyses_exp1+2_clean.R` | All analyses of the manuscript and of the Supplementary Materials |
| `analyses/plots_manuscript_clean.R` | Figures 2-5 (called by the main script) |
| `analyses/plots_supplementary_clean.R` | Figures S1-S6 (called by the main script) |
| `data/Exp1/ready/tysp_52.csv`, `data/Exp2/ready/tysp_55.csv` | Trial data of all recruited participants, before exclusions |
| `data/Exp*/ready/participants_Exp*.csv` | One row per recruited participant: LexTALE scores, language and typing skills, ratings of pronunciation similarity (see below) |
| `tables/Exp*_typing_speed_results.csv` | Typing test, one row per participant and sentence |
| `tables/targets_info+PHOR.csv`, `tables/exp2_TySp_stimuli.csv` | Stimuli of Exp. 1 and Exp. 2 (Table S1) |

## Main variables in the trial data
| Variable | Meaning |
|---|---|
| `pp` | Participant number |
| `block`, `trial` | Block and trial number |
| `task` | Response language (`en` = English, L2; `de` = German, L1) |
| `condition` | `Type`, `TySp` = Type+Speak, `TyTT` = Type+Tongue-Tap |
| `lang_rep` | Language repetition (TRUE) or switch (FALSE) |
| `leven_dis` | Levenshtein distance between the German and the English word |
| `RT_Written_First`, `RT_Written_FullWord` | RT of the first and of the last keypress (ms) |
| `EnteredText`, `Accuracy` | Typed response; whole-word accuracy (1 = correct) |
| `error` | Error coded by the experimenter: `0` = spoken in the wrong language, `x` = instructions not followed |

## Main variables in the participant files
| Variable | Meaning |
|---|---|
| `pp` | Participant number, as in the trial data |
| `age`, `gender` | Age in years; `female`, `male` or `non-binary` |
| `lextale_german`, `lextale_english` | LexTALE scores (%) |
| `DE_...`, `EN_...` | German and English: age of acquisition (`aoa`), probability of reading a book and of communicating in the language (%), self-rated speaking, listening and reading skills (0-10) |
| `typing_age_started`, `typing_skill`, `typing_share_computer_vs_hand` | Age when started typing; self-rated typing skills (0-10); share of typing versus writing by hand (0-10) |
| `similarity_<english>_<german>` | Rated similarity of the pronunciation of the two words (1 = completely different, 7 = identical) |

Language and typing skills are given only for the final sample (N = 48 per experiment). Empty cells are missing data.
