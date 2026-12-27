# Analysis code

Code for the article "Human Uniqueness Beliefs, AI Threat Perceptions, and Perceived Educational Credential Barriers in the School-to-Work Transition: Longitudinal Survival Evidence from Korea".

## Data

The analyses use the Korean Education and Employment Panel II (KEEP II). The data are not included here; they are available to researchers on request from the Korea Research Institute for Vocational Education and Training (KRIVET). Place the files in a folder named `data/` under these names:

| File | Content |
|---|---|
| `data/keep2_waves1_7.sav` | Longitudinal file, Waves 1–7 |
| `data/keep2_wave4_supplement.sas7bdat` | Wave 4 supplementary survey |
| `data/keep2_wave4.sav` | Wave 4 file (source of the weight `Y20_WT`) |

## How to run

Open R in this folder and run `source("run_all.R")`. Results are written to `output/`. The file `output/analysis_data.rds` contains respondent-level data and must not be shared.

| Script | Produces |
|---|---|
| `00_setup.R` | Packages, file locations, helper functions, model terms |
| `01_prepare_data.R` | Analytic sample (N = 1,816) and person-period file (4,301 person-waves) |
| `02_descriptives.R` | Tables 1, 3, S2, and S3; reliabilities; Figure 2 |
| `03_main_models.R` | Table 4, Wald tests, minimum detectable effects, Figure 3 |
| `04_time_varying_associations.R` | Wave-specific hazard ratios |
| `05_exploratory_interactions.R` | Follow-up tests for Model 7 of Table 4; Table S4 |
| `06_robustness.R` | Robustness analyses, subpopulation check, original Cox model |
| `07_figure1.R` | Figure 1 |

Table 2 and Table S1 describe constructs and survey items and need no code.

Figures 2 and 3 are drawn from the same estimates as the figures in the article; titles, panel labels, and legend placement differ slightly from the published versions.

## Software

R 4.3.2 with survey 4.4-2, survival 3.5-7, haven, dplyr, tidyr, ggplot2, scales, and MASS.
