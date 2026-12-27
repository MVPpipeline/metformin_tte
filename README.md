# Metformin vs sulfonylurea and incident atrial fibrillation

Analysis code for *Metformin and risk of atrial fibrillation: a study in 17,088 US veterans with newly diagnosed type 2 diabetes* (citation to be added). This target trial emulation compares sustained metformin vs sulfonylurea monotherapy in the VA health care system, using propensity score matching and Cox models.

## Authors

- Ruifeng Li (strui@channing.harvard.edu): analysis code
- Elias Allara (ea431@medschl.cam.ac.uk): tables and figures

## Scripts

### `analysis/`

| Script | Output |
|---|---|
| `1_read_data.R` | Data preparation (sourced by all scripts) |
| `2_desc.R` | Table 2 |
| `3_main.R` | Figure 2B, eFigure 1 |
| `4_subgroups.R` | Figure 3, eFigure 2 |
| `5_kmplots.R` | Figure 2A |
| `6_competingrisk.R` | Competing-risk analysis |
| `7_mice.R` | eFigures 3-4 |
| `function_*.R` | Matching, Cox models, Kaplan-Meier plots, multiple imputation |

### `presentation/`

| Script | Output |
|---|---|
| `0_init.R` | Settings and helper functions |
| `1_main.R` | Formatted Table 2, forest plots (Figures 2B and 3, eFigures 1-4) and eTable 1 |

## How to run

1. Within the VA, set the working directory in `analysis/1_read_data.R` (and `analysis/3_main.R`). The cohort file is expected at `../Data/sulf_data.csv`.
2. From `analysis/`, run scripts `2_` to `7_` in any order. Each one sources `1_read_data.R` and the functions it needs.
3. The `presentation/` scripts run outside the VA environment on aggregate results that have been cleared for export. Set `homefolder` in `0_init.R`, then run `1_main.R`.