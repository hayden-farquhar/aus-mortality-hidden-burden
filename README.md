# The Hidden Burden of Mortality: A Multiple Cause of Death Analysis Across Australian ICD-10 Conditions

**Author:** Hayden Farquhar, MBBS MPHTM
**Affiliation:** Independent Researcher
**Email:** hayden.farquhar@icloud.com
**ORCID:** [0009-0002-6226-440X](https://orcid.org/0009-0002-6226-440X)
**Repository:** [github.com/hayden-farquhar/aus-mortality-hidden-burden](https://github.com/hayden-farquhar/aus-mortality-hidden-burden)

## Overview

This repository contains the analysis code, derived data, and results for a secondary analysis of publicly available Australian mortality data. The primary contribution is quantifying the **multiple-to-underlying cause ratio**: how many times as often a condition appears anywhere on the death certificate compared with being selected as the underlying cause of death. This is a simplified (crude, non-age-standardised) form of the established SRMU (Standardized Ratio of Multiple to Underlying cause) from Desesquelles et al. (2010).

**Scope note:** the accompanying manuscript covers the multiple-to-underlying ratio across ICD-10 mortality conditions only. The repository also retains exploratory hospital-procedure and PBS linkage analyses (scripts 18, 19, 12c and related outputs) that are *not* part of the manuscript and are provided for transparency.

A ratio of 1.0 means a condition is only ever the underlying cause (e.g., intentional self-harm). A ratio of 27.7 (hypertension) means the condition appears nearly 28 times more often as *any* cause than as the *underlying* cause, revealing a massive hidden burden invisible to standard mortality statistics.

**Article:** [Discover Public Health 23:1609](https://doi.org/10.1186/s12982-026-02909-8)
**Preprint:** [medRxiv](https://doi.org/10.64898/2026.02.07.26345820)
**Pre-registration:** [OSF](https://doi.org/10.17605/OSF.IO/K46RN)
**Ethics:** Not required (publicly available aggregated data, no individual-level records).
**Code:** https://github.com/hayden-farquhar/aus-mortality-hidden-burden

## Correction Notice (v1.2.0)

The mortality data analysed here are deaths registered in 2024 (ABS Causes of Death, Australia, 2024; N = 187,268). Releases up to v1.1.1, the published article and the preprint label them as 2023. Two of the three ratio band counts in Section 3.7 of the article are also wrong. No other count, ratio, confidence interval or test result changes. A correction has been requested from the journal. See [CHANGELOG.md](CHANGELOG.md).

Independent reproducibility review and identification of the data-year and Section 3.7 bin-count discrepancies: Dr. Pulkit Singhal (Auggie Health Inc.).

## Pre-Registered Hypotheses

| ID | Hypothesis | Primary Test | Result |
|----|-----------|-------------|--------|
| H1 | Hypertension ratio differs by sex | Wilcoxon signed-rank | Not supported (p_holm = 0.25) |
| H2 | Avoidable conditions have higher geographic CV | Mann-Whitney U | Not supported (p_holm = 0.87) |
| H3 | Mental health ratio differs by sex, driven by substance use | Wilcoxon signed-rank | Not supported (p_holm = 0.07) |

All results reported regardless of significance, per pre-registration commitment. Multiple testing corrected via Holm-Bonferroni across all tests.

## Data Sources

Raw data are **not included** in this repository as they are publicly available and in some cases very large. Download from:

| Source | Description | URL |
|--------|------------|-----|
| ABS Causes of Death, Australia, 2024 (released 14 November 2025) | Cubes 01-15 (underlying, multiple, state, temporal) | https://www.abs.gov.au/statistics/health/causes-death/causes-death-australia/2024 |
| AIHW Hospital Procedures | Admitted patient procedure data cubes (2017-18 to 2023-24) | https://www.aihw.gov.au/reports-data/myhospitals/sectors/admitted-patients |
| AIHW Hospital Diagnoses | Principal diagnosis data cubes (2017-18 to 2023-24) | https://www.aihw.gov.au/reports-data/myhospitals/sectors/admitted-patients |
| AIHW Avoidable Deaths | NHA indicator 16 classification and state tables | https://www.aihw.gov.au/reports/life-expectancy-deaths/deaths-in-australia |
| AIHW Burden of Disease | ABDS 2024 update (YLL, YLD, DALY by state/disease) | https://www.aihw.gov.au/reports/burden-of-disease/australian-burden-of-disease-study |
| AIHW Mental Health | Emergency department presentations by state | https://www.aihw.gov.au/reports/mental-health-services/mental-health-services-in-australia |
| PBS Prescribing Statistics | ATC Level 2 prescriptions by month/age | https://www.pbs.gov.au/info/statistics/expenditure-prescriptions |
| ABS Population Estimates | Quarterly ERP by state, sex, age | https://www.abs.gov.au/statistics/people/population/national-state-and-territory-population |

Place downloaded files in the following structure relative to the project root:

```
Confirmatory exploration/Data from sources/
  1A ABS Causes of Death Data/
  1B AIHW Potentially Avoidable Deaths Classification/
  2A PBS Prescribing Statistics/
  2B AIHW Mental Health Services/
  2C AIHW Burden of Disease/
  2E ABS Population Estimates/
  3A AIHW Hospital Procedures Data Cubes/
  3B AIHW Principal Diagnosis Data Cubes/
  3C AIHW Admitted Patient Data/
```

## Software Requirements

- **R** >= 4.2.0
- **RStudio** (recommended, sets working directory via `.Rproj`)
- R packages: `tidyverse`, `readxl`, `scales`, `ggrepel`

Install packages:

```r
install.packages(c("tidyverse", "readxl", "scales", "ggrepel"))
```

## Reproduction Instructions

All scripts assume the working directory is `Analysis/` (set automatically by opening `Analysis/Analysis.Rproj` in RStudio). Run scripts in numerical order:

### Phase 1-2: Data Inspection and Cleaning
| Script | Description | Inputs | Outputs |
|--------|------------|--------|---------|
| `01_inspect_data.R` | Inspect all raw data files, report structure | Raw ABS/AIHW Excel files | `outputs/data_structure_report.txt` |
| `02_clean_abs_data.R` | Clean ABS mortality cubes into tidy CSVs | Raw ABS Excel cubes | Core mortality CSVs in `outputs/` |
| `03_clean_aihw_data.R` | Clean AIHW hospital cubes into tidy CSVs | Raw AIHW Excel cubes | Hospital CSVs in `outputs/` |

### Phase 3: Exploratory Analysis
| Script | Description |
|--------|------------|
| `04_exploratory_analysis.R` | Ratio calculations, hospital-mortality concordance, initial figures |
| `04b_figure_fixes.R` | Revised figures with improved formatting |
| `04c_figure_fixes_round2.R` | Final figure revisions |
| `04d_chapter_ratio_figure.R` | Chapter-level multiple-to-underlying ratio figure (Supplementary Figure S1) |
| `08_fig6_fix.R` | Fix hospital vs mortality scatter plot |
| `09_multimorbidity_complexity.R` | Death certificate complexity analysis |
| `10_sex_stratified_hidden_burden.R` | Sex-stratified ratio analysis |
| `11_state_mortality_profiles.R` | Geographic variation (CV by state) |

### Phase 4: Confirmatory Data Preparation
| Script | Description |
|--------|------------|
| `12_data_prep_confirmatory.R` | Extract all data needed for hypothesis tests |
| `12b_fix_extractions.R` | Structure H1/H3 data, fix PBS extraction |
| `12c_temporal_pbs_ed_cv.R` | Cube 14 temporal data, PBS fix, ED data, full ratio table |
| `12d_fix_issues.R` | Fix H2 rate conversion, population adjustment, avoidability merge |

### Phase 5: Confirmatory Tests
| Script | Description |
|--------|------------|
| `13_confirmatory_H1_hypertension.R` | H1: Hypertension ratio sex difference |
| `14_confirmatory_H2_geographic.R` | H2: Geographic variation by avoidability |
| `15_confirmatory_H3_mental_health.R` | H3: Mental health ratio sex difference |
| `16_holm_bonferroni_summary.R` | Holm-Bonferroni correction across all tests |

### Phase 6: Exploratory Extensions
| Script | Description |
|--------|------------|
| `17_mur_ranking_table.R` | Full ratio ranking for 663 conditions |
| `18_hospital_mortality_linkage.R` | Hospital procedure volume vs ratio linkage |
| `19_pbs_vs_mortality.R` | PBS prescribing vs hypertension mortality trends |
| `20_temporal_high_mur.R` | Temporal trends for high-ratio conditions |
| `21_fig1_mur_concept.R` | Figure 1: Conceptual ratio illustration |
| `22_reviewer_sensitivity_analyses.R` | Sensitivity analyses: eye domain, Poisson CIs, crude rate Spearman |

## File Descriptions

### `data/` — Derived Data
Core mortality tables, hospital data, and analysis outputs. See `CODEBOOK.md` for column-level documentation.

### `data/confirmatory/` — Hypothesis Test Data and Results
Input data and statistical results for the three pre-registered hypotheses plus Holm-Bonferroni correction.

### `data/exploratory/` — Exploratory Analysis Data
Complete ratio rankings, temporal trends, PBS prescribing linkage, and hospital-mortality concordance.

### `results/` — Human-Readable Result Summaries
Text-format summaries of confirmatory and exploratory analyses.

### `figures/` — All Figures
35 PNG figures covering exploratory, confirmatory, and supplementary analyses.

## Key Findings

- **Average 3.5 causes per death certificate** (consistent with international literature)
- **Hypertension ratio = 27.7** (41.8 males, 21.2 females) — the largest hidden burden among common conditions
- **663 conditions ranked by ratio** from 1.0 (external causes like self-harm) to 281.1 (surgical complications)
- **71 conditions with ratio > 10** reveal conditions where standard mortality statistics capture < 10% of the true burden
- **No pre-registered hypotheses supported** after Holm-Bonferroni correction, though H3 (mental health) showed marginal significance (p_holm = 0.07) with consistent direction

## License

This repository contains material under three licences:

- **Code** (`scripts/` and all other source files): [MIT License](LICENSE).
- **Derived data** (`data/`, `results/`): [CC BY 4.0](LICENSE-DATA).
- **Figures** (`figures/`): [CC BY-NC-ND 4.0](LICENSE-FIGURES). Versions of some of these figures appear in the article published in *Discover Public Health*, which is available under CC BY-NC-ND 4.0.

These terms apply from release v1.1.1. Earlier releases (v1.0.0, v1.1.0) were distributed under the terms stated at the time.

## Citation

Farquhar, H. (2026). Underlying cause statistics capture less than a third of recorded mortality burden across all ICD-10 conditions in Australia. *Discover Public Health*, 23(1), 1609. https://doi.org/10.1186/s12982-026-02909-8

Code and data: https://doi.org/10.5281/zenodo.20868770 (all versions).
