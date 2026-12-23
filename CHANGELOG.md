# Changelog

## v1.2.0

Corrections to labels and to one descriptive summary. No count, ratio, confidence interval or hypothesis test result changes.

- Data year corrected from 2023 to 2024 in scripts, figures, result summaries, the codebook and the `data_year` column of `confirmatory_h1_data.csv` and `confirmatory_h3_data.csv`. The source is the Australian Bureau of Statistics release "Causes of Death, Australia, 2024" (released 14 November 2025), which covers 187,268 deaths registered in 2024.
- Ratio band counts added as a script output (`17_mur_ranking_table.R`, `data/exploratory/mur_ratio_bands.csv`). Of 663 conditions, 71 (10.7%) have a ratio above 10, 314 (47.4%) a ratio from 2.0 to 10, and 278 (41.9%) a ratio below 2.0. Section 3.7 of the article gives 267 and 325 for the last two bands, which is incorrect.
- `24_age_adjustment_sensitivity.R` now reads deaths by age group from ABS Table 14.10. Earlier releases used hardcoded 2023 values, nine of which did not match that table. The values are printed for description only and do not enter the regression or the indirect adjustment, whose results are unchanged.
- Superseded figures `fig13_h4_geographic_variation.png` and `fig14_h5_mental_health_mur.png` removed. They were earlier copies of `fig13_h2_geographic_variation.png` and `fig14_h3_mental_health_mur.png`.
- Label positions in `fig6_hospital_vs_mortality.png` and `fig10b_sex_difference_scatter.png` moved slightly on regeneration. The plotted data are unchanged.

Independent reproducibility review and identification of the data-year and Section 3.7 bin-count discrepancies: Dr. Pulkit Singhal (Auggie Health Inc.).

A correction to the published article (https://doi.org/10.1186/s12982-026-02909-8) has been requested from the journal.

## v1.1.1

Licensing clarified: code MIT, derived data CC BY 4.0, figures CC BY-NC-ND 4.0.

## v1.1.0

Suicide counterfactual extended and chapter-level ratio figure added.

## v1.0.0

First public release.
