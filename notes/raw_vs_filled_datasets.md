---
Input: "[[Effort/PM_NIES_2025/data/df_processed_filled.csv]]"
Script: "[[Effort/PM_NIES_2025/code/04_supplementary/suppl_fig_raw_vs_filled_datasets.R]]"
Output:
  - "[[suppl_fig_validation_raw_vs_filled.png]]"
  - "[[suppl_fig_seasonal_validation_raw_vs_filled.png]]"
Status: done
Note: Supplementary of 2.2 and 3.4
aliases: []
sticker: ""
---
## Script

[[suppl_fig05_gapfill_validation]]

## What it produces

Two figures: raw hourly observation counts by season/year/station (data
availability check), and seasonal raw-vs-gap-filled validation scatter
plots (Winter/Spring, colored by season, with the MIN_OBS filtering logic
applied). This is the script we built together to investigate why the DZ
spring r-ratio correlation was unstable — see [[fig06_correlation_matrix]].

## Manuscript entry

> [[PMs_NIES_2025]] embeds "Figure 2. Data gap filling" and "Figure 2b.
> Data gap filling" in the Supplements section (`outputs/figure_2b.png`,
> `outputs/figure_2c.png`). 


