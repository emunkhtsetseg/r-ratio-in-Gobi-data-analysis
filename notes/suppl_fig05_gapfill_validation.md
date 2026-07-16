---
Input: "[[Effort/PM_NIES_2025/data/df_processed_filled.csv]]"
Script: "[[Effort/PM_NIES_2025/code/04_supplementary/suppl_fig05_gapfill_validation.R]]"
Output:
  - "[[Effort/PM_NIES_2025/output/figures/suppl_fig05b_seasonal_validation.png]]"
  - "[[suppl_fig05a_raw_data_availability.png]]"
Status: done
Note: Supplementary of 3.4.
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

### Output

## Related

- [[fig06_correlation_matrix]] — the analysis whose instability this
  validation work was investigating.
- [[01_load_clean]] — shared data loader this script sources.
