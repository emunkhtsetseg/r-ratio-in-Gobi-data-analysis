---
Input:
  - "[[Effort/PM_NIES_2025/data/df_processed_filled.csv]]"
  - "[[df_processed.csv]]"
Script: "[[Effort/PM_NIES_2025/code/02_main_figures/fig06_correlation_matrix.R]]"
Output:
  - "[[fig06_corrmatrix_DZ.png]]"
  - "[[fig06_corrmatrix_UB.png]]"
Status: done
Note: 3.5 Results. Figma used
aliases: []
sticker: ""
---
## Script

[[fig06_correlation_matrix]]

## What it produces

Pearson correlation matrices (UB and DZ separately) between winter/spring
PM2.5 and the spring/summer r-ratio, plus the matching scatter plot grid.
Built from `df_seasonal` → `df_corr` → `corrplot()`. This is the script we
debugged at length earlier (the Season_Year December-boundary fix, the
UB/DZ station-swap issue, the data-availability/MIN_OBS filtering).


sig.level is: 0.001, 0.01, and 0.05
p-value: 99.9, 99, 95