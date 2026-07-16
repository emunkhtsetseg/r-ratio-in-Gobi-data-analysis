---
Input: "[[Effort/PM_NIES_2025/data/df_processed.csv]]"
Script: "[[Effort/PM_NIES_2025/code/02_main_figures/fig05.R]]"
Output:
  - "[[fig05.png]]"
Status: done
Note: x PAPER. Raw data used
aliases: []
sticker: ""
---
## Script

[[fig05]]

## What it produces

Scatter plots of PM2.5 vs PM10, colored/sized by visibility (VIS) and wind
speed (WS), classified into a custom dust category (`VISfactor`):
anthropogenic PM (low visibility, low WS), other PM (high visibility),
dusty/mixed PM, and dust PM (low visibility, high WS ≥ 6).

Uses its own custom `Season` grouping (NOV-FEB / MAR-JUN / JUL-OCT) — not
the standard Winter/Spring/Summer/Autumn used elsewhere in the project.
This is intentional; see [[01_load_clean]] for why this script doesn't
source the shared loader.


