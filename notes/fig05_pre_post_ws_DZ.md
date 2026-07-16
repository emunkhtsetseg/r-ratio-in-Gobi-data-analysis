---
Input: "[[Effort/PM_NIES_2025/data/df_processed.csv]]"
Script: "[[fig05_pre_post_ws_DZ.R]]"
Output:
  - "[[fig05_pre_post_ws_DZ.png]]"
  - "[[fig05_tbl_post_ws_DZ.png]]"
  - "[[fig05_pre_post_ws_DZ_figma.png]]"
Status: done
Note: 3.4b Results. Figma used
aliases: []
sticker: ""
---
## Script

[[fig05_pre_post_ws_DZ]]

## What it produces

r-ratio (%) vs wind speed boxplots at DZ, comparing pre/post-2014 periods
(per the `subtitle = "Change with wind speed for post-2014 (II) at DZ"`).
Three saved versions of the same plot (`_v1`, `_v2_labeled`, `_FINAL`) —
use `_FINAL`. Also produces the `table_b_DZ_post2014` SVG.

This is the script from our earlier conversation about adding statistical
significance markers and wind-speed binning to the r-ratio boxplot.


