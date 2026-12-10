

# Figure 3. Technique combinations and placings, S1-S4 (turn excluded)
# One panel per impairment group, stacked over a single shared matrix, so a
# column is the same technique combination in every panel.
# Combinations swum once are omitted for legibility
# Borg DN & Atkins C
# November 2026


# Packages
library(tidyverse)

# Shared helpers and the figure builder
source('0_setup.R')
source('upset_build.R')


#### Figure
upset_by_impairment(
  band_classes = paste0('S', 1:4),
  title = NULL,
  outfile = 'figure3_upset_S1-S4.png',
  min_size = 2,
  width = 10, height = 10, height_ratio = 3.3,
  pt_size = 2.2, seg_lw = 0.7, nk_size = 2.4, gold_size = 2.3,
  ms_axis_y = 8, ms_text = 8, cnt_axis = 8,
  label_gap = 1.5, y_lab_gap = 0.95)

#### Supp figure with all swims
upset_by_impairment(
  band_classes = paste0('S', 1:4),
  title = NULL,
  outfile = 'Supplement_upset_S1-S4.png',
  min_size = 1,
  width = 10, height = 10, height_ratio = 3.3,
  pt_size = 2.2, seg_lw = 0.7, nk_size = 2.4, gold_size = 2.3,
  ms_axis_y = 8, ms_text = 8, cnt_axis = 8,
  label_gap = 1.5, y_lab_gap = 0.95,
  n_angle = 90)


#### End

