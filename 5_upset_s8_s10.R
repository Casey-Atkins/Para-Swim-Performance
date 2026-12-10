

# Figure 5. Technique combinations and placings, S8-S10 (turn excluded)
# One panel per impairment group, stacked over a single shared matrix, so a
# column is the same technique combination in every panel
# Borg DN & Atkins C
# November 2026


# Packages
library(tidyverse)

# Shared helpers and the figure builder
source('0_setup.R')
source('upset_build.R')


#### Figure
upset_by_impairment(
  band_classes = paste0('S', 8:10),
  title = NULL,
  outfile = 'figure5_upset_S8-S10.png',
  min_size = 1,
  width = 10, height = 10, height_ratio = 1.5,
  pt_size = 2.2, seg_lw = 0.7, nk_size = 2.4, gold_size = 2.3,
  ms_axis_y = 8, ms_text = 8, cnt_axis = 8,
  label_gap = 1.5, y_lab_gap = 0.95,
  n_angle = 0)

#### End
