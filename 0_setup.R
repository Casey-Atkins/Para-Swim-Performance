

# Para swimming technique analysis
# Shared set up: paths, constants and data helpers
# Sourced by 1-9
# Borg DN
# November 2026


# Packages
library(tidyverse)
library(janitor)

# Conflicts
# The helper functions below are sourced into whatever session is already
# running, so they cannot assume dplyr won the masking. MASS::select(obj) in
# particular takes one argument and turns select(-.pref) into
# "unused argument (-.pref)"; stats::lag on a vector is worse, it fails quietly.
# Every dplyr verb inside a helper is therefore written dplyr::verb. Analysis
# code below and in 1-9 is left unqualified for readability


# Paths
# DATA is a file path, not the data. load_races() reads it.
#
# data_20261106_with_stance.csv is data_20261106.csv with stance and
# hands_on_block joined back on from DATA_6_11_26_with_IDs.csv, keyed on
# event + lane + comp_class + time_sec (unique, 984 of 984 matched). It carries
# athlete ID, not athlete name, so it is de-identified like the original.
# Re-export data_20261106.csv with those two columns and this points straight
# back at it; the two are otherwise identical
DATA <- 'data/data_20261106.csv'   # de-identified extract, 6 November 2026
OUT <- 'output'

dir.create(OUT, showWarnings = FALSE, recursive = TRUE)


# Constants
CLASSES <- paste0('S', 1:10)

BANDS <- c('S1-S4', 'S5-S7', 'S8-S10')

TECH_VARS <- c('block', 'body_position', 'pull', 'kick', 'finish')   # turn excluded

# Start detail, reported in Table 2 only. Present in the fuller extract; when
# the data does not carry them the pipeline runs without them
STANCE_VARS <- c('stance', 'hands_on_block')

# Impairment categories after collapsing impairment_short, most common first.
# Single source of truth: 2_tables.R, upset_build.R and run_all.R all read this
IMPAIRMENTS <- c('Limb deficiency',
                 'Unconfirmed',
                 'Impaired muscle power',
                 'Hypertonia/Ataxia/Athetosis',
                 'Short stature',
                 'Impaired passive ROM',
                 'Leg length difference')

#PLACE_COLS <- c('1st' = '#fde725',
#                '2nd-3rd' = '#4ac16d',
#                '4th-8th' = '#277f8e',
#                '9th+' = '#46327e')

PLACE_COLS <- c('1st' = '#e8d91f',
                '2nd-3rd' = '#3fb27f',
                '4th-8th' = '#2a788e',
                '9th+' = '#2a1858')

# Class block of a competition class
band_of <- function(comp_class) {
  dplyr::case_when(comp_class %in% paste0('S', 1:4) ~ 'S1-S4',
                   comp_class %in% paste0('S', 5:7) ~ 'S5-S7',
                   comp_class %in% paste0('S', 8:10) ~ 'S8-S10')
}


# Clean the start detail
# Returns dat untouched when the extract does not carry these two columns, so
# the pipeline runs either way. Two separate problems are fixed here:
#   1. one stance level is spelt three ways in the source data
#   2. blanks that are structural rather than missing. A seated start has no
#      stance to record, and a floating start has no hands on the block. Every
#      Block Sitting and Side Sitting row has a blank stance, and every
#      Floating row a blank hands_on_block, so neither is treated as missing
recode_stance <- function(dat) {

  if (!all(STANCE_VARS %in% names(dat))) return(dat)

  dat %>%
    dplyr::mutate(
      stance = dplyr::recode(stance,
                             'Holding Bloack' = 'Holding Block',
                             'Holding block' = 'Holding Block'),
      stance = dplyr::if_else(is.na(stance) &
                                block %in% c('Block Sitting', 'Side Sitting'),
                              'Seated start', stance),
      hands_on_block = dplyr::if_else(is.na(hands_on_block) &
                                        !is.na(stance) & stance == 'Floating',
                                      'None (floating)', hands_on_block))
}


# Load data
# All swims, recoded; one row per swim. The de-identified extract carries the
# athlete identifier as 'athlete ID', which clean_names() makes athlete_id;
# renamed to athlete, the name every script downstream uses
load_races <- function() {

  readr::read_csv(DATA, show_col_types = FALSE,
                  locale = readr::locale(encoding = 'UTF-8')) %>%
    janitor::clean_names() %>%
    dplyr::rename(athlete = athlete_id) %>%
    dplyr::filter(comp_class %in% CLASSES) %>%   # class competed in, own class left intact
    dplyr::mutate(
      impairment = forcats::fct_collapse(factor(impairment_short),
                                'Limb deficiency' = 'Limb Deficiency',
                                'Unconfirmed' = c('Unconfirmed',
                                                  'Impaired ROM + Limb Deficiency',
                                                  'Limb deficiency & IMP',
                                                  'HAA + IMP'),
                                'Short stature' = 'Short Stature',
                                'Hypertonia/Ataxia/Athetosis' = 'HAA',
                                'Impaired muscle power' = 'IMP',
                                'Impaired passive ROM' = 'Impaired ROM',
                                'Leg length difference' = 'Leg Length Diff'),
      impairment = forcats::fct_relevel(impairment, IMPAIRMENTS),
      swim_combination = paste(body_position, pull, kick, sep = '_'),
      band = band_of(comp_class)) %>%
    recode_stance()
}


# Collapse heats
# One result per athlete per event per competition class; heats replaced by
# finals, different distances kept (a time ratio > 1.3 separates them).
# comp_class is in the grouping so an S2 who races up in an S3 heat and also
# swims the S2 final is not dropped
collapse_heats <- function(races) {

  races %>%
    dplyr::arrange(athlete, event, comp_class, time_sec) %>%
    dplyr::group_by(athlete, event, comp_class) %>%
    dplyr::mutate(dist_grp = cumsum(time_sec /
                                      dplyr::lag(time_sec,
                                                 default = dplyr::first(time_sec)) > 1.3)) %>%
    dplyr::ungroup() %>%
    dplyr::mutate(.pref = as.integer(race_round == 'final')) %>%
    dplyr::arrange(dplyr::desc(.pref)) %>%
    dplyr::distinct(athlete, event, comp_class, dist_grp, .keep_all = TRUE) %>%
    dplyr::select(-.pref)
}


# Flag unusable swims
# UA = technique not determinable from footage, NF = race not filmed
flag_missing <- function(dat) {

  dat %>%
    dplyr::mutate(ua_row = dplyr::if_any(dplyr::all_of(TECH_VARS), ~ .x %in% 'UA'),
                  nf_row = dplyr::if_any(dplyr::all_of(TECH_VARS), ~ .x %in% 'NF'))
}


# Placing group
place_group <- function(final_placing) {

  factor(dplyr::case_when(final_placing == 1 ~ '1st',
                          final_placing %in% 2:3 ~ '2nd-3rd',
                          final_placing %in% 4:8 ~ '4th-8th',
                          final_placing > 8 ~ '9th+'),
         levels = names(PLACE_COLS))
}


#### End
