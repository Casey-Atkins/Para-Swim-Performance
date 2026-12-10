

# Tables 3-5. Regression coefficients, one table per model from 8_models.R
# Table 3 = S1-S4, Table 4 = S5-S7, Table 5 = S8-S10
# Robust estimates with 95% and 90% Wald intervals
# Table 6. Variance explained by each model component, all three models
# Needs 8_models.R to have been run
# Borg DN & Atkins C
# November 2026


# Packages
library(tidyverse)
library(flextable)
library(officer)

# Shared helpers: BANDS, OUT
source('0_setup.R')


# Table labels
var_labels <- c('(Intercept)' = '(Intercept)',
                impairment = 'Impairment type',
                comp_class = 'Competing sport class',
                gender = 'Sex',
                event = 'Competition',
                profile = 'Race profile')

component_labels <- c(profile = 'Race profile',
                      impairment = 'Impairment type',
                      comp_class = 'Competing sport class',
                      gender = 'Sex',
                      event = 'Competition',
                      'shared (fixed effects)' = 'Shared (fixed effects)',
                      athlete = 'Athlete (random intercept)',
                      residual = 'Residual')

table_no <- set_names(3:5, BANDS)

note <- paste0(
  'MPS points regressed on impairment type, competing sport class, sex, competition and ',
  'race profile (start type | body position_pull_kick | finish type), with a random ',
  'intercept for athlete, in a linear mixed model fitted by restricted maximum likelihood ',
  '(lme4::lmer). Estimates are MPS points relative to the reference level of that ',
  'variable: the most common race profile, limb deficiency, the lowest class in the ',
  'block, [men], and [the 2019 World Championships]. Intervals are 95% and 90% Wald ',
  'confidence intervals and p-values are Wald z-tests, both from the model-based ',
  'covariance matrix of the fixed effects. Swims with technique coded UA, NF or Not ',
  'coded, race profiles with fewer than 5 swims, and impairment categories with fewer ',
  'than 5 swims were excluded.'

  var_note <- paste0(
    'Percentage of total model variance attributed to each component of the linear mixed ',
    'model (lme4::lmer, fitted by restricted maximum likelihood), where total variance is ',
    'the variance of the fixed-effect linear predictor plus the athlete and residual ',
    'variances. Race profile, impairment type, competing sport class, sex and competition ',
    'show semipartial R\u00b2 (partR2): the unique variance explained by each term, as the ',
    'reduction in the variance of the linear predictor when that term is removed and the ',
    'model refitted. Shared (fixed effects) is the variance the fixed effects explain ',
    'jointly but that cannot be attributed to any single term (the model marginal R\u00b2 ',
    'minus the sum of the semipartial R\u00b2). Athlete is the estimated random-intercept ',
    'variance and residual is the within-athlete variance. Columns sum to 100%.')


# Load model outputs
coefs <-
  tibble(band = BANDS) %>%
  mutate(file = file.path(OUT, paste0('model_', str_replace(band, '-', '_'), '_coefficients.csv')),
         data = map(file, ~ read_csv(.x, show_col_types = F))) %>%
  dplyr::select(-file) %>%
  unnest(data)

varshare <-
  tibble(band = BANDS) %>%
  mutate(file = file.path(OUT, paste0('model_', str_replace(band, '-', '_'), '_variance.csv')),
         data = map(file, ~ read_csv(.x, show_col_types = F))) %>%
  dplyr::select(-file, -band) %>%
  unnest(data)

fitstats <- read_csv(file.path(OUT, 'model_fit_stats.csv'), show_col_types = F)


#### Tables 3-5
build_table <- function(band_name) {

  stats <- fitstats %>% filter(band == band_name)

  # Formatted table; underscores in levels are replaced so Word can wrap them
  tbl <-
    coefs %>%
    filter(band == band_name) %>%
    mutate(variable = factor(var_labels[variable], levels = var_labels)) %>%
    arrange(variable) %>%
    transmute(Variable = as.character(variable),
              Level = str_replace_all(level, '_', ' '),
              Estimate = sprintf('%.1f', est),
              `95% CI` = sprintf('%.0f to %.0f', lo, hi),
              `90% CI` = sprintf('%.0f to %.0f', lo90, hi90),
              p = if_else(p < 0.001, '<0.001', sprintf('%.3f', p)))

  title <- sprintf('Table %d. Regression coefficients, %s (%d results, %d athletes)',
                   table_no[[band_name]], band_name, stats$results, stats$athletes)

  stem <- file.path(OUT, sprintf('table%d_coefficients_%s',
                                 table_no[[band_name]], str_replace(band_name, '-', '_')))

  # Save csv
  write_csv(tbl, paste0(stem, '.csv'))

  # Save Word table
  tbl %>%
    as_grouped_data(groups = 'Variable') %>%
    as_flextable(hide_grouplabel = TRUE) %>%
    set_caption(title) %>%
    add_footer_lines(note) %>%
    bold(part = 'header') %>%
    bold(i = ~ !is.na(Variable)) %>%
    align(j = c('Estimate', '95% CI', '90% CI', 'p'), align = 'right', part = 'all') %>%
    fontsize(size = 8, part = 'all') %>%
    font(fontname = 'Calibri', part = 'all') %>%
    autofit() %>%
    save_as_docx(path = paste0(stem, '.docx'),
                 pr_section = prop_section(page_size(orient = 'landscape')))

  tbl
}

tables <- map(BANDS, build_table)
tables


#### Table 6
# Share of model variance by component, one column per class block
var_tbl <-
  varshare %>%
  filter(source %in% names(component_labels)) %>%
  mutate(Component = factor(component_labels[source], levels = component_labels),
         share = sprintf('%.1f', pct)) %>%
  dplyr::select(Component, band, share) %>%
  pivot_wider(names_from = band, values_from = share) %>%
  arrange(Component) %>%
  mutate(Component = as.character(Component))

var_title <- 'Table 6. Variance explained by each model component (% of model variance)'
var_stem <- file.path(OUT, 'table6_variance_explained')

# Save csv
write_csv(var_tbl, paste0(var_stem, '.csv'))

# Save Word table
var_tbl %>%
  flextable() %>%
  set_caption(var_title) %>%
  add_footer_lines(var_note) %>%
  bold(part = 'header') %>%
  hline(i = 5, border = fp_border(color = 'grey50')) %>%   # fixed effects above, random below
  align(j = BANDS, align = 'right', part = 'all') %>%
  fontsize(size = 8, part = 'all') %>%
  font(fontname = 'Calibri', part = 'all') %>%
  autofit() %>%
  save_as_docx(path = paste0(var_stem, '.docx'))

var_tbl


#### End
