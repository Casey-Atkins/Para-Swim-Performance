
# Para swimming technique analysis - Missing data audit with naniar
# Missing data
# Shared set up (paths, constants, load_races) comes from 0_setup.R
# Run from the project folder, after 0_setup.R is in place
# Casey Atkins
# November 2026
# Missing technique data
# Q1. What % of block, body_position, pull, kick, turn and finish is missing?
# Q2. Is it systematic, e.g. because the camera follows the leaders and
#     swimmers further back are out of frame?
# Shared set up (data path, load_races) comes from 0_setup.R

library(tidyverse)
source('0_setup.R')

MISS_OUT <- file.path(OUT, 'missing')
dir.create(MISS_OUT, showWarnings = FALSE, recursive = TRUE)

VARS <- c('block', 'body_position', 'pull', 'kick', 'turn', 'finish')
MISSING_CODES <- c('UA', 'NF', 'Not coded')    # unavailable, not filmed, not coded
# Not applicable: DNS/DSQ (no swim to code) and NR (not required, e.g. turn in a
# 50 m race). These are not missing, and are left out of the % denominator
NOT_APPLICABLE <- c('DNS', 'DSQ', 'NR')

d <- load_races() %>% mutate(swim = row_number())

if (!all(VARS %in% names(d)))
  stop('missing columns: ', paste(setdiff(VARS, names(d)), collapse = ', '))


#### Look at what is actually in each column first
# Anything that is not a real technique level shows up here, including any code
# used for "not applicable" (e.g. turn on a race with no turn)
walk(VARS, function(v) {
  cat('\n', v, '\n')
  print(count(d, value = .data[[v]], sort = TRUE), n = 20)
})


#### Q1. How much is missing
# Missing = a UA, NF or "Not coded" code, or a blank. DNS, DSQ and NR are
# reported separately and excluded from the denominator: a variable that was not
# required (or never swum) cannot be missing
long <-
  d %>%
  select(swim, all_of(VARS)) %>%
  pivot_longer(all_of(VARS), names_to = 'variable', values_to = 'value') %>%
  mutate(variable = factor(variable, levels = VARS),
         status = case_when(is.na(value) ~ 'Blank',
                            value %in% MISSING_CODES ~ value,
                            value %in% NOT_APPLICABLE ~ value,
                            TRUE ~ 'Observed'),
         applicable = !status %in% NOT_APPLICABLE,
         is_missing = status %in% c(MISSING_CODES, 'Blank'))

miss_summary <-
  long %>%
  group_by(variable) %>%
  summarise(n_swims = n(),
            n_not_applicable = sum(!applicable),
            n_applicable = sum(applicable),
            n_missing = sum(is_missing),
            pct_missing = round(100 * n_missing / n_applicable, 1),   # of applicable swims
            .groups = 'drop')

# Which code is behind the gaps
miss_codes <-
  long %>%
  filter(status != 'Observed') %>%
  count(variable, status, name = 'n') %>%
  mutate(pct_of_swims = round(100 * n / nrow(d), 1))

# How many of the six are missing on the same swim. Mostly 0 or 6 points to a
# whole video being unavailable; a mix of 1 to 5 points to parts of a swim not
# being visible
miss_per_swim <-
  long %>%
  group_by(swim) %>%
  summarise(n_vars_missing = sum(is_missing), .groups = 'drop') %>%
  count(n_vars_missing, name = 'n_swims') %>%
  mutate(pct = round(100 * n_swims / sum(n_swims), 1))

print(miss_summary)
print(miss_codes, n = Inf)
print(miss_per_swim)

write_csv(miss_summary, file.path(MISS_OUT, 'missing_summary.csv'))
write_csv(miss_codes, file.path(MISS_OUT, 'missing_codes.csv'))


#### Q2. Is it systematic?
# If a camera follows the leaders, gaps should grow for swimmers further back
# (worse placing) and may differ by round and competition (different
# camera set ups). Each is checked below. Only swims where the variable applies
# are used, so NR (e.g. turn in a 50 m race) does not dilute the percentages.
d <-
  d %>%
  mutate(placing = suppressWarnings(as.numeric(final_placing)),
         place_group = case_when(placing == 1 ~ '1st',
                                 placing %in% 2:3 ~ '2nd-3rd',
                                 placing %in% 4:8 ~ '4th-8th',
                                 placing > 8 ~ '9th+',
                                 TRUE ~ 'No placing'),
         round = case_when(race_round == 'final' ~ 'Final',
                           race_round %in% c('H1', 'H2', 'H3') ~ 'Heat',
                           TRUE ~ 'Not recorded'))

FACTORS <- c(place_group = 'Final placing', round = 'Round',
             event = 'Competition', band = 'Class block')
FACTORS <- FACTORS[names(FACTORS) %in% names(d)]

PLACE_ORDER <- c('1st', '2nd-3rd', '4th-8th', '9th+', 'No placing')

# % missing within each level, for each variable
by_factor <-
  map_dfr(names(FACTORS), function(f) {
    d %>%
      transmute(swim, level = as.character(.data[[f]])) %>%
      mutate(level = replace_na(level, 'NA')) %>%
      inner_join(long %>% select(swim, variable, status, applicable, is_missing),
                 by = 'swim') %>%
      group_by(factor = f, level, variable) %>%
      summarise(n_applicable = sum(applicable),
                n_nr = sum(status == 'NR'),                      # not required
                pct_missing = round(100 * mean(is_missing[applicable]), 1),
                .groups = 'drop')
  })

write_csv(by_factor, file.path(MISS_OUT, 'missing_by_factor.csv'))

for (f in names(FACTORS)) {
  
  x <- by_factor %>% filter(factor == f)
  lv <- if (f == 'place_group') intersect(PLACE_ORDER, x$level)
  else str_sort(unique(x$level), numeric = TRUE)
  
  p <-
    x %>%
    mutate(level = factor(level, levels = lv)) %>%
    ggplot(aes(x = level, y = pct_missing))+
    geom_col(fill = '#2a788e', width = 0.7)+
    # NR count above the bar, only where there is one (e.g. turn in a 50 m race)
    geom_text(aes(label = if_else(n_nr > 0, paste0('NR = ', n_nr), '')),
              vjust = -0.4, size = 2.3, colour = 'grey30')+
    facet_wrap(~ variable)+
    scale_y_continuous(expand = expansion(mult = c(0, 0.15)))+
    labs(x = FACTORS[[f]], y = 'Missing (%)',
         caption = 'NR = swims coded not required, excluded from the percentage')+
    theme_bw(base_size = 9)+
    theme(panel.grid.major.x = element_blank(),
          axis.text.x = element_text(angle = 45, hjust = 1))
  
  ggsave(file.path(MISS_OUT, paste0('missing_by_', f, '.png')), p,
         dpi = 300, height = 5, width = 8)
}

# Formal check: does being missing depend on these factors? Logistic regression
# of "is missing" for each variable, with a likelihood-ratio test per factor.
# A small p-value means that factor is associated with the gaps
preds <- names(FACTORS)

tests <-
  map_dfr(VARS, function(v) {
    
    miss_v <- long %>% filter(variable == v, applicable) %>%
      select(swim, .miss = is_missing)
    
    dd <-
      d %>%
      select(swim, all_of(preds)) %>%
      inner_join(miss_v, by = 'swim') %>%      # applicable swims only
      mutate(.miss = as.integer(.miss),
             across(all_of(preds), ~ factor(replace_na(as.character(.x), 'NA'))))
    
    # too few gaps (or too few observed) to test
    if (sum(dd$.miss) < 10 || sum(dd$.miss == 0) < 10) return(NULL)
    
    keep <- preds[map_lgl(dd[preds], ~ nlevels(.x) > 1)]
    if (!length(keep)) return(NULL)
    
    tryCatch({
      m <- glm(reformulate(keep, '.miss'), data = dd, family = binomial)
      drop1(m, test = 'Chisq') %>%
        as.data.frame() %>%
        rownames_to_column('predictor') %>%
        filter(predictor != '<none>') %>%
        transmute(variable = v,
                  predictor = FACTORS[predictor],
                  n_missing = sum(dd$.miss),
                  p = `Pr(>Chi)`)
    }, error = function(e) NULL)
  })

if (nrow(tests)) {
  tests <-
    tests %>%
    as_tibble() %>%
    mutate(p_adj = p.adjust(p, method = 'holm'),
           across(c(p, p_adj), ~ signif(.x, 3))) %>%
    arrange(p)
  print(tests, n = Inf)
  write_csv(tests, file.path(MISS_OUT, 'missing_tests.csv'))
}


#### End