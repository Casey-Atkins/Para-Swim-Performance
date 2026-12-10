

# Table 1. Characteristics by competition class
# Table 2. Technique by competition class
# gt where available, otherwise flextable; both write Word
# Borg DN & Atkins C
# November 2026


# Packages
library(tidyverse)

HAS_GT <- requireNamespace('gt', quietly = TRUE)

if (HAS_GT) {
  library(gt)
} else {
  suppressPackageStartupMessages({
    library(flextable)
    library(officer)
  })
}

# Shared helpers: load_races(), collapse_heats(), CLASSES, IMPAIRMENTS, OUT
source('0_setup.R')


# Settings
TECH_LAB <- c(block = 'Start position',
              stance = 'Start stance',
              hands_on_block = 'Hands on block',
              body_position = 'Body position',
              pull = 'Pull pattern',
              kick = 'Kick pattern',
              turn = 'Turn type',
              finish = 'Finish type')

miss_lab <- c(UA = 'Not determinable (UA)',
              NF = 'No footage (NF)',
              NR = 'Not required (NR)',
              Blank = 'Blank')


# Load data
dat <- load_races() %>%
  collapse_heats() %>%
  mutate(comp_class = factor(comp_class, levels = CLASSES))

cols <- c(CLASSES, 'Overall')

cat('records:', nrow(dat), ' athletes:', n_distinct(dat$athlete), '\n')


#### Table helpers
# One value per competition class, plus an overall column
by_col <- function(f) {
  f <- rlang::as_function(f)
  map_chr(cols, function(cl) f(if (cl == 'Overall') dat else filter(dat, comp_class == cl))) %>%
    set_names(cols)
}

n_pct <- function(x, lev, tot) {
  k <- sum(x == lev, na.rm = TRUE)
  if (tot == 0) '0' else sprintf('%d (%.0f)', k, 100 * k / tot)
}

row_of <- function(section, label, vals) {
  tibble(section = section, label = label, !!!as.list(vals))
}

# Rows for one categorical variable; levels that never occur are dropped
cat_rows <- function(section, var, levels, labels = levels, recode_fun = identity) {
  map2(levels, labels, function(lev, lab) {
    vals <- by_col(function(g) n_pct(recode_fun(replace_na(as.character(g[[var]]), 'Blank')),
                                     lev, nrow(g)))
    if (all(vals %in% c('0', '0 (0)'))) NULL else row_of(section, lab, vals)
  }) %>%
    compact()
}


#### Table 1
t1 <- bind_rows(
  row_of(' ', 'Athletes', by_col(~ as.character(n_distinct(.x$athlete)))),
  row_of(' ', 'Records', by_col(~ as.character(nrow(.x)))),
  row_of('MPS points', 'Mean (SD)',
         by_col(~ sprintf('%.0f (%.0f)', mean(.x$point_score), sd(.x$point_score)))),
  row_of('MPS points', 'Median [IQR]',
         by_col(~ sprintf('%.0f [%.0f, %.0f]', median(.x$point_score),
                          quantile(.x$point_score, .25), quantile(.x$point_score, .75)))),
  cat_rows('Sex', 'gender', c('M', 'W'), c('Men', 'Women')),
  cat_rows('Impairment type', 'impairment', IMPAIRMENTS),
  cat_rows('Competition', 'event',
           c('2019 WC', '2021 Paralympics', '2022 WC', '2023 WC', '2024 Paralympics')),
  cat_rows('Round', 'race_round',
           c('Final', 'Heat', 'Blank'),
           c('Final', 'Heat', 'Not recorded'),
           recode_fun = function(x) recode(x, final = 'Final', H1 = 'Heat',
                                           H2 = 'Heat', H3 = 'Heat')))

write_csv(t1, file.path(OUT, 'table1_characteristics.csv'))


#### Table 2
# Observed levels first, ordered by frequency, then the missing-data codes
rows2 <- list(row_of(' ', 'Records', by_col(~ as.character(nrow(.x)))))

# intersect, not names(TECH_LAB): stance and hands_on_block are only in the
# fuller extract, and the table simply omits them when the data lacks them
tech_vars_present <- intersect(names(TECH_LAB), names(dat))

if (!all(names(TECH_LAB) %in% tech_vars_present)) {
  message('not in this extract, omitted from Table 2: ',
          paste(setdiff(names(TECH_LAB), tech_vars_present), collapse = ', '))
}

for (v in tech_vars_present) {
  x <- replace_na(as.character(dat[[v]]), 'Blank')
  real <- names(sort(table(x[!x %in% names(miss_lab)]), decreasing = TRUE))
  miss <- intersect(names(miss_lab), unique(x))
  rows2 <- c(rows2, cat_rows(TECH_LAB[[v]], v, c(real, miss), c(real, unname(miss_lab[miss]))))
}

t2 <- bind_rows(rows2)

write_csv(t2, file.path(OUT, 'table2_techniques.csv'))


#### Titles and footnotes
title1 <- 'Table 1. Characteristics of the analysed swims by competition class'
title2 <- 'Table 2. Technique by competition class'

note1 <- paste0('Values are n (%) of records within each competition class unless stated. ',
                'Class is the class the athlete competed in (comp_class). One record per athlete per ',
                'class per competition; where an athlete swam both a heat and a final in the same class ',
                'the final is retained. Heats and finals swum in different classes are separate records. ',
                'MPS points: World Para Swimming multi-class point score. Athletes may appear ',
                'in more than one class, so class columns sum to more than the overall athlete count.')

note2 <- paste0('Values are n (%) of records within each competition class. ',
                'Blank start stance after a seated start is shown as Seated start, and blank ',
                'hands on block after a floating start as None (floating): in both cases the ',
                'blank is structural rather than missing. ',
                'UA: technique not determinable from footage; NF: no footage; ',
                'NR: not required (50 m event, no turn contested).')


#### Save
if (HAS_GT) {

  style_gt <- function(tbl, title, note) {
    tbl %>%
      gt(groupname_col = 'section', rowname_col = 'label') %>%
      tab_header(title = title) %>%
      tab_spanner(label = 'Competition class', columns = all_of(CLASSES)) %>%
      tab_stubhead(label = '') %>%
      tab_style(cell_text(weight = 'bold'), locations = cells_row_groups()) %>%
      tab_style(cell_text(weight = 'bold'), locations = cells_column_labels()) %>%
      tab_style(cell_text(weight = 'bold'), locations = cells_body(columns = 'Overall')) %>%
      tab_source_note(md(note)) %>%
      tab_options(table.font.size = px(9), data_row.padding = px(2),
                  table.font.names = 'Calibri')
  }

  gtsave(style_gt(t1, title1, note1), file.path(OUT, 'table1_characteristics.docx'))
  gtsave(style_gt(t2, title2, note2), file.path(OUT, 'table2_techniques.docx'))

  cat('tables written with gt\n')

} else {

  message('gt not available (it needs V8); using flextable')

  style_ft <- function(tbl, title, note) {
    tbl %>%
      as_grouped_data(groups = 'section') %>%
      as_flextable(hide_grouplabel = TRUE) %>%
      set_caption(title) %>%
      add_footer_lines(note) %>%
      bold(j = 'Overall', part = 'body') %>%
      bold(part = 'header') %>%
      fontsize(size = 8, part = 'all') %>%
      font(fontname = 'Calibri', part = 'all') %>%
      autofit()
  }

  save_as_docx(style_ft(t1, title1, note1),
               path = file.path(OUT, 'table1_characteristics.docx'),
               pr_section = prop_section(page_size(orient = 'landscape')))

  save_as_docx(style_ft(t2, title2, note2),
               path = file.path(OUT, 'table2_techniques.docx'),
               pr_section = prop_section(page_size(orient = 'landscape')))

  cat('tables written with flextable\n')
}


#### End
