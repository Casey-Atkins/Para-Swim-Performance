

# Figure 6. Association between technique variables, bias-corrected Cramer's V
# One swim per athlete: the athlete's highest MPS points across all their
# swims, so no athlete contributes more than one row and repeated swims cannot
# inflate the associations
# Borg DN & Atkins C
# November 2026


# Packages
library(tidyverse)

# Shared helpers: load_races(), collapse_heats(), TECH_VARS, BANDS, OUT
source('0_setup.R')


# Settings
ASSOC_VARS <- c(block = 'Start position',
                body_position = 'Body position',
                pull = 'Pull pattern',
                kick = 'Kick pattern',
                finish = 'Finish type',
                impairment = 'Impairment type')


# Load data
dat <- load_races() %>% collapse_heats()

cat('results:', nrow(dat), ' athletes:', n_distinct(dat$athlete), '\n')


#### Association sample
# UA and NF set to missing and handled pairwise; best swim per athlete, ties
# broken by the more completely coded swim
tech <- dat %>%
  mutate(across(all_of(TECH_VARS), ~ na_if(na_if(.x, 'UA'), 'NF')),
         impairment = as.character(impairment)) %>%
  mutate(n_coded = rowSums(!is.na(across(all_of(TECH_VARS))))) %>%
  arrange(athlete, desc(point_score), desc(n_coded)) %>%
  distinct(athlete, .keep_all = TRUE)

stopifnot(!anyDuplicated(tech$athlete))

cat('association sample:', nrow(tech), 'swims from',
    n_distinct(tech$athlete), 'athletes, best swim per athlete\n')


#### Cramer's V
# Bergsma (2013) bias-corrected V; pairwise-complete cases
cramers_v <- function(x, y) {

  ok <- !is.na(x) & !is.na(y)
  tb <- table(x[ok], y[ok])
  tb <- tb[rowSums(tb) > 0, colSums(tb) > 0, drop = FALSE]

  if (nrow(tb) < 2 || ncol(tb) < 2) return(NA_real_)

  n <- sum(tb); r <- nrow(tb); k <- ncol(tb)
  chi2 <- suppressWarnings(chisq.test(tb, correct = FALSE)$statistic)
  phi2 <- max(0, chi2 / n - (r - 1) * (k - 1) / (n - 1))
  rc <- r - (r - 1)^2 / (n - 1)
  kc <- k - (k - 1)^2 / (n - 1)
  den <- min(rc, kc) - 1

  if (den <= 0) NA_real_ else unname(sqrt(phi2 / den))
}

vn <- names(ASSOC_VARS)

pairwise_v <- function(df) {
  expand_grid(a = vn, b = vn) %>%
    mutate(ia = match(a, vn), ib = match(b, vn)) %>%
    filter(ib < ia) %>%
    mutate(V = map2_dbl(a, b, ~ cramers_v(df[[.x]], df[[.y]])))
}


#### Figure
heat_plot <- function(cv) {

  cv %>%
    mutate(a = factor(ASSOC_VARS[a], levels = rev(ASSOC_VARS)),
           b = factor(ASSOC_VARS[b], levels = ASSOC_VARS),
           lab = if_else(is.na(V), '–', sprintf('%.2f', V))) %>%
    ggplot(aes(b, a, fill = V))+
    geom_tile(colour = 'white', linewidth = 0.8)+
    geom_text(aes(label = lab, colour = !is.na(V) & V > 0.55), size = 2.4)+
    scale_fill_gradientn(colours = c('#FFFFFF', '#56B4E9', '#0072B2', '#08306B'),
                         limits = c(0, 1), na.value = '#E6E6E6',
                         name = "Cramér's V\n(bias-corrected)")+
    scale_colour_manual(values = c(`TRUE` = 'white', `FALSE` = 'grey15'), guide = 'none')+
    coord_equal()+
    labs(x = NULL, y = NULL)+
    theme_minimal(base_size = 9)+
    theme(panel.grid = element_blank(),
          axis.text.x = element_text(angle = 40, hjust = 1),
          legend.title = element_text(size = 8))
}

cv_all <- pairwise_v(tech)
write_csv(cv_all, file.path(OUT, 'technique_cramersV_long.csv'))

p_heat <- heat_plot(cv_all)


#### Figure by class block
# band comes from comp_class, so each athlete falls in the band of their
# retained swim; variables that do not vary within a block give an undefined V
cv_band <- imap_dfr(set_names(BANDS, c('a)', 'b)', 'c)')), function(bd, letter) {
  df <- filter(tech, band == bd)
  ttl <- sprintf('%s  %s  (%d athletes)', letter, str_replace(bd, '-', '–'),
                 n_distinct(df$athlete))
  pairwise_v(df) %>% mutate(panel = ttl)
})

write_csv(cv_band, file.path(OUT, 'technique_cramersV_by_band.csv'))

p_band <- heat_plot(cv_band)+
  facet_wrap(~ panel, nrow = 1)+
  theme(strip.text = element_text(hjust = 0, face = 'bold', size = 10))


# Save
ggsave(file.path(OUT, 'figure6_heat_map.png'), p_heat,
       width = 7.2, height = 6.0, dpi = 600)

ggsave(file.path(OUT, 'figure6_heat_map.pdf'), p_heat,
       width = 7.2, height = 6.0, device = cairo_pdf)

ggsave(file.path(OUT, 'figure6_heat_map_by_band.png'), p_band,
       width = 12, height = 4, dpi = 600)

ggsave(file.path(OUT, 'figure6_heat_map_by_band.pdf'), p_band,
       width = 12, height = 4, device = cairo_pdf)

cat('figure 6 written\n')


#### End
