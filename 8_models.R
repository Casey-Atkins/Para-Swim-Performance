

# Figure 8. Linear mixed models of MPS, one per class block
# Panels A (S1-S4), B (S5-S7), C (S8-S10)
#
#   point_score ~ impairment + comp_class + gender + event + profile + (1 | athlete)
#
# profile = start type | body position_pull_kick | finish type, crossed into one
# factor, so each coefficient contrasts a whole technique against the most
# common one.
#
# Fitted with lme4, with semipartial (part) R2 and 90% bootstrap CIs from
#   Stoffel MA, Nakagawa S, Schielzeth H (2021) partR2: partitioning R2 in
#   generalized linear mixed models. PeerJ 9:e11414
# Borg DN & Atkins C
# November 2026


# Packages
library(tidyverse)
library(janitor)
library(lme4)
library(partR2)
library(emmeans)
library(broom.mixed)
library(patchwork)

# Shared helpers: load_races(), collapse_heats(), flag_missing(), CLASSES,
# BANDS, OUT. Sourcing these also means Figure 8 uses the same de-identified
# extract and the same collapsed impairment categories as Tables 1-2 and
# Figures 1-7, so every output reports the same seven impairment types
source('0_setup.R')

# Conflicts
# multcomp is NOT attached on purpose. It pulls in MASS, whose select() masks
# dplyr::select() and breaks prep_band with "unused arguments". emmeans
# registers its cld method against the multcomp generic, so multcomp::cld()
# works with the package merely installed. The helpers in 0_setup.R are
# namespace-qualified and survive it either way, but prep_band below is not


# Settings
min_level_n <- 5   # results needed for a technique profile to be kept
min_imp_n <- 5     # results needed for an impairment category to be kept

nboot <- 1000
ci_level <- 0.90   # 90% intervals on the semipartial R2
seed_set <- 123

fixed_terms <- c('impairment', 'comp_class', 'gender', 'event', 'profile')
FORM <- point_score ~ impairment + comp_class + gender + event + profile + (1 | athlete)

ci_probs <- c((1 - ci_level) / 2, 1 - (1 - ci_level) / 2)
term_levels <- c('Model', fixed_terms)

# Multiplicity adjustment: Tukey's honestly significant difference, which
# controls the FAMILY-WISE error rate across ALL pairwise comparisons of the
# race profiles. The probability of one or more false positives anywhere in that
# family is held at cld_alpha.
#
# One family, one method, used everywhere: the all-pairs supplementary table,
# the letters, and the vs-fastest figure all read from the SAME Tukey-adjusted
# p-values. The figure is literally a subset of the table, so the two cannot
# disagree, and nothing needs explaining about why they differ.
#
# Note the vs-fastest figure is then conservative relative to Dunnett, because
# it carries an adjustment made over k(k-1)/2 comparisons while displaying only
# k-1 of them. That is a deliberate trade for coherence: a subset of a
# FWER-controlled family is still FWER-controlled. Set contrast_adjust to
# 'dunnettx' if the lost power matters more than the consistency - but then the
# figure and the all-pairs table are different families and the caption has to
# say so.
#
# Other options, and what claim each supports:
#   'bonferroni' / 'holm' / 'sidak'  also control FWER. Bonferroni is NOT always
#                                    stricter than Tukey - for k = 14 profiles
#                                    its critical value is 3.455 against Tukey's
#                                    3.354, so Tukey is only slightly better at
#                                    this many levels (for k = 3, 2.344 vs
#                                    2.394). Holm uniformly beats Bonferroni.
#   'dunnettx' / 'mvt'               exact for comparisons sharing one reference
#   'fdr'                            controls the false discovery rate, NOT the
#                                    family-wise error rate - a weaker claim
#   'none'                           no control; say so explicitly
contrast_adjust <- 'tukey'
cld_alpha <- 0.05

# How the contrasts are shown on the figure. 'letters' and 'differs_from' both
# cover ALL pairwise comparisons; 'vs_fastest' shows only the k-1 against the
# quickest profile.
#   'letters'       compact letter display. The conventional way to mark all
#                   pairwise differences on a means plot: profiles sharing a
#                   letter are not distinguishable. Complete, but the letters
#                   only read contiguously from the top when the standard errors
#                   are similar, which they are not here - expect interleaving.
#   'differs_from'  the same information written out: each row lists the display
#                   numbers of the profiles it differs from. Unambiguous and
#                   quotable in the text, but long when many pairs separate.
#   'vs_fastest'    each profile against the fastest in its block only.
#
# Rows are numbered on the y-axis in all three, so any of them can be described
# precisely in the results.
contrast_style <- 'differs_from'

# One colour per class block, applied to that panel's points and intervals.
# Named by band, so reordering the panels cannot shuffle the colours
panel_cols <- c('S1-S4'  = '#023743FF',
                'S5-S7'  = '#72874EFF',
                'S8-S10' = '#A4BED5FF')

# One fill per term for the semipartial R2 figure, from ColorBrewer "Blues"
# (shades 2-7 of the 9-class ramp). The lighter end of the ramp is used because
# the estimates and intervals are drawn in BLACK on top of the bars - the darker
# shades 8-9 swallow a black line. Matched BY NAME, so reordering the figure
# cannot shuffle the colours.
#
# This is a sequential ramp used on categorical terms, which implies an ordering
# that does not exist. It is decoration; the facet strips carry the meaning.
sr2_cols <- c(impairment = '#30598a',
              comp_class = '#72bfed',
              gender     = '#e4dcbd',
              event      = '#f1b873',
              profile    = '#e27a37')

# Axis labels for the semipartial R2 figure
pretty_label <- function(x) {
  lookup <- c(impairment = 'Impairment',
              comp_class = 'Competing sport class',
              gender     = 'Sex',
              event      = 'Competition',
              profile    = 'Race profile')
  out <- unname(lookup[as.character(x)])
  ifelse(is.na(out), as.character(x), out)   # fall back if a term is not listed
}

var_labels <- c(profile = 'Race\nprofile',
                impairment = 'Impairment\ntype')


# Load data
# impairment arrives already collapsed to the seven reported categories by
# load_races(), so the reference level below is 'Limb deficiency'
d <- load_races() %>%
  collapse_heats() %>%
  flag_missing()


#### Data checks
# Every athlete should contribute at most one swim per event and class. If this
# is not TRUE the export has changed and a heat-collapsing step is needed.
nrow(d) == nrow(distinct(d, athlete, event, comp_class))

# Which round each MPS comes from. Finalists contribute their final, everyone
# else a heat, so a sizeable share of scores are heat swims. Heats are often
# swum tactically rather than maximally, which biases MPS downward for
# non-finalists - state this in the limitations.
d %>%
  filter(!ua_row, !nf_row) %>%
  count(band, round = if_else(race_round == 'final', 'final', 'heat')) %>%
  group_by(band) %>%
  mutate(pct = round(100 * n / sum(n), 1)) %>%
  ungroup() %>%
  print(n = Inf)


#### Model data
# One data set per class block: drop unavailable/not-filmed rows, uncoded
# components, rare profiles and rare impairment categories
prep_band <- function(band_name) {

  comp <- c('block', 'body_position', 'pull', 'kick', 'finish')

  d %>%
    filter(band == band_name,
           !ua_row,
           !nf_row) %>%
    filter(!if_any(all_of(comp), ~ .x == 'Not coded')) %>%
    mutate(profile = paste(block,
                           paste(body_position, pull, kick, sep = '_'),
                           finish,
                           sep = ' | ')) %>%
    add_count(profile, name = 'n_profile') %>%
    filter(n_profile >= min_level_n) %>%
    add_count(impairment, name = 'n_imp') %>%
    filter(n_imp >= min_imp_n) %>%
    mutate(comp_class = droplevels(factor(comp_class, levels = CLASSES)), #makes sure S8 is used as the reference not S10 in the 8-10 cluster
           across(c(gender, event, athlete), ~ droplevels(factor(.x))),
           profile = fct_infreq(profile),
           impairment = droplevels(fct_relevel(factor(impairment), 'Limb deficiency'))) %>%
    dplyr::select(point_score, all_of(fixed_terms), athlete)   # partR2 refits, so carry only what the model needs
}


#### Fit models
set.seed(seed_set)

models <-
  tibble(band = BANDS) %>%
  mutate(data = map(band, prep_band),
         fit = map(data, ~ lmer(FORM, data = .x, REML = TRUE)))

# Summary of the models
map(models$fit, summary)

# Reference levels actually used - check these are the intended ones
map(models$data, ~ map_chr(.x[fixed_terms], ~ levels(.x)[1]))


#### Model diagnostics
# Run BEFORE the bootstrap: a problem here changes what should be fitted, and
# the bootstrap is the expensive step.

# Convergence and singular fits. Both should be empty / all FALSE.
map(models$fit, ~ .x@optinfo$conv$lme4$messages)
map_lgl(models$fit, isSingular)

# Four panels per band: residual histogram with the fitted normal overlaid,
# residual Q-Q, fitted vs residual, and a Q-Q of the athlete random intercepts
plot_diag <- function(fit, band) {

  dd <- tibble(fitted = fitted(fit),
               resid = residuals(fit),
               std_resid = residuals(fit, scaled = TRUE))
  re <- ranef(fit)$athlete[, 1]

  p_hist <-
    ggplot(dd, aes(x = resid))+
    geom_histogram(aes(y = after_stat(density)), bins = 30,
                   fill = 'grey85', colour = 'grey30', linewidth = 0.2)+
    stat_function(fun = dnorm, args = list(mean = 0, sd = sd(dd$resid)),
                  colour = '#B2182B', linewidth = 0.6)+
    labs(title = 'Residuals', x = 'Residual (MPS points)', y = 'Density')

  p_qq <-
    ggplot(dd, aes(sample = std_resid))+
    stat_qq(shape = 3, size = 0.9, colour = 'grey25')+
    stat_qq_line(colour = '#B2182B', linewidth = 0.6)+
    labs(title = 'Residual Q-Q', x = 'Theoretical quantile',
         y = 'Standardised residual')

  p_fit <-
    ggplot(dd, aes(x = fitted, y = std_resid))+
    geom_hline(yintercept = 0, linetype = 'dashed', colour = 'grey60')+
    geom_point(shape = 3, size = 0.9, colour = 'grey25')+
    geom_smooth(method = 'loess', formula = y ~ x, se = FALSE,
                colour = '#B2182B', linewidth = 0.6)+
    labs(title = 'Fitted vs residual', x = 'Fitted (MPS points)',
         y = 'Standardised residual')

  p_re <-
    ggplot(tibble(re = re), aes(sample = re))+
    stat_qq(shape = 3, size = 0.9, colour = 'grey25')+
    stat_qq_line(colour = '#B2182B', linewidth = 0.6)+
    labs(title = 'Athlete intercept Q-Q', x = 'Theoretical quantile',
         y = 'Random intercept')

  (p_hist + p_qq) / (p_fit + p_re) &
    theme_bw(base_size = 9) &
    theme(panel.grid = element_blank(),
          plot.title = element_text(size = 9, face = 'bold'))
}

diag_plots <- map2(models$fit, models$band, plot_diag)

walk2(diag_plots, models$band, function(p, band) {
  ggsave(file.path(OUT, paste0('figure_diagnostics_', str_replace(band, '-', '_'), '.png')),
         plot = p + plot_annotation(
           title = paste0('Model diagnostics: ', str_replace(band, '-', '–')),
           theme = theme(plot.title = element_text(size = 11, face = 'bold'))),
         dpi = 300, height = 6, width = 7)
})

# Numeric summary of the same thing, for the methods text.
#   kurtosis ~ 3 is normal; well above 3 means heavy tails
#   ICC is the share of residual-structure variance that is between-athlete
skew_fn <- function(x) { x <- x - mean(x); mean(x^3) / mean(x^2)^1.5 }
kurt_fn <- function(x) { x <- x - mean(x); mean(x^4) / mean(x^2)^2 }

diag_table <-
  models %>%
  transmute(band,
            n = map_int(data, nrow),
            athletes = map_int(data, ~ n_distinct(.x$athlete)),
            sigma = map_dbl(fit, sigma),
            sd_athlete = map_dbl(fit, ~ as.data.frame(VarCorr(.x))$sdcor[1]),
            ICC = sd_athlete^2 / (sd_athlete^2 + sigma^2),
            skew = map_dbl(fit, ~ skew_fn(residuals(.x))),
            kurtosis = map_dbl(fit, ~ kurt_fn(residuals(.x))),
            pr_absz_gt2 = map_dbl(fit, ~ mean(abs(residuals(.x, scaled = TRUE)) > 2)),
            pr_absz_gt3 = map_dbl(fit, ~ mean(abs(residuals(.x, scaled = TRUE)) > 3)),
            shapiro_p = map_dbl(fit, ~ shapiro.test(residuals(.x))$p.value)) %>%
  mutate(across(where(is.numeric), ~ round(.x, 3)))

diag_table %>% print(n = Inf)

#write_csv(diag_table, file.path(OUT, 'model_diagnostics.csv'))


#### Regression coefficients
# Wald intervals from the model covariance matrix
tidy_coefs <- function(fit, dat) {

  # match each coefficient back to its variable and level
  lookup <-
    fixed_terms %>%
    map_dfr(~ tibble(variable = .x, level = levels(dat[[.x]]))) %>%
    mutate(term = paste0(variable, level))

  ci95 <- tidy(fit, effects = 'fixed', conf.int = T, conf.method = 'Wald')
  ci90 <- tidy(fit, effects = 'fixed', conf.int = T, conf.method = 'Wald',
               conf.level = 0.9)

  ci95 %>%
    transmute(term,
              est = estimate,
              lo = conf.low,
              hi = conf.high,
              lo90 = ci90$conf.low,
              hi90 = ci90$conf.high,
              p = 2 * pnorm(-abs(statistic))) %>%
    left_join(lookup, by = 'term') %>%
    mutate(variable = replace_na(variable, '(Intercept)'),
           level = replace_na(level, 'Intercept')) %>%
    relocate(variable, level, .after = term)
}

models <-
  models %>%
  mutate(coefs = map2(fit, data, tidy_coefs))

models$coefs


#### Marginal means
# Estimated marginal means for each technique profile and impairment type,
# averaged over the other terms in the model
get_emmeans <- function(fit) {

  map_dfr(c('profile', 'impairment'), function(v) {
    emmeans(fit, specs = v, df = Inf) %>%   # asymptotic (z) intervals, as for the coefficients
      as.data.frame() %>%
      clean_names() %>%
      rename(level = all_of(v)) %>%
      mutate(variable = v,
             level = as.character(level))
  })
}

models <-
  models %>%
  mutate(emm = map(fit, get_emmeans))


#### Pairwise contrasts between race profiles
# The emmGrid object is kept (not converted to a data frame) because pairs()
# needs it.
models <-
  models %>%
  mutate(emm_prof = map(fit, ~ emmeans(.x, specs = 'profile', df = Inf)))

# All pairwise differences, in MPS points. This is what to report in a
# supplementary table - the flags on the figure are a summary of it.
pairs_table <-
  map2_dfr(models$band, models$emm_prof, function(b, e) {
    pairs(e, adjust = contrast_adjust) %>%
      as.data.frame() %>%
      clean_names() %>%
      mutate(band = b, .before = 1)
  }) %>%
  # as_tibble is load-bearing: binding data.frames gives a data.frame back, and
  # print(n = ) on one partial-matches n to na.print and errors
  as_tibble() %>%
  mutate(across(where(is.numeric), ~ round(.x, 3)))

pairs_table %>% print(n = 30)
cat('contrasts per band:\n'); print(table(pairs_table$band))

write_csv(pairs_table, file.path(OUT, 'profile_pairwise_contrasts.csv'))


#### Compact letter display
# Profiles sharing a letter are NOT distinguishable at alpha = cld_alpha after
# the chosen adjustment. Letters are allocated from the fastest profile down, so
# 'a' always starts at the top row of the figure.
#
# Implemented here rather than with multcomp::cld(): emmeans only registers its
# cld method when multcomp is ATTACHED, and attaching multcomp drags in MASS,
# whose select() masks dplyr::select() and breaks prep_band. The letter
# allocation is the standard insert-and-absorb algorithm (Piepho 2004) and is
# pure combinatorics - all the statistics come from emmeans' pairs() above.
#
# NB a shared letter is a statement about non-significance, not equivalence. It
# means the data cannot separate two profiles, which with many adjusted
# comparisons will usually be true. Report pairs_table alongside the figure and
# do not describe profiles sharing a letter as equivalent.

# sig: k x k logical, TRUE where two levels differ
# ord: level indices in display order (fastest first)
cld_letters <- function(sig, ord, lets = letters) {

  k <- nrow(sig)
  groups <- list(ord)

  # work through the significant pairs in display order, splitting any group
  # that still contains both members
  for (a in seq_len(k - 1)) for (b in seq(a + 1, k)) {

    i <- ord[a]; j <- ord[b]
    if (!sig[i, j]) next

    newg <- list()
    for (g in groups) {
      if (i %in% g && j %in% g) {
        newg <- c(newg, list(setdiff(g, i)), list(setdiff(g, j)))
      } else {
        newg <- c(newg, list(g))
      }
    }

    newg <- newg[lengths(newg) > 0]
    newg <- unique(lapply(newg, sort))

    # absorb: drop any group that is a strict subset of another
    keep <- rep(TRUE, length(newg))
    for (p in seq_along(newg)) for (q in seq_along(newg)) {
      if (p != q && keep[p] && keep[q] &&
          length(newg[[p]]) < length(newg[[q]]) &&
          all(newg[[p]] %in% newg[[q]])) keep[p] <- FALSE
    }
    groups <- newg[keep]
  }

  # letter 'a' goes to the group containing the highest-ranked (fastest) level
  pos <- match(seq_len(k), ord)
  groups <- groups[order(map_dbl(groups, ~ min(pos[.x])))]

  if (length(groups) > length(lets))
    warning('more letter groups than available letters')

  # collected as a list first, so the letters can be comma-separated
  out <- vector('list', k)
  for (gi in seq_along(groups))
    for (i in groups[[gi]]) out[[i]] <- c(out[[i]], lets[gi])
  map_chr(out, ~ if (is.null(.x)) '' else paste(.x, collapse = ','))
}

contrast_letters <- function(e, var, adjust, alpha) {

  s <- as.data.frame(summary(e))
  lev <- as.character(s[[var]])
  k <- length(lev)
  if (k < 2) return(tibble(level = lev, emmean = s$emmean, group = 'a'))

  pr <- as.data.frame(pairs(e, adjust = adjust))

  # emmeans orders pairwise contrasts as level i - level j for i < j, in level
  # order. Verify rather than assume, so a change in emmeans fails loudly.
  idx <- t(utils::combn(k, 2))
  expected <- paste(lev[idx[, 1]], '-', lev[idx[, 2]])
  if (!identical(as.character(pr$contrast), expected))
    stop('pairs() contrast ordering is not as assumed - inspect ',
         'as.data.frame(pairs(e))$contrast')

  s_vec <- !is.na(pr$p.value) & pr$p.value < alpha
  sig <- matrix(FALSE, k, k)
  sig[idx] <- s_vec
  sig[idx[, c(2, 1), drop = FALSE]] <- s_vec

  ord <- order(s$emmean, decreasing = TRUE)   # fastest first: higher MPS = faster
  rnk <- match(seq_len(k), ord)               # display position of each level

  # every significantly different pair, by display position, so the figure can
  # be described exactly in the text ("profile 2 was slower than 9, 11 and 14").
  # sig is symmetric and both triangles are read, so a pair appears in BOTH
  # members' lists: these entries are two per difference, by design
  differs <- map_chr(seq_len(k), function(i) {
    o <- which(sig[i, ])
    if (!length(o)) '' else paste(sort(rnk[o]), collapse = ', ')
  })

  tibble(level = lev,
         emmean = s$emmean,
         rank = rnk,
         n_different = rowSums(sig),
         differs_from = differs,
         group = cld_letters(sig, ord))
}


#### Each profile against the fastest in its block
# A compact letter display is correct but does not necessarily read top-down.
# Letters are contiguous from the top only when significance is monotone in the
# ordering of the means, which needs the standard errors to be roughly equal.
# Here they are not: in S1-S4 the number of ATHLETES per profile runs from 2 to
# 31, so a profile with a low mean and a tight interval can differ from more
# profiles than a faster one with a wide interval. The letters then interleave
# and a reader cannot work down the column.
#
# This alternative asks one question per row, from the top: is this profile
# slower than the fastest profile in the block?
#
# The p-values are pulled straight out of the SAME Tukey-adjusted all-pairs set
# that pairs_table reports - the rows involving the fastest profile - rather
# than being recomputed as a separate Dunnett family. A subset of a
# FWER-controlled family is still FWER-controlled, so the claim holds, and the
# figure cannot disagree with the supplementary table.
contrast_vs_fastest <- function(e, var, alpha, adjust) {

  s <- as.data.frame(summary(e))
  lev <- as.character(s[[var]])
  k <- length(lev)
  if (k < 2) return(tibble(level = lev, emmean = s$emmean,
                           p_vs_fastest = NA_real_, group = ''))

  pr <- as.data.frame(pairs(e, adjust = adjust))

  # emmeans orders pairwise contrasts as level i - level j for i < j, in level
  # order. Verify rather than assume, so a change in emmeans fails loudly.
  idx <- t(utils::combn(k, 2))
  expected <- paste(lev[idx[, 1]], '-', lev[idx[, 2]])
  if (!identical(as.character(pr$contrast), expected))
    stop('pairs() contrast ordering is not as assumed - inspect ',
         'as.data.frame(pairs(e))$contrast')

  ref <- which.max(s$emmean)                  # fastest: higher MPS = faster

  # the comparisons that involve the reference, mapped back to the other level
  hit <- idx[, 1] == ref | idx[, 2] == ref
  other <- ifelse(idx[hit, 1] == ref, idx[hit, 2], idx[hit, 1])

  p <- rep(NA_real_, k)
  p[other] <- pr$p.value[hit]

  tibble(level = lev,
         emmean = s$emmean,
         rank = match(seq_len(k), order(s$emmean, decreasing = TRUE)),
         p_vs_fastest = p,
         group = case_when(seq_len(k) == ref ~ 'ref',
                           !is.na(p) & p < alpha ~ '*',
                           TRUE ~ ''))
}

cld_table <-
  map2_dfr(models$band, models$emm_prof, function(b, e) {
    out <-
      if (contrast_style == 'vs_fastest') {
        contrast_vs_fastest(e, 'profile', cld_alpha, contrast_adjust)
      } else {
        contrast_letters(e, 'profile', contrast_adjust, cld_alpha)
      }
    # under 'differs_from' the figure shows the row numbers rather than letters
    if (contrast_style == 'differs_from' && 'differs_from' %in% names(out))
      out <- out %>% mutate(group = differs_from)
    out %>% arrange(desc(emmean)) %>% mutate(band = b, .before = 1)
  })

cld_table %>% print(n = Inf)

# Every significantly different pair, as ONE row per pair.
#
# Not derivable by stacking cld_table: differs_from is built from a symmetric
# matrix, so each pair appears in both members' lists and a per-profile table
# counts every difference twice. In S1-S4 that is 34 list entries for 17 real
# pairs. This reads the pairs straight off the contrast set instead, orders each
# one faster-first so the difference is always positive, and is what to quote in
# the results text.
significant_pairs <- function(e, var, adjust, alpha) {

  s <- as.data.frame(summary(e))
  lev <- as.character(s[[var]])
  k <- length(lev)
  if (k < 2) return(tibble())

  pr <- as.data.frame(pairs(e, adjust = adjust))

  # same ordering assumption as the functions above, verified the same way
  idx <- t(utils::combn(k, 2))
  expected <- paste(lev[idx[, 1]], '-', lev[idx[, 2]])
  if (!identical(as.character(pr$contrast), expected))
    stop('pairs() contrast ordering is not as assumed - inspect ',
         'as.data.frame(pairs(e))$contrast')

  rnk <- match(seq_len(k), order(s$emmean, decreasing = TRUE))

  tibble(i = idx[, 1],
         j = idx[, 2],
         estimate = pr$estimate,
         se = pr$SE,
         p = pr$p.value) %>%
    filter(!is.na(p), p < alpha) %>%
    mutate(rank_i = rnk[i],
           rank_j = rnk[j],
           faster_rank = pmin(rank_i, rank_j),
           slower_rank = pmax(rank_i, rank_j),
           faster = if_else(rank_i < rank_j, lev[i], lev[j]),
           slower = if_else(rank_i < rank_j, lev[j], lev[i]),
           difference = abs(estimate)) %>%
    arrange(faster_rank, slower_rank) %>%
    transmute(faster_rank, faster, slower_rank, slower,
              difference = round(difference, 1),
              se = round(se, 1),
              p = round(p, 4))
}

sig_pairs <-
  map2_dfr(models$band, models$emm_prof,
           ~ significant_pairs(.y, 'profile', contrast_adjust, cld_alpha) %>%
             mutate(band = .x, .before = 1))

sig_pairs %>% print(n = Inf)

cat('significant pairs per band:\n')
print(table(sig_pairs$band))

write_csv(sig_pairs, file.path(OUT, 'profile_significant_pairs.csv'))

# How much is actually being separated. Under 'letters' or 'differs_from', no
# separation anywhere means the adjusted comparisons have no power - say so
# rather than printing a column of blanks.
cld_table %>%
  group_by(band) %>%
  summarise(n_profiles = n(),
            n_distinct_labels = n_distinct(group),
            n_separated = sum(group != '' & group != 'ref'),
            .groups = 'drop') %>%
  print()

write_csv(cld_table, file.path(OUT, 'profile_contrasts_figure.csv'))


#### Variance explained - semipartial R2 via partR2
# Unique variance explained by each fixed term: the reduction in the variance of
# the linear predictor when that term is removed, as a proportion of the full
# model's total variance, with reduced models refitted (Stoffel et al. 2021).
set.seed(seed_set)

models <-
  models %>%
  mutate(pr2 = map2(fit, data,
                    ~ partR2(.x,
                             partvars = fixed_terms,
                             data = .y,
                             R2_type = 'marginal',
                             max_level = 1,     # unique effect of each term
                             CI = ci_level,     # 90% intervals
                             nboot = nboot)))   # allow_neg_r2 = FALSE by default,
                                                # so R2 and CIs are truncated at 0

walk2(models$band, models$pr2, function(b, p) {
  cat('\n========================', b, '========================\n')
  print(summary(p))
})

# The $R2 element is read BY POSITION. The names you see when a partR2 object
# prints ('Predictor(s)', 'R2', 'CI_lower', 'CI_upper', 'ndf') are assigned
# positionally at print time by summary.partR2, so they are display labels and
# not the stored column names.
pr2_r2 <- function(p) {
  tab <- as.data.frame(p$R2)
  stopifnot(ncol(tab) >= 4)
  out <- tibble(term = as.character(tab[[1]]),
                sr2  = as.numeric(tab[[2]]),
                lo   = as.numeric(tab[[3]]),
                hi   = as.numeric(tab[[4]]))
  out$term[1] <- 'Model'      # row 1 is the full model
  out
}

stopifnot(setequal(pr2_r2(models$pr2[[1]])$term[-1], fixed_terms))

sr2_table <-
  models %>%
  transmute(band, tab = map(pr2, pr2_r2)) %>%
  unnest(tab) %>%
  group_by(band) %>%
  mutate(R2_model = sr2[term == 'Model'],
         pct_total = 100 * sr2,
         pct_total_lo = 100 * lo,
         pct_total_hi = 100 * hi,
         pct_explained = 100 * sr2 / R2_model) %>%
  ungroup() %>%
  mutate(ci_level = ci_level,
         across(c(sr2, lo, hi, R2_model), ~ round(.x, 3)),
         across(starts_with('pct'), ~ round(.x, 1)))

sr2_table %>% print(n = Inf)

write_csv(sr2_table, file.path(OUT, 'semipartial_r2.csv'))


#### Variance components and overall model R2
# partR2 reports fixed-effect quantities only. The athlete (random effect) and
# residual shares, and the conditional R2, come from a parametric bootstrap of
# the fitted model.
#
#   total = var(Xb) + s2_athlete + s2_residual   (the Nakagawa denominator,
#                                                 and partR2's denominator)
#
#   R2_marginal     var(Xb) / total              fixed effects
#   R2_conditional  (var(Xb) + s2_ath) / total   fixed + athlete
#   athlete         s2_ath / total               between-athlete differences the
#                                                fixed effects do not explain
#   residual        s2_res / total               swim-to-swim variation within
#                                                an athlete
#
# use.u = FALSE resimulates the random effects, which is what is wanted when the
# random-effect variance is itself the estimand - the default TRUE holds the
# fitted BLUPs fixed and would badly understate its uncertainty. All shares are
# computed within each replicate, so they are paired.
#
# This is the same parametric scheme partR2 uses, so these intervals are on the
# same footing as the semipartial ones (different draws, same method). Note the
# two bootstraps are separate runs and so are not jointly calibrated - worth one
# sentence in the methods.

vp_stat <- function(m) {
  X <- getME(m, 'X')
  v_fixed <- var(drop(X %*% fixef(m)))
  vc <- as.data.frame(VarCorr(m))
  s2_ath <- vc$vcov[vc$grp == 'athlete']
  s2_res <- sigma(m)^2
  total <- v_fixed + s2_ath + s2_res

  c(R2_marginal    = v_fixed / total,
    R2_conditional = (v_fixed + s2_ath) / total,
    athlete        = s2_ath / total,
    residual       = s2_res / total,
    sd_athlete     = sqrt(s2_ath),     # MPS points, not a share
    sigma          = sqrt(s2_res))     # MPS points, not a share
}

boot_vp <- function(fit, band) {
  f <- file.path(OUT, paste0('bootmer_', str_replace(band, '-', '_'), '.rds'))
  if (file.exists(f)) { message('reusing ', f); return(readRDS(f)) }
  bb <- bootMer(fit, vp_stat, nsim = nboot, seed = seed_set,
                type = 'parametric', use.u = FALSE, parallel = 'no')
  saveRDS(bb, f)
  bb
}

boots <- map2(models$fit, models$band, boot_vp) %>% set_names(models$band)

# replicates that failed to converge come back as NA
map_int(boots, ~ sum(!complete.cases(.x$t)))

variance_table <-
  map2_dfr(models$band, boots, function(b, bb) {
    q <- apply(bb$t, 2, quantile, ci_probs, na.rm = TRUE)
    tibble(band = b,
           quantity = names(bb$t0),
           est = as.numeric(bb$t0),
           lo = q[1, ],
           hi = q[2, ])
  }) %>%
  mutate(band = factor(band, levels = BANDS),
         pct = if_else(quantity %in% c('sd_athlete', 'sigma'), NA_real_, 100 * est),
         pct_lo = if_else(quantity %in% c('sd_athlete', 'sigma'), NA_real_, 100 * lo),
         pct_hi = if_else(quantity %in% c('sd_athlete', 'sigma'), NA_real_, 100 * hi),
         across(c(est, lo, hi), ~ round(.x, 3)),
         across(starts_with('pct'), ~ round(.x, 1))) %>%
  arrange(band, quantity)

variance_table %>% print(n = Inf)

write_csv(variance_table, file.path(OUT, 'variance_components.csv'))


#### One summary table
# Everything that gets reported, in the order it should be read. The five
# semipartial R2 come from partR2; 'shared' is what the fixed effects explain
# jointly but that cannot be attributed to any one term, so it is a derived
# remainder and has no interval; athlete and residual come from the bootstrap
# above. The rows sum to 100%.
#
# A large shared component means the predictors are confounded with each other,
# NOT that they are unimportant - the correct reading for any term whose
# semipartial R2 collapses towards zero while the model R2 stays high.
summary_table <-
  bind_rows(

    sr2_table %>%
      filter(term != 'Model') %>%
      transmute(band, source = term, pct = pct_total,
                lo = pct_total_lo, hi = pct_total_hi,
                from = 'partR2 (semipartial)'),

    sr2_table %>%
      group_by(band) %>%
      summarise(pct = 100 * (sr2[term == 'Model'] - sum(sr2[term != 'Model'])),
                .groups = 'drop') %>%
      transmute(band, source = 'shared (fixed effects)', pct,
                lo = NA_real_, hi = NA_real_, from = 'derived'),

    variance_table %>%
      filter(quantity %in% c('athlete', 'residual')) %>%
      transmute(band = as.character(band), source = quantity,
                pct, lo = pct_lo, hi = pct_hi, from = 'bootMer'),

    sr2_table %>%
      filter(term == 'Model') %>%
      transmute(band, source = 'all fixed effects (marginal R2)',
                pct = pct_total, lo = pct_total_lo, hi = pct_total_hi,
                from = 'partR2'),

    variance_table %>%
      filter(quantity == 'R2_conditional') %>%
      transmute(band = as.character(band),
                source = 'fixed + athlete (conditional R2)',
                pct, lo = pct_lo, hi = pct_hi, from = 'bootMer')
  ) %>%
  mutate(band = factor(band, levels = BANDS),
         source = factor(source, levels = c(fixed_terms,
                                            'shared (fixed effects)',
                                            'athlete', 'residual',
                                            'all fixed effects (marginal R2)',
                                            'fixed + athlete (conditional R2)')),
         across(c(pct, lo, hi), ~ round(.x, 1))) %>%
  arrange(band, source)

summary_table %>% print(n = Inf)

# check: the partition rows sum to 100% in every band
summary_table %>%
  filter(!str_detect(as.character(source), 'R2\\)$')) %>%
  group_by(band) %>%
  summarise(total_pct = sum(pct), .groups = 'drop') %>%
  print()

write_csv(summary_table, file.path(OUT, 'variance_summary.csv'))


#### Save model outputs (read by 1_data_flow.R, 9_coefficient_table.R and run_all.R)
models %>%
  mutate(stem = file.path(OUT, paste0('model_', str_replace(band, '-', '_')))) %>%
  pwalk(function(stem, coefs, ...) {
    write_csv(coefs, paste0(stem, '_coefficients.csv'))
  })

summary_table %>%
  group_split(band) %>%
  walk(~ write_csv(.x, file.path(OUT, paste0('model_',
                                             str_replace(as.character(.x$band[1]), '-', '_'),
                                             '_variance.csv'))))

# One row per profile and impairment level, with its display rank and the rows
# it differs from. run_all.R checks the profile counts against min_level_n
models %>%
  mutate(stem = file.path(OUT, paste0('model_', str_replace(band, '-', '_')))) %>%
  pwalk(function(stem, data, emm, ...) {
    emm %>%
      mutate(n = map2_int(variable, level, ~ sum(data[[.x]] == .y)),
             n_ath = map2_int(variable, level,
                              ~ n_distinct(data$athlete[data[[.x]] == .y])),
             is_ref = map2_lgl(variable, level, ~ levels(data[[.x]])[1] == .y)) %>%
      dplyr::select(variable, level, n, n_ath, is_ref, emmean, asymp_lcl, asymp_ucl) %>%
      write_csv(paste0(stem, '_levels.csv'))
  })

fitstats <-
  models %>%
  transmute(band,
            results = map_int(data, nrow),
            athletes = map_int(data, ~ n_distinct(.x$athlete)),
            profiles = map_int(data, ~ nlevels(.x$profile))) %>%
  left_join(diag_table %>% dplyr::select(band, sigma, sd_athlete, icc = ICC),
            by = 'band') %>%
  left_join(variance_table %>%
              filter(quantity %in% c('R2_marginal', 'R2_conditional')) %>%
              dplyr::select(band, quantity, est) %>%
              mutate(band = as.character(band),
                     quantity = recode(quantity,
                                       R2_marginal = 'r2_marginal',
                                       R2_conditional = 'r2_conditional')) %>%
              pivot_wider(names_from = quantity, values_from = est),
            by = 'band'); fitstats

write_csv(fitstats, file.path(OUT, 'model_fit_stats.csv'))


#### Figure
# Estimated marginal means for the race profiles, one panel per class block.
# Rows are ordered by marginal mean, fastest first: MPS is 1000*(base/time)^3,
# so a HIGHER score is a faster swim and the top row is the quickest profile.
# The column on the right flags the statistical differences: each row lists the
# display numbers of the profiles it is distinguishable from, faster or slower.
# Each difference therefore appears twice, once against each member of the pair,
# the way a correlation matrix shows both triangles. Count the pairs from
# profile_significant_pairs.csv, which holds one row per pair, not by counting
# the numbers printed here
plot_data <- function(emm, cld, dat, band_name) {
  
  emm %>%
    filter(variable == 'profile') %>%
    left_join(cld %>% filter(band == band_name) %>%
                dplyr::select(level, rank, group),
              by = 'level') %>%
    mutate(n_ath   = map_int(level, ~ n_distinct(dat$athlete[dat$profile == .x])),
           k_races = map_int(level, ~ sum(dat$profile == .x))) %>%     # NEW
    arrange(desc(emmean)) %>%
    mutate(key = fct_rev(fct_inorder(level)),
           ylab = paste0(rank, '. ', level,
                         ' (n=', n_ath, ', k=', k_races, ')'))         # CHANGED
}

models <-
  models %>%
  mutate(lv = pmap(list(emm, data, band),
                   function(e, d, b) plot_data(e, cld_table, d, b)),
         n_rows = map_int(lv, nrow))

# Common x-axis limits across the three class blocks
all_lv <- bind_rows(models$lv)
emm_lim <- range(all_lv$asymp_lcl, all_lv$asymp_ucl)

# Where the flags sit: outside the right edge of the panel. clip = 'off' plus a
# right plot margin is what lets them render there. flag_offset is the gap as a
# fraction of the x range - raise it to push the column further right, and the
# margin below grows with it so the text cannot run off the canvas
flag_offset <- 0.08
cld_x <- emm_lim[2] + flag_offset * diff(emm_lim)

# Header above the flag column, so the numbers are not bare on the page
flag_title <- switch(contrast_style,
                     differs_from = 'Differs from row',
                     letters = 'Group',
                     vs_fastest = 'vs fastest')

# Right margin, in points. 'differs_from' lists row numbers and so needs far
# more room than a letter or an asterisk, so the longest flag AND the header are
# measured in the font they are actually drawn in rather than guessed at so many
# points per character. The old guess was tuned for monospace and over-reserved
# badly once that family was dropped, leaving a wide empty strip down the right.
# geom_text size is mm, grid wants points
str_pt <- function(txt, size_mm) {
  max(vapply(txt, function(x)
    grid::convertWidth(grid::grobWidth(
      grid::textGrob(x, gp = grid::gpar(fontsize = size_mm * .pt))),
      'pt', valueOnly = TRUE), numeric(1)))
}

flag_text <- max(str_pt(all_lv$group, 2.4), str_pt(flag_title, 2.3)) + 4

# The margin holds the text plus the gap, but the gap is a fraction of the panel
# and the panel is what is left after the margin, so solve rather than iterate:
#   M = T + k(W - L - M)  ->  M = (T + k(W - L)) / (1 + k)
fig_w_pt <- 8 * 72          # matches width = 8 in the ggsave below
ylab_pt <- 1.6 * 72         # room the profile labels take on the left
right_margin <- (flag_text + flag_offset * (fig_w_pt - ylab_pt)) / (1 + flag_offset)

# Rules at the top and bottom of each panel; anchored to a row and nudged half a
# row, because a numeric yintercept cannot train a free discrete scale
block_rules <- function(lv) {

  rule <- function(row, nudge, lty = 'solid') {
    geom_segment(aes(x = -Inf, xend = Inf, y = key, yend = key),
                 data = row,
                 inherit.aes = FALSE,
                 position = position_nudge(y = nudge),
                 linetype = lty,
                 colour = 'grey45',
                 linewidth = 0.4)
  }

  list(rule(lv %>% slice_head(n = 1), 0.5),
       rule(lv %>% slice_tail(n = 1), -0.5))
}

theme_panel <-
  theme_minimal(base_size = 9)+
  # x grid lines kept, major and minor, to read a mean off the axis; the y grid
  # is off because the rows are categories, not a scale
  theme(panel.grid.major.y = element_blank(),
        panel.grid.minor.y = element_blank(),
        panel.grid.major.x = element_line(colour = 'grey85', linewidth = 0.3),
        panel.grid.minor.x = element_line(colour = 'grey92', linewidth = 0.2),
        plot.title = element_text(size = 10, hjust = 0),
        axis.text.y = element_text(size = 7.2, hjust = 0))   # left-aligns the numbers

plot_emmeans <- function(lv, title, col) {

  lv %>%
    ggplot(aes(x = emmean,
               y = key))+
    geom_linerange(aes(xmin = asymp_lcl,
                       xmax = asymp_ucl),
                   colour = col,
                   linewidth = 1.3)+
    geom_point(shape = 21,
               size = 1.9,
               fill = col,
               colour = 'grey20',
               stroke = 0.5)+
    # no family set, so the flags inherit the theme's base font and match the
    # axis labels. Left-aligned, which is what keeps them in a readable column
    # now that the digits are no longer monospaced
    geom_text(aes(x = cld_x, label = group),
              hjust = 0,
              size = 2.4,
              colour = 'grey15')+
    # column header, half a row above the top row
    geom_text(data = lv %>% slice_head(n = 1),
              aes(x = cld_x, y = key, label = flag_title),
              inherit.aes = FALSE,
              position = position_nudge(y = 0.7),
              hjust = 0, vjust = 0, size = 2.3, fontface = 'bold',
              colour = 'grey35')+
    block_rules(lv)+
    scale_y_discrete(labels = set_names(lv$ylab, lv$key))+
    coord_cartesian(xlim = emm_lim, clip = 'off')+
    labs(title = title,
         x = 'Estimated marginal mean (MPS points)',
         y = NULL)+
    theme_panel+
    theme(plot.margin = margin(10, right_margin, 4, 4))
}

# One panel per class block, stacked
models <-
  models %>%
  mutate(tag = c('A)', 'B)', 'C)'),
         row = pmap(list(lv, tag, band), function(lv, tag, band) {
           plot_emmeans(lv,
                        paste0(tag, '  ', str_replace(band, '-', '–')),
                        panel_cols[[band]])
         }))

fig <- wrap_plots(models$row, ncol = 1, heights = models$n_rows); fig

#fig_height <- 0.235 * sum(models$n_rows) + 3 * 1.15
#fig_width <- 7 + right_margin / 72


# Save
ggsave(filename = file.path(OUT, 'figure8_models.png'),
       plot = fig,
       dpi = 600,
       height = 6.5,
       width = 7,
       limitsize = FALSE)


#### Semipartial R2 figure
# Bar = point estimate, filled by term. Estimate and 90% interval overplotted in
# black so they read the same way in every panel. One panel per effect, with the
# three class blocks on the y-axis, so the comparison the figure invites is
# "how does this effect change across the class blocks".
#
# The full-model row is dropped: 'Model' is a level of TERM, not of band, so the
# filter has to be on term. Its total is reported in the text and in
# variance_summary.csv instead, and leaving it out lets the x-axis scale to the
# individual effects.
#
# Scales are fixed across panels on purpose - the point is to compare effects
# against each other.
p_sr2 <-
  sr2_table %>%
  filter(term != 'Model') %>%
  mutate(band = fct_rev(factor(band, levels = BANDS)),
         term = factor(term, levels = fixed_terms)) %>%
  ggplot(aes(x = pct_total, y = band))+
  geom_col(aes(fill = term), width = 0.62, colour = 'grey55', linewidth = 0.25)+
  geom_linerange(aes(xmin = pct_total_lo, xmax = pct_total_hi),
                 colour = 'black', linewidth = 0.75)+
  geom_point(colour = 'black', size = 2)+
  facet_wrap(~term, ncol = 3, labeller = as_labeller(pretty_label))+
  scale_x_continuous(labels = function(x) paste0(x, '%'))+
  scale_fill_manual(values = sr2_cols)+
  guides(fill = 'none')+
  theme_bw(base_size = 9)+
  labs(x = 'Variance in MPS uniquely explained', y = 'Sport class cluster')+
  theme(panel.grid.major.y = element_blank(),
        panel.grid.minor = element_blank(),
        strip.background = element_rect(fill = 'grey95', colour = 'grey70'),
        strip.text = element_text(size = 11, face = 'bold'),
        axis.title.y = element_text(size = 12, margin = margin(r = 8)),
        axis.text.y = element_text(size = 10)) #cluster label text size

ggsave(file.path(OUT, 'figure_semipartial_r2.png'), p_sr2,
       dpi = 600, height = 5.5, width = 9.5)

#### How much the design can identify
# profile rarely changes within an athlete, so a small semipartial R2 for it may
# reflect the design rather than technique being unimportant.
models %>%
  transmute(band,
            results = map_int(data, nrow),
            athletes = map_int(data, ~ n_distinct(.x$athlete)),
            profiles = map_int(data, ~ nlevels(.x$profile)),
            pr_athlete_changed_profile =
              map_dbl(data, ~ .x %>% group_by(athlete) %>%
                        summarise(k = n_distinct(profile), .groups = 'drop') %>%
                        summarise(mean(k > 1)) %>% pull()))



#### Figure 9. All pairwise differences between race profiles
# One file per class block: 91 contrasts in S1-S4, 55 in S5-S7, 3 in S8-S10.
#
# Each contrast is oriented higher-ranked minus lower-ranked, so the difference
# is always positive and the row reads "faster vs slower" using the SAME row
# numbers as Figure 8. Without that the sign would be an artefact of fct_infreq
# putting the most common profile first, which carries no meaning here.
#
# Intervals carry the same Tukey adjustment as every other contrast in this
# script, so they are simultaneous across all k(k-1)/2 comparisons in the block
# and cannot disagree with profile_pairwise_contrasts.csv. Thin = 95%,
# thick = 90%, as in the coefficient panels.
#
# An OPEN point marks a 95% interval clear of zero, a FILLED point one that
# spans it. That is the same statement as the Tukey p < 0.05 behind Figure 8's
# "Differs from row", so the open points are exactly the pairs listed there -
# 17 in S1-S4, none in the other two blocks.
#
# The shaded band is an equivalence region of +/- eq_margin MPS points. A
# contrast whose 90% interval lies entirely inside it is flagged equivalent,
# which is the TOST decision at alpha = 0.05. Two cautions. The intervals are
# simultaneous, so this is conservative: read a flag as strong evidence of
# equivalence, and its absence as inconclusive rather than as evidence of a
# real difference. And eq_margin is a substantive choice about what size of
# difference would not matter in a race, not a statistical one - state it in
# the methods and justify it there.
eq_margin <- 5

pair_intervals <- function(e, var, adjust, eq) {
  
  s <- as.data.frame(summary(e))
  lev <- as.character(s[[var]])
  k <- length(lev)
  if (k < 2) return(tibble())
  
  idx <- t(utils::combn(k, 2))
  expected <- paste(lev[idx[, 1]], '-', lev[idx[, 2]])
  
  # one call per level; the ordering assumption is verified both times
  ci <- function(level) {
    d <- as.data.frame(confint(pairs(e, adjust = adjust), level = level))
    if (!identical(as.character(d$contrast), expected))
      stop('pairs() contrast ordering is not as assumed - inspect ',
           'as.data.frame(pairs(e))$contrast')
    nm <- names(d)
    # asymp.LCL/UCL when df = Inf, lower.CL/upper.CL otherwise
    tibble(estimate = d$estimate,
           lo = d[[grep('LCL|lower', nm, ignore.case = TRUE)[1]]],
           hi = d[[grep('UCL|upper', nm, ignore.case = TRUE)[1]]])
  }
  
  c95 <- ci(0.95)
  c90 <- ci(0.90)
  
  rnk <- match(seq_len(k), order(s$emmean, decreasing = TRUE))
  
  tibble(i = idx[, 1], j = idx[, 2],
         est = c95$estimate,
         l95 = c95$lo, h95 = c95$hi,
         l90 = c90$lo, h90 = c90$hi) %>%
    # flipping a - b to b - a negates the estimate and reflects the interval
    mutate(flip = rnk[i] > rnk[j],
           faster_rank = pmin(rnk[i], rnk[j]),
           slower_rank = pmax(rnk[i], rnk[j]),
           faster = if_else(flip, lev[j], lev[i]),
           slower = if_else(flip, lev[i], lev[j]),
           estimate = if_else(flip, -est, est),
           lo95 = if_else(flip, -h95, l95),
           hi95 = if_else(flip, -l95, h95),
           lo90 = if_else(flip, -h90, l90),
           hi90 = if_else(flip, -l90, h90),
           equivalent = lo90 >= -eq & hi90 <= eq,
           excludes_zero = lo95 > 0 | hi95 < 0,
           label = paste0(faster_rank, ' vs ', slower_rank)) %>%
    arrange(desc(estimate)) %>%
    transmute(label, faster_rank, slower_rank, faster, slower,
              estimate, lo90, hi90, lo95, hi95, excludes_zero, equivalent)
}

contrast_intervals <-
  map2_dfr(models$band, models$emm_prof,
           ~ pair_intervals(.y, 'profile', contrast_adjust, eq_margin) %>%
             mutate(band = .x, .before = 1))

contrast_intervals %>%
  group_by(band) %>%
  summarise(contrasts = n(),
            excludes_zero = sum(excludes_zero),
            equivalent = sum(equivalent),
            widest_95 = round(max(hi95 - lo95), 1),
            .groups = 'drop') %>%
  print()

write_csv(contrast_intervals, file.path(OUT, 'profile_contrast_intervals.csv'))

plot_contrasts <- function(d, band_name, col) {
  
  # open point = 95% interval clear of zero, filled = interval spans zero
  d <- d %>%
    mutate(key = fct_rev(fct_inorder(label)),
           zero = factor(if_else(excludes_zero, 'excludes', 'crosses'),
                         levels = c('crosses', 'excludes')))
  
  sub <- sprintf(paste('%d contrasts; %d exclude zero (open points);',
                       '%d with the 90%% interval inside %s%d MPS'),
                 nrow(d), sum(d$excludes_zero), sum(d$equivalent),
                 '\u00b1', eq_margin)
  
  ggplot(d, aes(x = estimate, y = key))+
    annotate('rect', xmin = -eq_margin, xmax = eq_margin,
             ymin = -Inf, ymax = Inf, fill = 'grey80', alpha = 0.5)+
    geom_vline(xintercept = 0, colour = 'grey35', linewidth = 0.3)+
    geom_linerange(aes(xmin = lo95, xmax = hi95), colour = col, linewidth = 0.45)+
    geom_linerange(aes(xmin = lo90, xmax = hi90), colour = col, linewidth = 1.25)+
    geom_point(aes(fill = zero), shape = 21, colour = 'grey20',
               size = 1.7, stroke = 0.5)+
    scale_fill_manual(values = c(crosses = col, excludes = 'white'),
                      drop = FALSE, guide = 'none')+
    labs(title = paste0('Pairwise differences between race profiles, ',
                        str_replace(band_name, '-', '\u2013')),
         subtitle = sub,
         x = 'Difference in estimated marginal mean (MPS points)',
         y = 'Profile pair, by row number in\nestimated marginal means figure')+
    theme_minimal(base_size = 9)+
    theme(panel.grid.major.y = element_blank(),
          panel.grid.minor.y = element_blank(),
          panel.grid.major.x = element_line(colour = 'grey85', linewidth = 0.3),
          panel.grid.minor.x = element_line(colour = 'grey92', linewidth = 0.2),
          plot.title = element_text(size = 10, face = 'bold'),
          plot.subtitle = element_text(size = 8, colour = 'grey35'),
          axis.text.y = element_text(size = 6.4),
          axis.title.y = element_text(size = 8))
}

walk(BANDS, function(b) {
  
  d <- filter(contrast_intervals, band == b)
  if (!nrow(d)) { message('no contrasts to plot for ', b); return(invisible()) }
  
  p <- plot_contrasts(d, b, panel_cols[[b]])
  
  ggsave(file.path(OUT, paste0('figure9_pairwise_contrasts_',
                               str_replace(b, '-', '_'), '.png')),
         plot = p,
         dpi = 600,
         width = 5,
         height = max(2.6, 0.125 * nrow(d) + 1.4),
         bg = 'white',          # theme_minimal leaves the background unset, and
         limitsize = FALSE)     # a transparent png renders black in some viewers
})

cat('figure 9 written, one per class block\n')




#### End
