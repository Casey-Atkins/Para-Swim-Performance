

# Figure 7. Within-athlete technique change
# Athletes with >=2 fully observed swims in a class; changed = more than one
# distinct value of that component across their swims in that class
# Borg DN & Atkins C
# November 2026


# Packages
library(tidyverse)
library(viridisLite)

# Shared helpers: load_races(), CLASSES, OUT
source('0_setup.R')


# Settings
MISSING <- c('NF', 'UA', 'NR', 'DNS', 'DSQ', '', NA)

TECH_LEVELS <- c('Start type', 'Swim profile', 'Finish type')

FILLS <- c('Changed (Men)' = viridis(5)[1],
           'Changed (Women)' = viridis(5)[3],
           'Not changed' = 'grey92',
           'No data' = 'white')


# Load data
# All swims, heats retained: they are the repeat swims this analysis needs
sw <- load_races() %>%
  transmute(athlete,
            comp_class,
            gender = factor(gender, levels = c('M', 'W'), labels = c('Men', 'Women')),
            start = block,
            swimcomb = swim_combination,
            finish,
            observed = !block %in% MISSING & !body_position %in% MISSING &
              !pull %in% MISSING & !kick %in% MISSING & !finish %in% MISSING)


#### Change within athletes
ath <- sw %>%
  filter(observed) %>%
  group_by(comp_class, gender, athlete) %>%
  summarise(n_swims = n(),
            ch_start = n_distinct(start) > 1,
            ch_swim = n_distinct(swimcomb) > 1,
            ch_finish = n_distinct(finish) > 1,
            .groups = 'drop') %>%
  filter(n_swims >= 2)

cat('qualifying athletes:', nrow(ath), ' changed any component:',
    sum(ath$ch_start | ath$ch_swim | ath$ch_finish), '\n')

d <- ath %>%
  pivot_longer(c(ch_start, ch_swim, ch_finish),
               names_to = 'technique', values_to = 'changed') %>%
  mutate(technique = recode(technique,
                            ch_start = 'Start type',
                            ch_swim = 'Swim profile',
                            ch_finish = 'Finish type')) %>%
  group_by(comp_class, gender, technique) %>%
  summarise(n = n(), n_changed = sum(changed), .groups = 'drop') %>%
  # keep every class in both panels so rows line up
  right_join(expand_grid(comp_class = CLASSES,
                         gender = c('Men', 'Women'),
                         technique = TECH_LEVELS),
             by = c('comp_class', 'gender', 'technique')) %>%
  mutate(n = replace_na(n, 0L),
         n_changed = replace_na(n_changed, 0L),
         comp_class = factor(comp_class, levels = CLASSES),
         gender = factor(gender, levels = c('Men', 'Women')),
         technique = factor(technique, levels = TECH_LEVELS))

write_csv(d, file.path(OUT, 'technique_change_by_class.csv'))


#### Figure
stacked <- d %>%
  filter(n > 0) %>%
  mutate(`Not changed` = n - n_changed) %>%
  pivot_longer(c(n_changed, `Not changed`), names_to = 'part', values_to = 'count') %>%
  mutate(prop = count / n,
         part = factor(if_else(part == 'n_changed', 'Changed', 'Not changed'),
                       levels = c('Changed', 'Not changed')),
         fillkey = factor(if_else(part == 'Not changed', 'Not changed',
                                  paste0('Changed (', as.character(gender), ')')),
                          levels = names(FILLS)))

nodata <- d %>%
  filter(n == 0) %>%
  mutate(prop = 1, fillkey = factor('No data', levels = names(FILLS)))

p <- ggplot(stacked, aes(prop, comp_class, fill = fillkey, group = part))+
  geom_col(width = 0.92, position = position_stack(reverse = TRUE),
           colour = 'white', linewidth = 0.2)+
  geom_col(data = nodata, aes(prop, comp_class, fill = fillkey),
           inherit.aes = FALSE, width = 0.92, colour = NA)+
  geom_text(data = filter(d, n > 0),
            aes(x = 1, y = comp_class, label = paste0(n_changed, '/', n)),
            inherit.aes = FALSE, hjust = -0.18, size = 2.7, colour = 'grey35')+
  facet_grid(technique ~ gender)+
  scale_y_discrete(limits = rev)+
  scale_x_continuous(expand = expansion(mult = c(0, 0.16)),
                     breaks = seq(0, 1, 0.25),
                     labels = function(x) paste0(x * 100, '%'))+
  scale_fill_manual(values = FILLS, drop = FALSE, name = NULL,
                    guide = guide_legend(override.aes = list(colour = NA)))+
  labs(x = '% of athletes',
       y = 'Competition class')+
  theme_bw()+
  theme(legend.position = 'bottom',
        plot.background = element_rect(fill = 'white', colour = NA),
        axis.text    = element_text(size = 13),   # tick labels (both axes)
        axis.title   = element_text(size = 15),   # "% of athletes", "Competition class"
        strip.text   = element_text(size = 13),   # facet labels (Men/Women, technique)
        legend.text  = element_text(size = 13))   # legend entries


# Save
ggsave(file.path(OUT, 'figure7_technique_change.png'), p,
       width = 9, height = 10, dpi = 600)

ggsave(file.path(OUT, 'figure7_technique_change.pdf'), p,
       width = 11, height = 9, device = cairo_pdf)

cat('figure 7 written\n')


#### End
