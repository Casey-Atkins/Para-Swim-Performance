

# Builder for the upset figures (3-5)
# Sourced by 3_upset_s1_s4.R, 4_upset_s5_s7.R and 5_upset_s8_s10.R
# Not run on its own; 0_setup.R must already be sourced
# Borg DN & Atkins C
# November 2026


# Packages
suppressPackageStartupMessages({
  library(ComplexUpset)
  library(patchwork)
  library(ragg)
})


# Plot components
# One place to change the grey: GRAY_PANEL fills the annotation panels,
# GRAY_STRIPES the alternating rows of the intersection matrix. The stripes
# are drawn over the matrix panel, so both need setting for a uniform look
GRAY_PANEL <- 'grey92'
GRAY_STRIPES <- c('grey92', 'grey86')

# Panels filled grey in the style of theme_grey(), with white grid lines so
# they read against the fill. The canvas outside the panels stays white
gray_bg <- theme(panel.background = element_rect(fill = GRAY_PANEL, colour = NA),
                 plot.background = element_rect(fill = 'white', colour = NA),
                 panel.border = element_blank(),
                 panel.grid.minor = element_blank())

grid_y <- theme(panel.grid.major.x = element_blank(),
                panel.grid.major.y = element_line(colour = 'white', linewidth = 0.4))

grid_x <- theme(panel.grid.major.y = element_blank(),
                panel.grid.major.x = element_line(colour = 'white', linewidth = 0.4))

grid_none <- theme(panel.grid = element_blank())

# impairment_short as coded, ordered by overall frequency.
# Tol muted palette: 10 levels is past what Okabe-Ito covers
IMP_COLS <- c('Limb Deficiency' = '#332288',
              'Unconfirmed' = '#88CCEE',
              'IMP' = '#44AA99',
              'HAA' = '#117733',
              'Short Stature' = '#999933',
              'Impaired ROM' = '#DDCC77',
              'Leg Length Diff' = '#CC6677',
              'HAA + IMP' = '#882255',
              'Limb deficiency & IMP' = '#AA4499',
              'Impaired ROM + Limb Deficiency' = '#777777')

# The collapsed categories from 0_setup.R, title-cased for the panel labels.
# IMPAIRMENTS is the single source of truth, so a change there flows through
IMP_PANEL <- set_names(str_replace_all(IMPAIRMENTS, c('deficiency' = 'Deficiency',
                                                      'difference' = 'Difference',
                                                      'stature' = 'Stature',
                                                      'muscle power' = 'Muscle Power',
                                                      'passive ROM' = 'Passive ROM',
                                                      'length' = 'Length')),
                       IMPAIRMENTS)

# ensures Unconfirmed sits in the bottom panel, directly above the matrix; the other groups keep their frequency order from IMPAIRMENTS
IMP_PANEL_LEVELS <- c(setdiff(unname(IMP_PANEL), 'Unconfirmed'), 'Unconfirmed')


#### Long to wide
# One row per swim, one logical column per technique level present
upset_data <- function(races, id_cols) {

  long <- races %>%
    transmute(row = row_number(),
              athlete,
              imp4 = if ('imp4' %in% names(races)) imp4 else NULL,
              impairment_short = factor(impairment_short, levels = names(IMP_COLS)),
              place_group = place_group(final_placing),
              `Start Type` = block,
              `Swim Profile` = swim_combination,
              `Finish Type` = finish) %>%
    mutate(across(c(`Start Type`, `Swim Profile`, `Finish Type`),
                  ~ if_else(.x %in% c('DNS', 'DSQ'), NA_character_, .x))) %>%
    pivot_longer(c(`Start Type`, `Swim Profile`, `Finish Type`),
                 names_to = 'variable', values_to = 'level') %>%
    filter(!is.na(level)) %>%
    mutate(combo = paste(variable, level, sep = ': '))

  d <- long %>%
    distinct(across(all_of(id_cols)), combo) %>%
    mutate(present = TRUE) %>%
    pivot_wider(names_from = combo, values_from = present, values_fill = FALSE) %>%
    as.data.frame()

  tech <- setdiff(names(d), id_cols)
  tech <- tech[colSums(d[, tech, drop = FALSE]) > 0]

  list(d = d, tech = tech)
}

save_fig <- function(p, outfile, width, height) {
  path <- file.path(OUT, outfile)
  if (tolower(tools::file_ext(outfile)) == 'pdf') {
    pdf(path, width = width, height = height, useDingbats = FALSE)
    on.exit(grDevices::dev.off(), add = TRUE)
    print(p)
  } else {
    ggsave(path, p, width = width, height = height, dpi = 600,
           device = ragg::agg_png, bg = 'white', limitsize = FALSE)
  }
}

#### One upset per class block
# A single matrix, bars coloured by placing, optionally with an impairment
# annotation panel
upset_figure <- function(band_classes, title, outfile,
                         min_size = 1, width, height, by_impairment = FALSE,
                         height_ratio = 0.5,
                         pt_size, seg_lw, nk_size, gold_size,
                         ms_axis_y, ms_text, cnt_axis, os_axis = 10) {

  races <- load_races() %>%
    filter(body_position != 'DNS', comp_class %in% band_classes)

  built <- upset_data(races, c('row', 'athlete', 'place_group', 'impairment_short'))
  d <- built$d
  tech <- built$tech

  d <- d %>%
    mutate(pattern = do.call(paste, c(across(all_of(tech)), sep = '|'))) %>%
    group_by(pattern) %>%
    mutate(k_swims = n(),
           n_label = paste0('n=', n_distinct(athlete)),
           gold_n = sum(place_group == '1st', na.rm = TRUE),
           gold_y = k_swims - gold_n / 2,
           gold_label = if_else(gold_n > 0, as.character(gold_n), NA_character_)) %>%
    ungroup() %>%
    as.data.frame()

  up <- upset(
    d, intersect = tech, name = NULL,
    n_intersections = 105, min_size = min_size,
    sort_intersections_by = 'cardinality', sort_intersections = 'descending',
    sort_sets = 'descending', width_ratio = 0.33, height_ratio = height_ratio,
    keep_empty_groups = FALSE, stripes = GRAY_STRIPES,

    # inactive dots darkened from the default grey85, which would disappear
    # against the grey stripes
    matrix = intersection_matrix(geom = geom_point(size = pt_size),
                                 segment = geom_segment(linewidth = seg_lw))+
      scale_color_manual(values = c('TRUE' = 'black', 'FALSE' = 'grey70'),
                         guide = 'none'),

    base_annotations = c(list(
      'Count' = ggplot(mapping = aes(fill = place_group))+
        geom_bar(colour = 'white', linewidth = 0.05)+  #adds white line around
        # n= labels at 90 deg: hjust is along the rotated baseline, so a small
        # negative value lifts the text clear of the bar tip, up and to the right
        geom_text(aes(y = k_swims, label = n_label, fill = NULL), stat = 'unique',
                  angle = 45, hjust = -0.2, vjust = 0.5, size = nk_size)+
        geom_text(aes(y = gold_y, label = gold_label, fill = NULL), stat = 'unique',
                  na.rm = TRUE, colour = 'black', size = gold_size, fontface = 'bold')+
        scale_y_continuous(expand = expansion(mult = c(0, 0.30)))+
        scale_fill_manual(values = PLACE_COLS, name = 'Place', drop = FALSE)+
        ylab('Count (k swims)')),
      if (by_impairment) list(
        'Impairment' = ggplot(mapping = aes(fill = impairment_short))+
          geom_bar()+
          scale_y_continuous(expand = expansion(mult = c(0, 0.05)))+
          scale_fill_manual(values = IMP_COLS, name = 'Impairment', drop = FALSE)+
          ylab('Count (k swims)')) else NULL),

    set_sizes = upset_set_size(
      geom = geom_bar(aes(fill = place_group, x = group), width = 0.6),
      position = 'left')+
      # counts sit outside the bar tips; stat = 'count' because the panel
      # replaces any data supplied to its layers
      geom_text(aes(x = group, label = after_stat(count)), stat = 'count',
                inherit.aes = FALSE, hjust = 1.35, size = os_axis * 0.32,
                colour = 'grey45')+
      scale_y_continuous(trans = 'reverse', expand = expansion(mult = c(0.22, 0.02)))+
      scale_fill_manual(values = PLACE_COLS, drop = FALSE, guide = 'none')+
      ylab('Technique frequency'),

    themes = upset_modify_themes(list(
      'intersections_matrix' = theme(axis.text.y = element_text(size = ms_axis_y),
                                     axis.title.x = element_blank(),
                                     axis.text.x = element_blank(),
                                     axis.ticks.x = element_blank(),
                                     text = element_text(size = ms_text))+
        gray_bg + grid_none,
      'Count' = theme(axis.text = element_text(size = cnt_axis),
                      axis.title = element_text(size = cnt_axis),
                      axis.title.x = element_blank(),
                      axis.text.x = element_blank(),
                      axis.ticks.x = element_blank(),
                      legend.position = 'right',
                      legend.title = element_text(size = cnt_axis),
                      legend.text = element_text(size = cnt_axis * 0.9))+
        gray_bg + grid_y,
      'Impairment' = theme(axis.text = element_text(size = cnt_axis),
                           axis.title = element_text(size = cnt_axis),
                           axis.title.x = element_blank(),
                           axis.text.x = element_blank(),
                           axis.ticks.x = element_blank(),
                           legend.position = 'right',
                           legend.title = element_text(size = cnt_axis),
                           legend.text = element_text(size = cnt_axis * 0.9))+
        gray_bg + grid_y,
      'overall_sizes' = theme(axis.text = element_text(size = os_axis),
                              axis.title = element_text(size = os_axis),
                              axis.title.x = element_text(size = os_axis, hjust = 1))+
        gray_bg + grid_x)))

  p <- up + plot_annotation(
    title = title,
    theme = theme(plot.title = element_text(size = 14, face = 'italic'),
                  plot.background = element_rect(fill = 'white', colour = NA)))

  save_fig(p, outfile, width, height)

  cat(outfile, 'written\n')
}


#### One upset per class block, panelled by impairment group
# ComplexUpset cannot facet a single plot, so each impairment group becomes its
# own annotation panel stacked above a single shared matrix: a column is the
# same technique combination in every panel
upset_by_impairment <- function(band_classes, title, outfile,
                                min_size = 1, width, height, height_ratio = 1.1,
                                pt_size, seg_lw, nk_size, gold_size,
                                ms_axis_y, ms_text, cnt_axis, label_gap = 0.8,
                                y_lab = 'Count (k) swims', y_lab_gap = 0.95,
                                n_angle = 45) {

  races <- load_races() %>%
    filter(body_position != 'DNS', comp_class %in% band_classes) %>%
    mutate(imp4 = factor(IMP_PANEL[as.character(impairment)], levels = IMP_PANEL_LEVELS))

  stopifnot(!any(is.na(races$imp4)))

  built <- upset_data(races, c('row', 'athlete', 'imp4', 'place_group'))
  d <- built$d
  tech <- built$tech

  groups <- IMP_PANEL_LEVELS[IMP_PANEL_LEVELS %in% unique(as.character(races$imp4))]
  empty <- setdiff(IMP_PANEL_LEVELS, groups)

  if (length(empty)) message('no swims in: ', paste(empty, collapse = ', '))

  # per-group counts per intersection, so each panel can label its own bars
  d <- d %>% mutate(pattern = do.call(paste, c(across(all_of(tech)), sep = '|')))
  
  key <- function(g) paste0('g', match(g, groups))

  for (g in groups) {
    k <- key(g)
    d <- d %>%
      group_by(pattern) %>%
      mutate('{k}_k' := sum(imp4 == g),
             '{k}_lab' := if_else(sum(imp4 == g) > 0,
                                  paste0('n=', n_distinct(athlete[imp4 == g])), NA_character_),
             '{k}_gold' := sum(imp4 == g & place_group == '1st', na.rm = TRUE)) %>%
      ungroup()
    d[[paste0(k, '_goldy')]] <- d[[paste0(k, '_k')]] - d[[paste0(k, '_gold')]] / 2
    d[[paste0(k, '_goldlab')]] <- if_else(d[[paste0(k, '_gold')]] > 0,
                                          as.character(d[[paste0(k, '_gold')]]), NA_character_)
  }

  d <- as.data.frame(d)

  # headroom above the tallest bar: horizontal n= labels are shorter than
  # vertical ones, so they need less. One value for the whole figure, so every
  # panel keeps the same y scale
  headroom <- if (n_angle == 45) 1.35 else 1.2
  ytop <- max(map_dbl(groups, ~ max(d[[paste0(key(.x), '_k')]], na.rm = TRUE))) * headroom

  panel <- function(g, show_legend) {
    k <- key(g)
    ggplot(mapping = aes(fill = place_group))+
      geom_bar(data = function(df) df[df$imp4 == g, ],
               colour = 'white', linewidth = 0.05)+ #adds white line around for readbility
      geom_text(aes(y = .data[[paste0(k, '_k')]], label = .data[[paste0(k, '_lab')]],
                    fill = NULL), stat = 'unique', na.rm = TRUE,
                angle = n_angle,
                hjust = if (n_angle == 90) -0.3 else if (n_angle == 45) -0.1 else 0.5,
                vjust = if (n_angle == 90) 0.5 else if (n_angle == 45) -0.3 else -0.8,
                size = nk_size)+
      geom_text(aes(y = .data[[paste0(k, '_goldy')]], label = .data[[paste0(k, '_goldlab')]],
                    fill = NULL), stat = 'unique', na.rm = TRUE,
                colour = 'black', size = gold_size, fontface = 'bold')+
      scale_y_continuous(limits = c(0, ytop), expand = expansion(mult = c(0, 0.02)),
                         breaks = scales::breaks_pretty(n = 4))+
      scale_fill_manual(values = PLACE_COLS, name = 'Place', drop = FALSE,
                        guide = if (show_legend) 'legend' else 'none')+
      # impairment label drawn beside the count axis rather than as the axis
      # title, which ComplexUpset parks at the far left edge. The offset is
      # measured from the left edge of the panel and clears the 0-40 numbers
      annotation_custom(
        grid::textGrob(str_replace_all(str_wrap(str_replace_all(g, '/', '/ '), 22), '/ ', '/'),
                       x = unit(0, 'npc') - unit(label_gap, 'cm'),
                       hjust = 1, vjust = 0.5,
                       gp = grid::gpar(fontsize = cnt_axis * 0.92, lineheight = 0.9)),
        xmin = -Inf, xmax = Inf, ymin = -Inf, ymax = Inf)+
      # vertical y axis label, just left of the tick numbers
      annotation_custom(
        grid::textGrob(y_lab,
                       x = unit(0, 'npc') - unit(y_lab_gap, 'cm'),
                       y = unit(0.5, 'npc'),
                       rot = 90, hjust = 0.5, vjust = 0.5,
                       gp = grid::gpar(fontsize = cnt_axis * 0.92)),
        xmin = -Inf, xmax = Inf, ymin = -Inf, ymax = Inf)+
      coord_cartesian(clip = 'off')+
      ylab(NULL)
  }

  annos <- set_names(map2(groups, seq_along(groups),
                          ~ panel(.x, show_legend = (.y == 1))), groups)

  panel_theme <- theme(axis.text = element_text(size = cnt_axis),
                       axis.title = element_text(size = cnt_axis * 0.92),
                       axis.title.x = element_blank(),
                       axis.title.y = element_blank(),
                       axis.text.x = element_blank(),
                       axis.ticks.x = element_blank(),
                       legend.position = 'right',
                       legend.title = element_text(size = cnt_axis),
                       legend.text = element_text(size = cnt_axis * 0.9))+
    gray_bg + grid_y

  up <- upset(
    d, intersect = tech, name = NULL,
    n_intersections = 105, min_size = min_size,
    sort_intersections_by = 'cardinality', sort_intersections = 'descending',
    sort_sets = 'descending', height_ratio = height_ratio,
    keep_empty_groups = FALSE, set_sizes = FALSE, stripes = GRAY_STRIPES,

    matrix = intersection_matrix(geom = geom_point(size = pt_size),
                                 segment = geom_segment(linewidth = seg_lw))+
      scale_color_manual(values = c('TRUE' = 'black', 'FALSE' = 'grey70'),
                         guide = 'none'),

    base_annotations = annos,

    themes = upset_modify_themes(c(
      list('intersections_matrix' = theme(axis.text.y = element_text(size = ms_axis_y),
                                          axis.title.x = element_blank(),
                                          axis.text.x = element_blank(),
                                          axis.ticks.x = element_blank(),
                                          text = element_text(size = ms_text))+
             gray_bg + grid_none),
      set_names(rep(list(panel_theme), length(groups)), groups))))

  p <- up + plot_annotation(
    title = title,
    theme = theme(plot.title = element_text(size = 14, face = 'italic'),
                  plot.background = element_rect(fill = 'white', colour = NA)))

  save_fig(p, outfile, width, height)

  cat(outfile, 'written:', length(groups), 'panels over a shared matrix\n')
}


#### End
