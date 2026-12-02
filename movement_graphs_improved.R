# Improved monthly movement / loss GIFs.
# Same data pipeline as movement_graphs_part_2.R, restyled output:
#  - rgdal (removed from CRAN) replaced with sf
#  - dark cartographic theme, readable typography, fixed legend labels
# Usage: Rscript movement_graphs_improved.R [YYYY-MM-15 ...]
#        (no args renders the 1944-05-15 demo month)

suppressPackageStartupMessages({
  library(ggplot2)
  library(dplyr)
  library(tidyr)
  library(zoo)
  library(lubridate)
  library(grid)
  library(sf)
  library(gganimate)
  library(gifski)
})

load('data/luftwaffe_sizes_locations.rdata')

# period borders pre-tidied from the Stanford WWII shapefiles
load('/Users/sweiss/downloads/european_map_data.rdata')
european_map_data = european_map_data %>%
  mutate(date_start = as.Date(as.yearmon(date_start)) + days(14))

north_africa_me <- c("Morocco", "Algeria", "Tunisia", "Libya", "Egypt",
                     "Israel", "Syria", "Iran", "Iraq", 'Saudi Arabia',
                     "Jordan", "Palestine")

shp_1938 = st_read('/Users/sweiss/Downloads/1938/cntry1938.shp', quiet = TRUE)
na_me_1938 = shp_1938[shp_1938$NAME %in% north_africa_me, ]

# -- manual geolocation fixes --------------------------------------------------
luftwaffe_locations[which(luftwaffe_locations[,'locations'] == 'Proskurow'),'lat'] = 49.4230
luftwaffe_locations[which(luftwaffe_locations[,'locations'] == 'Proskurow'),'lon'] = 26.9871
luftwaffe_locations[which(luftwaffe_locations[,'locations'] == 'Proskurov'),'lat'] = 49.4230
luftwaffe_locations[which(luftwaffe_locations[,'locations'] == 'Proskurov'),'lon'] = 26.9871
fix_jg52 = which((luftwaffe_locations[,'group_squadron'] == 'Jagdgeschwader 52I. Gruppe:_') *
                 (luftwaffe_locations[,'date_start'] > '1944-07-01' &
                  luftwaffe_locations[,'date_start'] < '1944-09-01') *
                 (luftwaffe_locations[,'locations'] == 'Millerowo') > 0)
luftwaffe_locations[fix_jg52,'lat'] = 51.7682
luftwaffe_locations[fix_jg52,'lon'] = 21.9557

# -- merge sizes onto locations ------------------------------------------------
location_sizes = merge(
  luftwaffe_sizes %>% mutate(date_start = date_start + days(14)) %>%
    select(group_type, squadron_number, group_number, subgroup, date_start, add, total,
           add_new, add_maintenance, add_other_units, lost, lost_enemy, lost_accident,
           lost_maintenance, lost_other_units, total_eom) %>%
    group_by(group_type, squadron_number, group_number, subgroup, date_start) %>%
    summarise(across(everything(), ~sum(as.numeric(.x), na.rm = TRUE)), .groups = 'drop') %>%
    as.data.frame(),
  luftwaffe_locations %>% subset(disbanded == 0),
  all.y = TRUE) %>%
  mutate(approx_size = as.numeric(approx_size))

location_sizes = location_sizes %>%
  mutate(total_w_approx = ifelse(is.na(total), approx_size, total),
         missing_data = is.na(total) * 1) %>%
  subset(group_type_graph != '' & group_type_graph != 'Transport')

# snap to 2x2 degree cells
location_sizes = location_sizes %>%
  mutate(lat_cut = cut(lat, seq(-100, 100, 2)), lon_cut = cut(lon, seq(-100, 100, 2))) %>%
  mutate(lat_cut = gsub('\\(', '', lat_cut), lon_cut = gsub('\\(', '', lon_cut))
location_sizes[,'lat_cut'] = as.numeric(sapply(strsplit(location_sizes[,'lat_cut'], ','), `[[`, 1))
location_sizes[,'lon_cut'] = as.numeric(sapply(strsplit(location_sizes[,'lon_cut'], ','), `[[`, 1))
location_sizes = location_sizes %>% mutate(lat = lat_cut, lon = lon_cut)

western_fronts = c('Austria', 'Denmark', 'northern_france', 'southern_france', 'northern_italy',
                   'southern_italy', 'Tunisia', 'western_germany', 'southern_germany', 'Greece',
                   'Morocco', 'Egypt', 'Libya', 'Norway', 'low_countries', 'France',
                   'denmark_norway_arctic')

# previous-month position per squadron, aggregated per cell
location_sizes_map_front_prev = location_sizes %>%
  subset(format(date_start, format = "%d") == '15') %>%
  group_by(group_squadron) %>%
  arrange(date_start) %>%
  mutate(prev_map_front = lag(map_front), prev_lat = lag(lat), prev_lon = lag(lon)) %>%
  as.data.frame() %>%
  group_by(date_start, group_type_graph, map_front, missing_data, prev_map_front,
           prev_lat, prev_lon, lat, lon) %>%
  summarise(total = sum(as.numeric(total), na.rm = TRUE),
            lost_enemy = sum(as.numeric(lost_enemy), na.rm = TRUE),
            lost_accident = sum(as.numeric(lost_accident), na.rm = TRUE),
            lost_maintenance = sum(as.numeric(lost_maintenance), na.rm = TRUE),
            approx_total = sum(approx_size, na.rm = TRUE),
            lat = mean(lat), lon = mean(lon),
            total_w_approx = sum(total_w_approx, na.rm = TRUE), .groups = 'drop') %>%
  as.data.frame()

location_sizes_map_front_prev = location_sizes_map_front_prev %>%
  mutate(plot_lost = lost_enemy + lost_accident + lost_maintenance)

location_sizes_map_front_prev_1 = location_sizes_map_front_prev %>%
  select(prev_map_front, map_front, group_type_graph, prev_lat, prev_lon, lat, lon,
         total_w_approx, date_start, plot_lost)

location_sizes_map_front_prev_uncounted = location_sizes_map_front_prev_1 %>% uncount(total_w_approx)
location_sizes_map_front_prev_uncounted_lost = location_sizes_map_front_prev_1 %>% uncount(plot_lost)
location_sizes_map_front_prev_uncounted_lost[,'lon_to_go'] =
  as.numeric(location_sizes_map_front_prev_uncounted_lost[,'date_start'])

location_sizes_map_front_prev_uncounted_lost[,'eastern_front'] = 'East'
location_sizes_map_front_prev_uncounted_lost[
  which(location_sizes_map_front_prev_uncounted_lost[,'map_front'] %in% western_fronts),
  'eastern_front'] = 'West'

xmin = -5
xmax = 47
ymin = 30 - 3307 / 300
ymax = 70

# lost planes "fall" into the bottom time-series strip
location_sizes_map_front_prev_uncounted_lost = location_sizes_map_front_prev_uncounted_lost %>%
  mutate(lon_to_go = (lon_to_go - as.numeric(as.Date('1939-09-15')))) %>%
  mutate(lon_to_go = lon_to_go / (as.numeric(as.Date('1945-05-15')) - as.numeric(as.Date('1939-09-15')))) %>%
  mutate(lon_to_go = lon_to_go * (xmax - xmin) + xmin) %>%
  group_by(date_start) %>%
  mutate(plocation_order = 1:n()) %>%
  mutate(new_lat = ymin + plocation_order / 300) %>%
  as.data.frame() %>%
  mutate(plocation_order = paste0(date_start, plocation_order, group_type_graph))

lost_to_maps = rbind(
  location_sizes_map_front_prev_uncounted_lost %>%
    mutate(lat = new_lat, lon = lon_to_go, date_start = date_start + months(1) - days(20)) %>%
    select(lat, lon, plocation_order, date_start, group_type_graph),
  location_sizes_map_front_prev_uncounted_lost %>%
    mutate(lat = new_lat, lon = lon_to_go, date_start = date_start + months(1) - days(10)) %>%
    select(lat, lon, plocation_order, date_start, group_type_graph),
  location_sizes_map_front_prev_uncounted_lost %>%
    select(lat, lon, plocation_order, date_start, group_type_graph)
) %>% mutate(location_order = plocation_order) %>% mutate(new_lat = lat, new_lon = lon)

location_sizes_map_front_prev_uncounted = location_sizes_map_front_prev_uncounted %>%
  mutate(date_end = date_start + months(1) - days(1)) %>%
  mutate(plocation_order = 1:n())

to_maps = rbind(
  location_sizes_map_front_prev_uncounted %>% mutate(lat = prev_lat, lon = prev_lon) %>%
    select(lat, lon, plocation_order, date_start, group_type_graph),
  location_sizes_map_front_prev_uncounted %>%
    mutate(lat = prev_lat, lon = prev_lon, date_start = date_start + months(1) - days(20)) %>%
    select(lat, lon, plocation_order, date_start, group_type_graph),
  location_sizes_map_front_prev_uncounted %>%
    mutate(lat = prev_lat, lon = prev_lon, date_start = date_start + months(1) - days(10)) %>%
    select(lat, lon, plocation_order, date_start, group_type_graph),
  location_sizes_map_front_prev_uncounted %>% mutate(date_start = date_end) %>%
    select(lat, lon, plocation_order, date_start, group_type_graph)
)

to_maps = to_maps %>%
  mutate(fighters = (group_type_graph == 'Fighter') + (group_type_graph == 'Night Fighter') +
                    (group_type_graph == 'TE_Fighter'))

# stack planes into little columns: fighters lower-left, bombers upper-right of each cell
to_maps = to_maps %>%
  mutate(numeric_group_type_graph = as.numeric(as.factor(group_type_graph))) %>%
  group_by(date_start, lat, lon, fighters) %>%
  arrange(lat, lon, group_type_graph, date_start) %>%
  mutate(location_order = 1:n()) %>%
  mutate(new_lat = (lat + ((location_order) %% 100) / 50) * fighters +
                   ((lat - ((location_order) %% 100) / 50) + 2) * (1 - fighters),
         new_lon = (lon + floor(location_order / 100) / 5 + .1) * fighters +
                   ((lon - floor(location_order / 100) / 5 + 2 - .1)) * (1 - fighters)) %>%
  as.data.frame()

# keep fallen planes on the strip for the rest of the animation
test_permant_df = merge(
  location_sizes_map_front_prev_uncounted_lost %>%
    select(new_lat, lon_to_go, plocation_order, date_start, group_type_graph),
  expand.grid(date_start = c(lost_to_maps %>% pull(date_start) %>% unique(),
                             to_maps %>% pull(date_start) %>% unique()),
              plocation_order = location_sizes_map_front_prev_uncounted_lost %>%
                pull(plocation_order) %>% unique()),
  by = c('date_start', 'plocation_order'), all = TRUE) %>%
  arrange(plocation_order, date_start, group_type_graph)
test_permant_df = test_permant_df %>% group_by(plocation_order) %>%
  fill(new_lat, lon_to_go, group_type_graph) %>% as.data.frame()
test_permant_df = test_permant_df[-which(is.na(test_permant_df[,'new_lat'])),]
test_permant_df = test_permant_df %>%
  mutate(location_order = paste(date_start, plocation_order), lat = new_lat,
         lon = lon_to_go, new_lon = lon_to_go) %>%
  select(-lon_to_go)
test_permant_df = merge(test_permant_df,
                        lost_to_maps %>% group_by(plocation_order) %>%
                          summarise(date_start = min(date_start)) %>% as.data.frame() %>%
                          mutate(exclude = 1),
                        by = c('date_start', 'plocation_order'), all = TRUE)
test_permant_df = test_permant_df %>% filter(is.na(exclude)) %>% select(-exclude)
lost_to_maps = rbind(lost_to_maps, test_permant_df)

# -- axis / label helper tables ------------------------------------------------
text_dates = data.frame(
  dates = as.Date(c('1939-09-15', '1940-01-15', '1941-01-15', '1942-01-15',
                    '1943-01-15', '1944-01-15', '1945-01-15', '1945-05-15')),
  text = c('Start', '1940', '1941', '1942', '1943', '1944', '1945', 'End'))
text_dates = text_dates %>% mutate(x_loc = as.numeric(dates)) %>%
  mutate(x_loc = (x_loc - as.numeric(as.Date('1939-09-15')))) %>%
  mutate(x_loc = x_loc / (as.numeric(as.Date('1945-05-15')) - as.numeric(as.Date('1939-09-15')))) %>%
  mutate(x_loc = x_loc * (xmax - xmin) + xmin) %>%
  mutate(x_loc = pmin(pmax(x_loc, xmin + 1.2), xmax - 1.2))

y_scales = data.frame(y_loc = ymin + c(5, 10, 15, 20, 25, 30) / 3,
                      text = format(c(5, 10, 15, 20, 25, 30) * 100, big.mark = ','))

losses_on_map = location_sizes_map_front_prev %>% group_by(lat, lon, date_start) %>%
  summarise(total = sum(total), lost = sum(plot_lost), .groups = 'drop') %>%
  as.data.frame()

unique_date = rbind(to_maps %>% select(-numeric_group_type_graph, -fighters), lost_to_maps) %>%
  pull(date_start) %>% unique()
time_tracker = data.frame(date_start = unique_date)
time_tracker = time_tracker %>% mutate(x_loc = as.numeric(as.Date(unique_date))) %>%
  mutate(x_loc = (x_loc - as.numeric(as.Date('1939-09-15')))) %>%
  mutate(x_loc = x_loc / (as.numeric(as.Date('1945-05-15')) - as.numeric(as.Date('1939-09-15')))) %>%
  mutate(x_loc = x_loc * (xmax - xmin) + xmin)

losses_on_map_2 = rbind(
  losses_on_map %>% mutate(groups = 1:n()),
  losses_on_map %>% mutate(date_start = date_start + months(1) - days(20)) %>% mutate(groups = 1:n()),
  losses_on_map %>% mutate(date_start = date_start + months(1) - days(10), lost = 0) %>% mutate(groups = 1:n())
) %>%
  mutate(date_start = as.Date(date_start),
         lost_cuts = as.numeric(cut(lost, c(-1, 25, 50, 75, 100, 150, 200, 580))))

snap_day = function(df){
  df[,'year'] = format(df[,'date_start'], "%Y")
  df[,'month'] = format(df[,'date_start'], "%m")
  df[,'day'] = format(df[,'date_start'], "%d")
  df[which(df[,'day'] %in% c(23, 24, 25, 26)), 'day'] = 26
  df[,'date_start'] = as.Date(paste(df[,'year'], df[,'month'], df[,'day'], sep = '-'))
  df
}
to_maps = snap_day(to_maps)
lost_to_maps = snap_day(lost_to_maps)

# -- styling -------------------------------------------------------------------
col_sea    = '#0e1726'
col_land   = '#2b3140'
col_border = '#7d8597'
col_strip  = '#0a111c'
col_text   = '#e7e2d3'
col_faint  = '#9aa1ad'

plane_levels = c('Fighter', 'TE_Fighter', 'Night Fighter', 'Bomber', 'Ground Attack')
plane_labels = c('Fighter', 'Twin-Engine Fighter', 'Night Fighter', 'Bomber', 'Ground Attack')
plane_cols = c('Fighter' = '#ffc53d', 'TE_Fighter' = '#ff8552', 'Night Fighter' = '#64b5ff',
               'Bomber' = '#f2f0e9', 'Ground Attack' = '#57cc8a')

theme_luft = theme_void(base_size = 20) +
  theme(plot.background = element_rect(fill = col_sea, colour = NA),
        panel.background = element_rect(fill = col_sea, colour = NA),
        text = element_text(colour = col_text),
        plot.title = element_text(hjust = 0.5, face = 'bold', size = 26,
                                  margin = margin(t = 12, b = 2)),
        plot.subtitle = element_text(hjust = 0.5, colour = col_faint, size = 17,
                                     margin = margin(b = 6)),
        plot.caption = element_text(colour = col_faint, size = 11, hjust = .5,
                                    margin = margin(b = 6)),
        legend.position = 'bottom',
        legend.title = element_blank(),
        legend.text = element_text(colour = col_text, size = 15),
        legend.key = element_blank())

point_data = rbind(to_maps %>% select(-numeric_group_type_graph, -fighters),
                   lost_to_maps %>% mutate(date_start = date_start + months(1))) %>%
  mutate(date_start = as.Date(date_start) - months(1)) %>%
  arrange(date_start)
point_data[,'group_type_graph'] = factor(point_data[,'group_type_graph'], levels = plane_levels)

render_month = function(date_start_subset, with_losses = NULL,
                        duration = 5, fps = 30,
                        out_dir = 'plots/gif_plots_improved'){
  date_start_subset = as.Date(date_start_subset)
  if (is.null(with_losses))
    with_losses = date_start_subset >= as.Date('1942-03-15') &
                  date_start_subset <= as.Date('1944-12-15')
  date_end_subset = date_start_subset + months(1) + days(1)
  dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

  p = ggplot() +
    # static land for North Africa / Middle East (1938 borders)
    geom_sf(data = na_me_1938, fill = col_land, colour = col_border,
            linewidth = 0.15, linetype = 3) +
    # period borders for Europe, month by month
    geom_polygon(data = european_map_data %>%
                   subset(date_start >= date_start_subset & date_start < date_end_subset),
                 aes(x = long, y = lat, group = paste0(group, date_start)),
                 colour = col_border, linewidth = 0.18, linetype = 1, fill = col_land) +
    # faint 2-degree graticule (the counting grid)
    geom_vline(xintercept = seq(-100, 100, 2), colour = '#ffffff', alpha = .05) +
    geom_hline(yintercept = seq(30, 100, 2), colour = '#ffffff', alpha = .05) +
    # bottom strip for fallen planes
    annotate('rect', xmin = -Inf, xmax = Inf, ymin = -Inf, ymax = 30,
             fill = col_strip, colour = NA) +
    annotate('segment', x = xmin, xend = xmax, y = 30, yend = 30,
             colour = col_faint, linewidth = .3)

  if (with_losses){
    p = p +
      geom_rect(data = losses_on_map_2 %>%
                  subset(date_start >= date_start_subset & date_start < date_end_subset),
                aes(xmin = lon, ymin = lat, xmax = lon + 2, ymax = lat + 2,
                    fill = lost_cuts, group = groups,
                    alpha = lost_cuts)) +
      scale_fill_gradient(guide = 'none', low = '#4d1010', high = '#ff3b30') +
      scale_alpha(guide = 'none', range = c(0, .55))
  } else {
    p = p + scale_alpha(guide = 'none')
  }

  p = p +
    geom_point(data = point_data %>%
                 subset(date_start >= date_start_subset & date_start < date_end_subset),
               aes(x = new_lon, y = new_lat, group = plocation_order,
                   colour = group_type_graph),
               size = 0.35, inherit.aes = FALSE) +
    scale_colour_manual(values = plane_cols, labels = plane_labels, drop = FALSE,
                        guide = guide_legend(override.aes = list(size = 4), nrow = 1)) +
    # strip axis labels
    geom_text(data = text_dates, aes(x = x_loc, y = ymin - 1, label = text),
              angle = 0, colour = col_faint, size = 4) +
    geom_text(data = y_scales, aes(x = xmin + .2, y = y_loc, label = text),
              colour = col_faint, size = 4, hjust = 0) +
    annotate('text', x = (xmin + xmax)/2, y = 28.6, label = 'PLANES LOST, BY MONTH',
             colour = col_text, size = 5, fontface = 'bold') +
    annotate('text', x = 5, y = 24.5,
             label = "no loss data before Feb 1942\nor after Dec 1944",
             colour = col_faint, size = 3.8, fontface = 'italic', lineheight = .9) +
    geom_point(data = time_tracker %>%
                 subset(date_start >= date_start_subset & date_start < date_end_subset),
               aes(x = x_loc, y = ymin - .3), shape = 17, size = 3, colour = '#ff3b30') +
    coord_sf(xlim = c(xmin, xmax), ylim = c(ymin - 2, ymax), expand = FALSE) +
    theme_luft +
    transition_time(date_start) +
    exit_disappear() +
    ease_aes('linear') +
    labs(title = 'Luftwaffe Movements & Losses',
         subtitle = format(date_start_subset, 'Month of %B %Y'),
         caption = 'each dot = one aircraft  |  data: ww2.dk  |  github.com/samcarlos/luftwaffe_locations')

  g = animate(p, duration = duration, fps = fps, width = 1050, height = 1169,
              start_pause = 0, end_pause = 2, renderer = gifski_renderer(),
              device = 'ragg_png')
  anim_save(filename = file.path(out_dir, paste0(date_start_subset, '.gif')), g)
  invisible(NULL)
}

args = commandArgs(trailingOnly = TRUE)
if (length(args) == 0) args = '1944-05-15'
for (a in args) {
  cat('rendering', a, '...\n')
  render_month(a)
}
