# Exports aggregated data + 1938 borders for the interactive web viz (web/).
suppressPackageStartupMessages({
  library(dplyr); library(tidyr); library(lubridate); library(sf); library(jsonlite); library(geosphere)
})

load('data/luftwaffe_sizes_locations.rdata')

# same merge as the plotting scripts
location_sizes = merge(
  luftwaffe_sizes %>% mutate(date_start = date_start + days(14)) %>%
    select(group_type, squadron_number, group_number, subgroup, date_start, total,
           lost, lost_enemy, lost_accident, lost_maintenance) %>%
    group_by(group_type, squadron_number, group_number, subgroup, date_start) %>%
    summarise(across(everything(), ~sum(as.numeric(.x), na.rm = TRUE)), .groups = 'drop') %>%
    as.data.frame(),
  luftwaffe_locations %>% subset(disbanded == 0),
  all.y = TRUE) %>%
  mutate(approx_size = as.numeric(approx_size)) %>%
  mutate(total_w_approx = ifelse(is.na(total), approx_size, total),
         missing_data = is.na(total) * 1) %>%
  subset(group_type_graph != '' & group_type_graph != 'Transport') %>%
  subset(format(date_start, format = "%d") == '15')

location_sizes = location_sizes %>%
  mutate(cls = ifelse(group_type_graph %in% c('Fighter', 'Night Fighter', 'TE_Fighter'),
                      'f', 'b'))

# front centroids (data-driven, then the manual tweaks from create_plots.R)
avg_locs = location_sizes %>% group_by(map_front) %>%
  summarise(lat = mean(lat, na.rm = TRUE), lon = mean(lon, na.rm = TRUE), .groups = 'drop') %>%
  as.data.frame()
tweak = function(df, front, lon = NA, lat = NA){
  i = which(df$map_front == front)
  if (!is.na(lon)) df[i, 'lon'] = lon
  if (!is.na(lat)) df[i, 'lat'] = lat
  df
}
avg_locs = avg_locs %>%
  tweak('France', -2, 45) %>% tweak('low_countries', 2.5, 49.4) %>%
  tweak('western_germany', 6.5) %>% tweak('southern_germany', 9.0, 47) %>%
  tweak('eastern_germany', 13, 51.5) %>% tweak('northern_italy', 9) %>%
  tweak('denmark_norway_arctic', 5.7, 59.0) %>% tweak('prussia_poland', 18) %>%
  tweak('Baltics', 22) %>% tweak('bulgaria_romania', 22) %>% tweak('Tunisia', 8)

western_fronts = c('Austria', 'Denmark', 'northern_france', 'southern_france', 'northern_italy',
                   'southern_italy', 'Tunisia', 'western_germany', 'southern_germany', 'Greece',
                   'Morocco', 'Egypt', 'Libya', 'Norway', 'low_countries', 'France',
                   'denmark_norway_arctic')
front_names = c(Egypt = 'Egypt', Libya = 'Libya', Greece = 'Greece', Tunisia = 'Tunisia',
                southern_italy = 'S Italy', northern_italy = 'N Italy', France = 'France',
                low_countries = 'Benelux', denmark_norway_arctic = 'Norway / Denmark',
                southern_germany = 'S Germany', western_germany = 'W Germany',
                eastern_germany = 'E Germany', hungary_czech = 'Hungary / Czech',
                prussia_poland = 'Prussia / Poland', Yugoslavia = 'Yugoslavia',
                Baltics = 'Baltics', bulgaria_romania = 'Bulgaria / Romania',
                western_ukraine = 'W Ukraine', Belarus = 'Belarus', north_russia = 'N Russia',
                central_russia = 'C Russia', eastern_ukraine = 'E Ukraine',
                southern_russia = 'S Russia')
avg_locs = avg_locs %>% subset(map_front %in% names(front_names)) %>%
  mutate(name = unname(front_names[map_front]),
         side = ifelse(map_front %in% western_fronts, 'W', 'E'))

months = sort(unique(location_sizes$date_start))
month_keys = format(months, '%Y-%m')

# per front x month: fighters, bombers, losses, data quality
by_front = location_sizes %>%
  subset(map_front %in% names(front_names)) %>%
  group_by(map_front, date_start) %>%
  summarise(f = sum(total_w_approx[cls == 'f'], na.rm = TRUE),
            b = sum(total_w_approx[cls == 'b'], na.rm = TRUE),
            fd = sum(total_w_approx[group_type_graph == 'Fighter'], na.rm = TRUE),
            fn = sum(total_w_approx[group_type_graph %in% c('TE_Fighter', 'Night Fighter')], na.rm = TRUE),
            bb = sum(total_w_approx[group_type_graph == 'Bomber'], na.rm = TRUE),
            ga = sum(total_w_approx[group_type_graph == 'Ground Attack'], na.rm = TRUE),
            lf = sum((lost_enemy + lost_accident + lost_maintenance)[missing_data == 0 & cls == 'f'], na.rm = TRUE),
            lb = sum((lost_enemy + lost_accident + lost_maintenance)[missing_data == 0 & cls == 'b'], na.rm = TRUE),
            real = sum(missing_data == 0) > 0, .groups = 'drop') %>%
  as.data.frame() %>%
  mutate(m = match(format(date_start, '%Y-%m'), month_keys) - 1, loss = lf + lb) %>%
  select(front = map_front, m, f, b, fd, fn, bb, ga, lf, lb, loss, real)

# movements between fronts (unit-level, month over month)
moves = location_sizes %>%
  subset(map_front %in% names(front_names)) %>%
  group_by(group_squadron) %>% arrange(date_start) %>%
  mutate(prev_front = lag(map_front),
         gap = as.numeric(date_start - lag(date_start))) %>%
  as.data.frame() %>%
  subset(!is.na(prev_front) & prev_front != map_front & gap <= 35 &
         prev_front %in% names(front_names)) %>%
  group_by(date_start, prev_front, map_front) %>%
  summarise(n = sum(total_w_approx, na.rm = TRUE), .groups = 'drop') %>%
  as.data.frame() %>%
  subset(n >= 15) %>%
  mutate(m = match(format(date_start, '%Y-%m'), month_keys) - 1) %>%
  select(m, from = prev_front, to = map_front, n)

# month-by-month chronology text
ev = read.csv('data/ww2_chronology.csv')
ev$text = iconv(ev$text, from = 'UTF-8', to = 'UTF-8', sub = ' ')
ev$key = substr(ev$date, 1, 7)
events = as.list(tapply(ev$text, ev$key, function(x) paste(x[nchar(x) > 0], collapse = ' ')))

# Shoah timeline (data/shoah_timeline.csv), keyed by month:
# "Deportations — Netherlands. Mass Shootings — Ukraine."
sh = read.csv('data/shoah_timeline.csv')
sh$key = substr(sh$date, 1, 7)
shoah = lapply(split(sh, sh$key), function(x){
  parts = sapply(split(x$country, x$Text), function(cs) paste(unique(cs), collapse = ', '))
  # drop the country list when the label already names it ("Death Marches to Germany")
  txt = ifelse(mapply(grepl, parts, names(parts)), names(parts),
               paste0(names(parts), ' in ', parts))
  paste0(txt, collapse = '. ')
})

out = list(
  months = month_keys,
  events = events,
  shoah = shoah,
  loss_window = c(match('1942-03', month_keys) - 1, match('1944-12', month_keys) - 1),
  fronts = avg_locs %>% select(id = map_front, name, lat, lon, side),
  series = by_front,
  moves = moves
)
dir.create('web', showWarnings = FALSE)
write_json(out, 'web/luftwaffe_data.json', digits = 3, auto_unbox = TRUE)
cat('json rows: series', nrow(by_front), 'moves', nrow(moves), '\n')

# 1938 borders: clip well past the viewport (straight clip edges stay off-screen),
# simplify, then densify so long edges follow the projection's curves
sf_use_s2(FALSE)
shp = st_read('/Users/sweiss/Downloads/1938/cntry1938.shp', quiet = TRUE) %>% st_make_valid()
st_crs(shp) = NA  # plain lon/lat cartesian so segmentize works in degrees
box = st_as_sfc(st_bbox(c(xmin = -25, ymin = 24, xmax = 75, ymax = 80)))
eur = suppressWarnings(st_intersection(shp, box))
eur = st_simplify(eur, dTolerance = 0.05, preserveTopology = TRUE)
eur = st_make_valid(eur)   # simplify can leave self-intersecting rings
eur = eur %>% select(NAME)
eur = st_segmentize(eur, 0.4)
st_crs(eur) = 4326
cat('invalid after clean:', sum(!st_is_valid(eur)), '\n')
st_write(eur, 'web/europe_1938.geojson', delete_dsn = TRUE, quiet = TRUE)
cat('geojson size:', round(file.size('web/europe_1938.geojson')/1024), 'KB\n')
