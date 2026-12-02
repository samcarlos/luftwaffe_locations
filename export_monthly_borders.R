# Export one simplified GeoJSON of period borders per atlas month (web/borders/).
# Source: Stanford "European borders during WWII" monthly shapefiles, pre-tidied
# into european_map_data.rdata. Hole rings are dropped: every front fill is the
# same color, so inner borders still read from the enclosed countries' own rings.
suppressPackageStartupMessages({ library(dplyr); library(sf); library(sfheaders); library(zoo) })
sf_use_s2(FALSE)

load('/Users/sweiss/downloads/european_map_data.rdata')
md = european_map_data %>%
  filter(!hole) %>%
  mutate(key = format(as.yearmon(date_start), '%Y-%m')) %>%
  select(long, lat, group, key)

atlas_months = format(seq(as.Date('1939-06-01'), as.Date('1945-04-01'), 'month'), '%Y-%m')
have = sort(unique(md$key))
dir.create('web/borders', showWarnings = FALSE, recursive = TRUE)

resolve = function(k) { c = have[have <= k]; if (length(c)) max(c) else have[1] }

cache = new.env()
for (k in atlas_months) {
  src = resolve(k)
  f = file.path('web/borders', paste0(k, '.geojson'))
  if (!is.null(cache[[src]])) { file.copy(cache[[src]], f, overwrite = TRUE); next }
  sfp = sf_polygon(md %>% filter(key == src), x = 'long', y = 'lat', polygon_id = 'group')
  sfp = st_set_crs(sfp, NA)
  sfp = st_simplify(sfp, dTolerance = 0.05, preserveTopology = TRUE)
  sfp = st_make_valid(sfp)
  sfp = sfp[!st_is_empty(sfp), ]
  # drop slivers (tiny islands) that cost bytes and add nothing at map scale
  sfp = sfp[as.numeric(st_area(sfp)) > 0.01, ]
  sfp = st_set_crs(sfp, 4326)
  sfp = sfp %>% select(geometry)
  st_write(sfp, f, delete_dsn = TRUE, quiet = TRUE,
           layer_options = 'COORDINATE_PRECISION=3')
  cache[[src]] = f
  cat(k, '<-', src, round(file.size(f)/1024), 'KB\n')
}
cat('total KB:', round(sum(file.size(list.files('web/borders', full.names = TRUE)))/1024), '\n')
