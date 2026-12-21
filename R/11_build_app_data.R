library(sf)
library(dplyr)
library(here)

source(here("R", "utils.R"))   # slugify(), msa_frame(), lc_years

### build the app's self-contained inputs ---------------------------------------
# The app is deployed as the app/ folder alone, so it cannot reach data/ or
# output/. This step writes everything it reads into app/:
#   app/data/app_data.rds                 one named list, already in EPSG:4326
#   app/www/frames/<slug>/<year>.jpg      each GIF from step 09 split into its
#                                         yearly images, served by Shiny at
#                                         frames/<slug>/<year>.jpg for the
#                                         app's year slider
#   app/www/basemap/relief.jpg            the national map's shaded relief, in
#                                         Albers, laid under its grey land
# It also does the joins and transforms the app used to redo on every launch.

### load ------------------------------------------------------------------------
msa_shapes <- readRDS(here("data", "processed", "geographies", "msa_geom.rds"))
pop_dev <- readRDS(
  here("data", "processed", "combined_population_development_data_lc_classes.rds")
)
dots <- readRDS(here("data", "processed", "dots_bg_change.rds"))
ppd  <- readRDS(here("data", "processed", "dots_ppd.rds"))

### geographies -----------------------------------------------------------------
# gif_file is the only place the app needs slugify(); computing it here keeps
# slugify() defined once, in R/utils.R.
msa_shapes <- msa_shapes |>
  st_transform(4326) |>
  mutate(
    gif_file  = paste0(slugify(MSA), "_developed.gif"),
    frame_dir = slugify(MSA)   # app/www/frames/<frame_dir>/<year>.jpg
  )

st_agr(msa_shapes) <- "constant"   # MSA attributes hold at the centroid
msa_centers <- st_centroid(msa_shapes)

# The MSA view's map frames, from msa_frame() (utils.R), so the app frames its
# dot map exactly as step 09 framed the GIF without its own copy of the rule:
#   frame_*  the view square both maps show (the dot map opens fitted to it)
#   dots_*   the 1.25x dot area steps 06-07 filled with dots (the dot map's
#            pan limit)
# Stored as lng/lat corners. A Web Mercator square is an exact lng/lat
# rectangle (Mercator's grid lines are meridians and parallels), so its
# bounding box loses nothing.
frame_corners <- function(frames, prefix) {
  bb <- t(vapply(seq_len(nrow(frames)), function(i) {
    as.vector(st_bbox(st_transform(frames[i, ], 4326)))
  }, numeric(4)))
  colnames(bb) <- paste0(prefix, c("lng1", "lat1", "lng2", "lat2"))
  as.data.frame(bb)
}
msa_shapes <- cbind(   # sf's cbind keeps the geometry; bind_cols() may not
  msa_shapes,
  frame_corners(msa_frame(msa_shapes), "frame_"),
  frame_corners(msa_frame(msa_shapes, scale = 1.25), "dots_")
)
st_agr(msa_shapes) <- "constant"

# Lower-48 state outlines: the national view's basemap.
# The national view is drawn in Albers Equal Area, where CARTO's Web Mercator
# tiles can't be shown, so the app draws these as vector polygons instead. The
# Census cartographic-boundary file at 1:20m is small and simplified enough for
# a national map; tigris caches the download.
state_shapes <- tigris::states(cb = TRUE, resolution = "20m", year = 2020, progress_bar = FALSE) |>
  filter(!STUSPS %in% c("AK", "HI", "PR", "VI", "GU", "MP", "AS", "DC")) |>
  select(STUSPS)

# Where each state's label sits: a point guaranteed to fall inside the state,
# found in Albers (EPSG:5070) so the result is planar-correct, stored as
# lng/lat columns for leaflet.
st_agr(state_shapes) <- "constant"
label_pts <- state_shapes |>
  st_transform(5070) |>
  st_point_on_surface() |>
  st_transform(4326) |>
  st_coordinates()

state_shapes <- state_shapes |>
  st_transform(4326) |>
  mutate(label_lng = label_pts[, "X"], label_lat = label_pts[, "Y"])

# Canada and Mexico as context land around the lower 48.
# Natural Earth's 1:50m "countries with lakes" layer has the Great Lakes cut
# out, matching the Census state outlines (which stop at the shoreline). It is
# cropped to a box around the lower 48 so the app doesn't carry all of Canada.
neighbor_shapes <- rnaturalearth::ne_download(
  scale = 50, type = "admin_0_countries_lakes", category = "cultural", returnclass = "sf"
) |>
  filter(ADMIN %in% c("Canada", "Mexico")) |>
  select(ADMIN) |>
  st_transform(4326)

sf_use_s2(FALSE)                       # planar crop on lng/lat is fine at this scale
neighbor_shapes <- suppressWarnings(
  st_crop(neighbor_shapes, xmin = -140, ymin = 12, xmax = -50, ymax = 62)
)
sf_use_s2(TRUE)

# Land borders as their own lines, without the Texas-Mexico border, which the
# map leaves to the Rio Grande (a river line from step 10).
# Leaflet can only outline a whole polygon, so the app draws the land without
# outlines and these lines on top instead (national_basemap()). Built in
# Albers, so the 5 km distances below are true metres:
#   1. Make Mexico meet Texas exactly. The Census outline of Texas and Natural
#      Earth's 1:50m Mexico don't match: in places Mexico runs several km into
#      Texas (its edge there would show as stray border pieces), elsewhere
#      they leave a pale gap (which would read as a border of its own). So
#      Mexico takes in whatever lies within 15 km of both it and Texas, and
#      is then cut off wherever a state is. Its edge along the U.S. is now
#      exactly the states' edge.
#   2. The border lines are every state's and neighbor's outline (coasts
#      included, as before), merged so shared edges appear once, minus
#      anything within 1 km of Texas's boundary where it runs within 15 km of
#      Mexico.
sf_use_s2(FALSE)
st_agr(neighbor_shapes) <- "constant"
states_m <- st_transform(state_shapes, 5070)
tx_m     <- st_geometry(states_m[states_m$STUSPS == "TX", ])
is_mx    <- neighbor_shapes$ADMIN == "Mexico"
mx_m     <- st_geometry(st_transform(neighbor_shapes[is_mx, ], 5070))

us_m     <- st_union(states_m)

gap      <- st_intersection(st_buffer(mx_m, 15000), st_buffer(tx_m, 15000))
st_geometry(neighbor_shapes)[is_mx] <- st_union(c(mx_m, gap)) |>
  st_difference(us_m) |>
  st_transform(4326)

tx_mx_border <- st_intersection(st_boundary(tx_m), st_buffer(mx_m, 15000))
border_lines <- c(
  st_boundary(st_geometry(states_m)),
  st_boundary(st_geometry(st_transform(neighbor_shapes, 5070)))
) |>
  st_union() |>
  st_difference(st_buffer(tx_mx_border, 1000)) |>
  st_transform(4326) |>
  st_sf(geometry = _)
sf_use_s2(TRUE)

# Major rivers, from step 10, trimmed to the map's land.
# Natural Earth's lines run on through the Great Lakes and out past the coast,
# where the map already shows water, so they are cut to the union of the state
# and neighbor outlines (planar on lng/lat, as with the crop above).
sf_use_s2(FALSE)
map_land <- st_union(c(st_geometry(state_shapes), st_geometry(neighbor_shapes)))
river_shapes <- readRDS(here("data", "processed", "basemap", "rivers.rds")) |>
  st_intersection(map_land) |>
  suppressWarnings()

# Major lakes, from step 10 (which leaves out the Great Lakes, already holes in
# the land outlines), trimmed the same way, so no lake spills past a coast.
lake_shapes <- readRDS(here("data", "processed", "basemap", "lakes.rds")) |>
  st_intersection(map_land) |>
  suppressWarnings()
lake_shapes <- lake_shapes[!st_is_empty(lake_shapes), ]

# Rivers stop at a lake's shore and resume on the far side: the stretch inside
# each lake (Natural Earth's lake centerlines) is cut out with st_difference(),
# using the lake shapes exactly as the map draws them.
river_shapes <- st_difference(river_shapes, st_union(lake_shapes)) |>
  suppressWarnings()
river_shapes <- river_shapes[!st_is_empty(river_shapes), ]

# The Rio Grande where it is the Texas-Mexico border, marked `border = TRUE` so
# the app draws it a little thicker and stronger than other rivers
# (river_style$border_weight / border_opacity), standing in for the border
# line the map leaves out there.
# It is the river lines within 4 km of that border (close enough to keep
# nearly all of the Rio Grande, which wanders up to a few km from the Census
# line, while tributaries such as the Pecos and Devils River are cut within a
# few km of it), keeping only stretches longer than 10 km to drop those
# stubs. That stretch is then cut out of the other rivers (a 5 m buffer, so
# nothing is drawn twice) and added back as its own row.
rio_grande <- river_shapes |>
  st_intersection(st_transform(st_buffer(tx_mx_border, 4000), 4326)) |>
  suppressWarnings()
rio_grande_rank <- min(rio_grande$scalerank)
rio_grande <- rio_grande |>
  st_union() |>
  st_line_merge() |>
  st_cast("LINESTRING") |>
  suppressWarnings()
rio_grande <- st_union(rio_grande[as.numeric(st_length(st_transform(rio_grande, 5070))) > 10000])

river_shapes <- river_shapes |>
  st_difference(st_transform(st_buffer(st_transform(rio_grande, 5070), 5), 4326)) |>
  suppressWarnings() |>
  mutate(border = FALSE) |>
  rbind(st_sf(scalerank = rio_grande_rank, border = TRUE, geometry = rio_grande))
river_shapes <- river_shapes[!st_is_empty(river_shapes), ]
sf_use_s2(TRUE)

### shaded relief for the national map ---------------------------------------------
# Colour terrain under the national map's land, from Natural Earth's 1:10m
# "Natural Earth II with Shaded Relief" (public domain, ~1.85 km per pixel, an
# RGB GeoTIFF: land-cover tints under a hillshade), downloaded into
# data/raw/natural_earth/NE2_HR_LC_SR/. Not the "Drainages" version: its rivers
# are part of the image and would double step 10's river lines.
# The app lays this image over its near-white land polygons with a multiply
# blend (basemap_css() in app/R/mod_map.R), so it can only darken: on the land
# the image shows in its own colours, and white leaves what's beneath unchanged.
#   1. Crop to the same lng/lat box as neighbor_shapes, the land the map draws.
#   2. Set everything that isn't land (oceans, the Gulf, the Great Lakes, which
#      both shape layers cut out) to white in all three bands, so the relief
#      never tints water.
#   3. Project to Albers (EPSG:5070, the national map's CRS) at 2 km per pixel,
#      about one pixel per screen pixel at the map's opening zoom. terra
#      reprojects each band separately.
#   4. Save as a colour JPEG in app/www/basemap/, served at basemap/relief.jpg.
# relief_bounds holds the image's corners in EPSG:5070 metres (xmin, ymin,
# xmax, ymax). Unlike the rest of app_data it isn't lng/lat, because the app
# places it with Proj4Leaflet's imageOverlay, which takes projected corners.
relief_src <- here("data", "raw", "natural_earth", "NE2_HR_LC_SR", "NE2_HR_LC_SR.tif")
relief <- terra::crop(terra::rast(relief_src)[[1:3]], terra::ext(-140, -50, 12, 62))   # R, G, B

land <- terra::vect(st_sf(geometry = c(st_geometry(state_shapes), st_geometry(neighbor_shapes))))
relief <- terra::mask(relief, land, updatevalue = 255)

relief <- terra::project(relief, "EPSG:5070", res = 2000, method = "bilinear")
relief_bounds <- as.vector(terra::ext(relief))[c("xmin", "ymin", "xmax", "ymax")]

# The projected box's curved edges fall outside the source (NA): white, too.
# as.array() gives rows x columns x bands, the layout magick reads as RGB.
relief_px <- terra::as.array(relief)
relief_px[is.na(relief_px)] <- 255
relief_px <- pmin(pmax(relief_px, 0), 255) / 255

dir.create(here("app", "www", "basemap"), showWarnings = FALSE, recursive = TRUE)
magick::image_read(relief_px) |>
  magick::image_write(here("app", "www", "basemap", "relief.jpg"), format = "jpeg", quality = 85)

### tables ----------------------------------------------------------------------
# Population by MSA and year, for the national map, and the source of its year
# slider's range (1999-2024). pop_dev repeats each MSA-year's population on
# every land class row, so this keeps one row per MSA-year.
msa_pop_dev <- pop_dev |>
  distinct(MSA_GEOID, MSA, year, msa_pop)

dots <- dots |>
  st_transform(4326) |>
  select(MSA, change_cat)

### write -----------------------------------------------------------------------
dir.create(here("app", "data"), showWarnings = FALSE, recursive = TRUE)
saveRDS(
  list(
    msa_shapes  = msa_shapes,
    msa_centers = msa_centers,
    state_shapes = state_shapes,
    neighbor_shapes = neighbor_shapes,
    river_shapes = river_shapes,
    lake_shapes  = lake_shapes,
    border_lines = border_lines,
    relief_bounds = relief_bounds,   # EPSG:5070 metres, not lng/lat (see above)
    pop_dev     = pop_dev,
    msa_pop_dev = msa_pop_dev,
    dots        = dots,
    ppd         = ppd,
    lc_years    = lc_years
  ),
  here("app", "data", "app_data.rds")
)

### yearly land cover images ------------------------------------------------------
# Split each MSA's GIF into one JPEG per year, so the app's year slider can
# show any year (a GIF can only play through on its own).
# image_coalesce() turns each GIF frame into a complete picture (GIF frames
# may store only what changed since the previous one). Frame i is year
# lc_years[i], the order step 09 rendered them in; a GIF with a different
# number of frames is skipped with a warning rather than mislabelled.
# JPEG at quality 85 is ~210 KB a frame (~5 MB per MSA). Each MSA's folder is
# cleared first so no frame from an older run survives.
gifs <- here("output", "gifs", msa_shapes$gif_file)
missing <- !file.exists(gifs)
if (any(missing)) {
  warning("No GIF for: ", paste(msa_shapes$MSA[missing], collapse = "; "))
}

# Remove the thin light line along each image's edges.
# Step 09 draws every frame on a white background with the land cover ending
# exactly at the frame's edge, so the outermost pixels are only partly covered
# and white bleeds into them; after gifski shrinks the frame to 800 px this
# leaves a 1-pixel light line down the left and right edges (and in some MSAs
# along the top), plus a light seam where the map meets the grey ribbon. How
# visible it is depends on the land colour at that edge.
# Each of those lines is overwritten with its inner neighbour, so the image
# keeps its exact size and framing (it still lines up with the dot map).
# The map is the square at the top (as tall as the image is wide); the ribbon
# is below it, and the seam is that square's last row and the ribbon's first.
repair_frame_edges <- function(frame) {
  px    <- magick::image_data(frame, "rgb")   # raw array: channel x column x row
  w     <- dim(px)[2]
  map_h <- w
  map   <- seq_len(map_h)
  px[, 1, map] <- px[, 2, map]                # left edge
  px[, w, map] <- px[, w - 1, map]            # right edge
  px[, , 1]    <- px[, , 2]                   # top edge
  px[, , map_h]     <- px[, , map_h - 1]      # seam: last map row <- the map above it
  px[, , map_h + 1] <- px[, , map_h + 2]      # seam: first ribbon row <- the ribbon below it
  magick::image_read(px)
}

frames_root <- here("app", "www", "frames")
for (i in which(!missing)) {
  frames <- magick::image_coalesce(magick::image_read(gifs[i]))
  if (length(frames) != length(lc_years)) {
    warning(msa_shapes$MSA[i], ": GIF has ", length(frames), " frames, expected ",
            length(lc_years), " (", min(lc_years), "-", max(lc_years), "); skipped")
    next
  }
  out_dir <- file.path(frames_root, msa_shapes$frame_dir[i])
  unlink(out_dir, recursive = TRUE)
  dir.create(out_dir, recursive = TRUE)
  for (j in seq_along(lc_years)) {
    magick::image_write(repair_frame_edges(frames[j]), file.path(out_dir, paste0(lc_years[j], ".jpg")),
                        format = "jpeg", quality = 85)
  }
}

# The app used to show the GIFs themselves from app/www/gifs/. Remove that
# regenerable copy so it isn't deployed alongside the frames.
unlink(here("app", "www", "gifs"), recursive = TRUE)

# Check each GIF was drawn in the frame the app's dot map opens on.
# Step 09 writes the frame it drew each GIF in to <gif>_frame.csv; a GIF with
# no such file, or a different frame, predates the current msa_frame() rule
# and won't line up with the dot map beside it. Warn rather than stop, so the
# app still gets the GIFs there are; re-running 08 for those MSAs fixes it.
frames_now <- msa_frame(readRDS(here("data", "processed", "geographies", "msa_geom.rds")))
stale <- vapply(seq_len(nrow(msa_shapes)), function(i) {
  stamp <- sub("\\.gif$", "_frame.csv", gifs[i])
  if (missing[i] || !file.exists(stamp)) return(TRUE)
  drawn <- unlist(read.csv(stamp)[c("xmin", "ymin", "xmax", "ymax")])
  now   <- st_bbox(frames_now[frames_now$MSA == msa_shapes$MSA[i], ])[c("xmin", "ymin", "xmax", "ymax")]
  any(abs(drawn - now) > 1)   # metres
}, logical(1))
if (any(stale)) {
  warning(
    "These GIFs were not drawn in the current view frame and won't line up ",
    "with the dot map; re-run step 09 for: ",
    paste(msa_shapes$MSA[stale], collapse = "; ")
  )
}
