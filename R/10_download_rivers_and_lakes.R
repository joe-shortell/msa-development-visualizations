library(sf)
library(dplyr)
library(here)

### major rivers for the national basemap -----------------------------------------
# (Major lakes follow in the section below; both feed step 11.)
# Lines for the national map's major rivers, drawn over its grey land.
# tigris only offers rivers county by county at street-map detail (TIGER linear
# water), with nothing marking which are major, so this uses Natural Earth's
# 1:10m "rivers and lake centerlines" (public domain), the same source as the
# basemap's relief and its Canada/Mexico outlines. Natural Earth generalizes
# it for small-scale maps and ranks every segment by size (scalerank: 0 = the
# largest, higher = smaller), so "major" is one cutoff.
#   1. Keep segments ranked river_max_rank or larger. At 6 that is the Mississippi,
#      Missouri, Ohio, Columbia, Colorado and Rio Grande down to the Hudson,
#      Potomac, Chattahoochee and Willamette, which run through several of the
#      30 MSAs. 7 would add the Susquehanna, Platte, Red, Yellowstone and others.
#      Lake centerlines (a river's course through a lake or reservoir) are kept,
#      so rivers don't break at reservoirs the map doesn't draw; step 11 trims
#      away whatever falls on the map's water (the Great Lakes, the coast).
#   2. Crop to the same lng/lat box as step 11's neighbor_shapes, the land the
#      map draws.
#   3. Merge the segments of each rank into one shape (the app styles rivers by
#      rank only, so names aren't needed), and simplify in Albers to 250 m, about
#      two pixels at the national map's closest zoom (128 m per pixel).
# Output: data/processed/basemap/rivers.rds, one row per rank (scalerank,
# geometry), in lng/lat. Step 11 trims it to land and adds it to app_data.

river_max_rank <- 8

rivers <- rnaturalearth::ne_download(
  scale = 10, type = "rivers_lake_centerlines", category = "physical", returnclass = "sf"
) |>
  filter(scalerank <= river_max_rank) |>
  select(scalerank)

sf_use_s2(FALSE)                       # planar crop on lng/lat is fine at this scale
rivers <- suppressWarnings(
  st_crop(rivers, xmin = -140, ymin = 12, xmax = -50, ymax = 62)
)
sf_use_s2(TRUE)

rivers <- rivers |>
  st_transform(5070) |>
  group_by(scalerank) |>
  summarise(.groups = "drop") |>
  st_line_merge() |>
  st_simplify(dTolerance = 250) |>
  st_transform(4326)

dir.create(here("data", "processed", "basemap"), showWarnings = FALSE, recursive = TRUE)
saveRDS(rivers, here("data", "processed", "basemap", "rivers.rds"))

### major lakes for the national basemap ------------------------------------------
# Unlabelled polygons for the national map's major inland lakes and reservoirs,
# filled in the same water colour as the oceans. Natural Earth's 1:10m "lakes"
# layer, which ranks lakes by size like the rivers.
#   1. Keep lakes ranked lake_max_rank or larger. At 6 that is the Great Salt
#      Lake and Okeechobee (rank 1) through Champlain, the Salton Sea and Tahoe
#      (3), Powell, Mead, Flathead and Yellowstone (4), the big Missouri
#      reservoirs, Pyramid and Utah Lake (5), down to Kentucky Lake, Shasta and
#      Upper Klamath (6).
#   2. Drop the Great Lakes and their bays (great_lakes_parts). The map already
#      shows them as holes in the land outlines, and Natural Earth's 1:10m
#      shorelines don't match those outlines exactly, so the land trim in step
#      10 alone would leave slivers of them along every shore.
#   3. Repair any invalid rings (st_make_valid()), then crop to the same box as
#      the rivers.
#   4. Merge each rank into one shape and simplify in Albers to 250 m, as for
#      the rivers.
# Output: data/processed/basemap/lakes.rds, one row per rank (scalerank,
# geometry), in lng/lat. Step 11 trims it to land and adds it to app_data.

lake_max_rank <- 6
great_lakes_parts <- c(
  "Lake Superior", "Lake Michigan", "Lake Huron", "Lake Erie", "Lake Ontario",
  "Georgian Bay", "North Channel", "Saginaw Bay", "Whitefish Bay", "St. Marys River"
)

lakes <- rnaturalearth::ne_download(
  scale = 10, type = "lakes", category = "physical", returnclass = "sf"
) |>
  filter(scalerank <= lake_max_rank, !name %in% great_lakes_parts) |>
  select(scalerank)

sf_use_s2(FALSE)
lakes <- suppressWarnings(
  st_crop(st_make_valid(lakes), xmin = -140, ymin = 12, xmax = -50, ymax = 62)
)
sf_use_s2(TRUE)

lakes <- lakes |>
  st_transform(5070) |>
  group_by(scalerank) |>
  summarise(.groups = "drop") |>
  st_simplify(dTolerance = 250) |>
  st_transform(4326)

saveRDS(lakes, here("data", "processed", "basemap", "lakes.rds"))
