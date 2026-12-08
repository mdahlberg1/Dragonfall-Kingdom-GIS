###Packages
install.packages("sf")
library(sf)

install.packages("ggplot2")
library(ggplot2)

install.packages("elevatr")
library(elevatr)

install.packages("terra")
library(terra)

install.packages("tidyterra")
library(tidyterra)

install.packages("scales")
library(scales)

install.packages("osmdata")
library(osmdata)

install.packages("ggspatial")
library(ggspatial)

install.packages("rosm")
library(rosm)

install.packages("prettymapr")
library(prettymapr)

install.packages("ggimage")
library(ggimage)

install.packages("ragg")
library(ragg)


###Creating Colorado Springs Boundary
colorado_boundary <- st_read("data/Municipal_Boundaries.shp")

cos_boundary <- colorado_boundary[colorado_boundary$cityname == "Colorado Springs", ]


###Taking out the weird shapes
cos_parts <- st_cast(cos_boundary, "POLYGON")
cos_parts$area <- st_area(cos_parts)
cos_boundary_main <- cos_parts[which.max(cos_parts$area), ]

plot(st_geometry(cos_boundary_main))


###Trying a parchment look
ggplot()+
  geom_sf(
    data=cos_boundary_main,
    fill="#d8c39c",
    color="#5c4033",
    linewidth=1
  )+
  theme_void()+
  theme(
    plot.background=element_rect(fill="#efe0b7",color=NA)
  )



###Creating a DEM
dem <- get_elev_raster(
  locations=cos_boundary_main,
  z=11,
  clip="locations"
)



###I want to include mountains to the west so I'm creating a buffered version of COS
cos_mountains <- st_buffer(
  cos_boundary_main,
  dist=20000
)

dem_mountains <- get_elev_raster(
  locations=cos_mountains,
  z=11,
  clip="bbox"
)

plot(dem_mountains)




###DEM map including COS boundary as well as buffer around it
plot(st_geometry(cos_boundary_main),
     add=TRUE,
     border="red",
     lwd=2)




###Creating hillshade
dem_terra <- rast(dem_mountains)

slope <- terrain(
  dem_terra,
  v="slope"
)

aspect <- terrain(
  dem_terra,
  v="aspect"
)

hill <- shade(
  slope,
  aspect,
  angle=45,
  direction=315
)

plot(hill)





###Changing the color of the hillshade
plot(
  hill,
  col=gray.colors(100,start=0,end=1),
  legend=FALSE
)




###Creating fantasy terrain map
ggplot()+
  geom_spatraster(data=hill)+
  scale_fill_gradientn(
    colours=c(
      "#2e2e2e",
      "#6b665b",
      "#b5a37a",
      "#e6d7a8",
      "#ffffff"
    ),
    guide="none"
  )+
  theme_void()+
  theme(
    plot.background=
      element_rect(fill="#efe0b7",color=NA)
  )






#####Labeling
landmarks <- data.frame(
  name = c(
    "Dragon's Nest",
    "Silvercrest\nMountain",
    "Grand Commons",
    "Bramble\nCourt",
    "Enchanted\nHollow",
    "The Golden\nPrairie",
    "Order of the\nSilver Wings",
    "The Southern Marches"
  ),
  x = c(
    -11690000,  # Dragon's Nest
    -11687700,  # Silvercrest Mountain
    -11661000,  # Grand Commons
    -11661000,  # Bramble Court
    -11655000,  # Enchanted Hollow
    -11635000,  # Golden Prairie
    -11675000,  # Order of the Silver Wings
    -11659500   # Southern Marches (moved right)
  ),
  
  y = c(
    4708800,    # Dragon's Nest
    4693000,    # Silvercrest Mountain
    4693500,    # Grand Commons (near bottom inside boundary)
    4711000,    # Bramble Court (top inside boundary)
    4723400,    # Enchanted Hollow (lower)
    4705000,    # Golden Prairie
    4719000,    # Order of the Silver Wings (slightly lower)
    4678000     # Southern Marches
  )
)


####Adding a data frame of icons
icons <- data.frame(
  x = c(
    -11689000,  # Dragon
    -11687500,  # Mountain
    -11661000,  # Grand Commons
    -11661000,  # Bramble Court
    -11655000,  # Enchanted Hollow
    -11635000,  # Golden Prairie
    -11675000,  # Silver Wings
    -11659500   # Southern Marches
  ),
  
  y = c(
    4712500,    # Dragon
    4697500,    # Mountain
    4697000,    # Grand Commons
    4714950,    # Bramble Court
    4728000,    # Enchanted Hollow
    4709800,    # Golden Prairie
    4724000,    # Silver Wings
    4681500     # Southern Marches
  ),
  
  symbol = c(
    "🐉",
    "⛰",
    "🏰",
    "♜",
    "🌲",
    "🌾",
    "✈",
    "⚔"
  )
)




###Adding legend
xmin <- terra::xmin(hill); xmax <- terra::xmax(hill)
ymin <- terra::ymin(hill); ymax <- terra::ymax(hill)
w <- xmax - xmin
h <- ymax - ymin


legend_df <- data.frame(
  symbol = icons$symbol,
  real = c("Cave of the Winds",    # Dragon
           "Pikes Peak",           # Mountain
           "Downtown",             # Grand Commons
           "Briargate",            # Bramble Court
           "Black Forest",         # Enchanted Hollow
           "Falcon",               # Golden Prairie
           "Air Force Academy",    # Silver Wings
           "Security/Widefield")   # Southern Marches
)

n        <- nrow(legend_df)
row_h    <- 0.030 * h
box_x0   <- xmin + 0.04 * w
box_x1   <- box_x0 + 0.27 * w
box_y0   <- ymin + 0.01 * h
title_h  <- 0.05 * h
box_y1   <- box_y0 + n * row_h + title_h + 0.01 * h

legend_df$y      <- box_y1 - title_h - 0.01 * h - (seq_len(n) - 0.5) * row_h
legend_df$x_icon <- box_x0 + 0.03 * w
legend_df$x_text <- box_x0 + 0.06 * w


###Fantasy reference map
fantasy_ref_map <- ggplot() +
  geom_spatraster(data = hill, alpha = 0.9) +
  scale_fill_gradientn(
    colours = c("#6b665b", "#a89f87", "#d7c8a2", "#f3ead3"),
    guide = "none"
  ) +
  geom_sf(
    data = cos_boundary_main,
    fill = NA,
    color = "darkred",
    linewidth = 0.8
  ) +
  theme_void() +
  theme(
    plot.background = element_rect(fill = "#6b665b", color = NA)
  ) +
  annotate(
    "text",
    x = -11661931, y = 4740000,
    label = "DRAGONFALL KINGDOM",
    size = 10, fontface = "bold", family = "serif",
    color = "#102540"
  ) +
  geom_label(
    data = landmarks,
    aes(x = x, y = y, label = name),
    family = "serif", fontface = "italic", size = 4,
    color = "#f7e8c4", fill = "#1f3b5b", label.size = 0
  ) +
  
  # MAP ICONS (uses the icons data frame)
  geom_text(
    data = icons,
    aes(x = x, y = y, label = symbol),
    size = 8
  ) +
  
  # LEGEND: background first
  annotate(
    "rect",
    xmin = box_x0, xmax = box_x1, ymin = box_y0, ymax = box_y1,
    fill = "#f3ead3", color = "#102540", linewidth = 0.6
  ) +
  # LEGEND: title
  annotate(
    "text",
    x = (box_x0 + box_x1) / 2, y = box_y1 - title_h / 2,
    label = "REAL-WORLD NAMES",
    family = "serif", fontface = "bold", size = 4.2,
    color = "#102540"
  ) +
  # LEGEND: icons (uses the legend_df data frame)
  geom_text(
    data = legend_df,
    aes(x = x_icon, y = y, label = symbol),
    size = 5
  ) +
  # LEGEND: real names
  geom_text(
    data = legend_df,
    aes(x = x_text, y = y, label = real),
    family = "serif", fontface = "italic", size = 3.8,
    color = "#102540", hjust = 0
  ) +
  
  annotation_scale(
    location = "br",
    width_hint = 0.15,
    pad_x = unit(3.0, "cm"),
    pad_y = unit(1.2, "cm")
  ) +
  annotation_north_arrow(
    location = "br",
    pad_x = unit(1.0, "cm"),
    pad_y = unit(1.0, "cm"),
    height = unit(1.2, "cm"),
    width = unit(1.2, "cm"),
    style = north_arrow_fancy_orienteering(
      fill = c("#102540", "#e5d7b1"),
      line_col = "#102540"
    )
  )
  
  

fantasy_ref_map

pdf("plot/fantasy_reference_map_finished.pdf")
print(fantasy_ref_map)
dev.off()




ggsave(
  filename = "dragonfall_map.png",
  plot     = fantasy_ref_map,
  device   = ragg::agg_png,
  width    = 10,
  height   = 11,
  units    = "in",
  dpi      = 300
)




###Creating before map of COS
regular_cos <- ggplot() +
  annotation_map_tile(type = "thunderforestlandscape") +
  geom_sf(
    data = cos_boundary_main,
    fill = NA,
    color = "red",
    linewidth = 1
  ) +
  coord_sf()+
  theme_void()+
  labs(
    title = "Colorado Springs, Colorado"
  )+
  annotation_scale(
    location = "bl",
    width_hint = 0.25
  )+
annotation_north_arrow(
  location = "tr",
  which_north = "true",
style = north_arrow_orienteering()
)+ 
  theme(
    plot.title = element_text(
      hjust = 0.5,
      face = "bold",
      size = 20
    )
  )

print(regular_cos)


pdf("plot/regular_cos.pdf")
print(regular_cos)
dev.off()

print(regular_cos)







###Creating the Adventurer Fun Index
###Transforming the boundary to WGS84
cos_boundary_wgs84 <- st_transform(
  cos_boundary_main,
  4326
)


bbox_cos <- st_bbox(cos_boundary_wgs84)

bbox_cos



###Bars

set_overpass_url(
  "https://overpass-api.de/api/interpreter"
)



taverns <- opq(bbox = bbox_cos) |>
  add_osm_feature(
    key = "amenity",
    value = "bar"
  ) |>
  osmdata_sf()

tavern_points <- taverns$osm_points

###Taking out the NA values
tavern_points <- tavern_points[!is.na(tavern_points$name), ]



###Coffee shops
####Had to do all points first
All <- opq(bbox = bbox_cos) |>
  add_osm_feature(
    key = "amenity"
  ) |>
  osmdata_sf()

all_points <- All$osm_points

View(all_points)

table(all_points$amenity)

###Now extracting coffee shops
coffee_rows <- which(all_points$amenity == "cafe")

length(coffee_rows)

coffee_points <- all_points[coffee_rows, ]

coffee_points <- coffee_points[
  !is.na(coffee_points$name),
]

###Parks
parks <- opq(bbox = bbox_cos) |>
  add_osm_feature(
    key = "leisure",
    value = "park"
  ) |>
  osmdata_sf()

names(parks)

nrow(parks$osm_polygons)

nrow(parks$osm_multipolygons)

park_areas <- parks$osm_polygons

park_points <- st_centroid(park_areas)

nrow(park_points)



###Map of all 
adventurer_points <- ggplot() +
  geom_sf(
    data = cos_boundary_wgs84,
    fill = NA,
    color = "black"
  ) +
  
  geom_sf(
    data = park_points,
    color = "forestgreen",
    size = 1
  ) +
  
  geom_sf(
    data = coffee_points,
    color = "navy",
    size = 2
  ) +
  
  geom_sf(
    data = tavern_points,
    color = "darkred",
    size = 2
  )


print(adventurer_points)

pdf("plot/adventurer_points.pdf")
print(adventurer_points)
dev.off()


###Density map
###Combining points
park_points$score <- 1
coffee_points$score <- 8
tavern_points$score <- 12

parks_small <- park_points[, c("score")]
coffee_small <- coffee_points[, c("score")]
taverns_small <- tavern_points[, c("score")]

adventurer_points <- rbind(
  parks_small,
  coffee_small,
  taverns_small
  
  
)

###Creating a raster
density_rast <- rast(
  ext(vect(adventurer_points)),
  resolution = 0.001
)



crs(density_rast) <- crs(vect(adventurer_points))




###Adding points, 
density_raw <- rasterize(
  vect(adventurer_points),
  density_rast,
  field = "score",
  fun = "sum",
  background = 0
)




density_smooth <- focal(
  density_raw,
  w = matrix(1, 5, 5),
  fun = sum,
  na.policy = "omit"
)





####Troubleshooting
dim(density_rast)

global(density_raw, c("min", "max"))


density_log <- log1p(density_smooth)

plot(
  density_log,
  col = c(
    "#f3ead3",
    "#d7c8a2",
    "#8f8265",
    "#3e3a34"
  )
)

geom_spatraster(data = density_log)





###MAP
plot(
  density_log,
  col = colorRampPalette(
    c(
      "#f3ead3",
      "#d7c8a2",
      "#8f8265",
      "#3e3a34"
    )
  )(100),
  axes = FALSE,
  box = FALSE,
  legend = TRUE,
  main = "Adventurer Fun Index: Taverns, Cafes, and Public Commons"
)

plot(
  st_geometry(cos_boundary_wgs84),
  add = TRUE,
  border = "#102540",
  lwd = 2
)+
  text(
    x = -104.65,
    y = 38.75,
    labels = "N\n↑",
    cex = 1.5,
    font = 2
  )+
  segments(
    x0 = -104.90,
    y0 = 38.73,
    x1 = -104.85,
    y1 = 38.73,
    lwd = 3
  )

text(
  x = -104.875,
  y = 38.725,
  labels = "5 km"
)


###Updating the colors in the map and some other things
rng <- unname(unlist(global(density_log, c("min", "max"), na.rm = TRUE)))

fun_index_map <- ggplot() +
  geom_spatraster(data = density_log, aes(fill = after_stat(value))) +
  scale_fill_gradientn(
    colours = c("#f3ead3", "#9fd8cb", "#2a9d8f", "#5b3f8c"),
    breaks  = rng,
    labels  = c("Low", "High"),
    name    = "Fun score",
    na.value = "transparent",
    guide   = guide_colorbar(ticks = FALSE)
  ) +
  geom_sf(
    data = cos_boundary_wgs84,
    fill = NA,
    color = "#102540",
    linewidth = 0.8
  ) +
  annotation_scale(
    location = "bl",
    width_hint = 0.2,
    text_col = "black",
    bar_cols = c("black", "white"),
    line_col = "black"
  ) +
  annotation_north_arrow(
    location = "br",
    pad_x = unit(-1.8, "cm"),   # negative = move right, toward the legend
    pad_y = unit(-0.2, "cm"),   # lower = moves the arrow down
    height = unit(1.2, "cm"),
    width = unit(1.2, "cm"),
    style = north_arrow_fancy_orienteering(
      fill = c("black", "white"),
      line_col = "black",
      text_col = "black"
    )
  ) +
  coord_sf(clip = "off") +
  labs(title = "Adventurer Fun Index: Taverns, Cafes, and Public Commons") +
  theme_void() +
  theme(
    plot.background = element_rect(fill = "#a89f87", color = NA),
    plot.title.position = "plot",
    plot.title = element_text(color = "#1f3b5b", face = "bold", size = 16,
                              hjust = 0.5, margin = margin(t = 20, b = 10)),
    legend.title  = element_text(color = "#1f3b5b", face = "bold"),
    legend.text   = element_text(color = "#1f3b5b", size = 12),
    legend.key.height = unit(2.5, "cm")
  )

fun_index_map


###Adventurer fun index
fun_vals <- terra::values(density_log, na.rm = TRUE)[, 1]
fun_df   <- data.frame(value = fun_vals)

# most cells are 0 (nothing nearby), which would dwarf every other bar,
# so keep only cells that have some score
fun_df <- fun_df[fun_df$value > 0, , drop = FALSE]

rng <- range(fun_df$value)

fun_hist <- ggplot(fun_df, aes(x = value)) +
  geom_histogram(
    aes(fill = after_stat(x)),
    binwidth = 0.25,
    color = "#a89f87",
    linewidth = 0.3
  ) +
  scale_fill_gradientn(
    colours = c("#f3ead3", "#9fd8cb", "#2a9d8f", "#5b3f8c"),
    limits  = rng,
    guide   = "none"
  ) +
  labs(
    title = "How Fun Is the City? Distribution of Fun Scores",
    x = "Fun score (low to high, log scale)",
    y = "Number of grid cells"
  ) +
  theme_minimal() +
  theme(
    plot.background  = element_rect(fill = "#a89f87", color = NA),
    panel.background = element_rect(fill = "#f3ead3", color = NA),
    panel.grid       = element_blank(),
    plot.title = element_text(color = "#1f3b5b", face = "bold",
                              size = 16, hjust = 0.5),
    axis.title = element_text(color = "#1f3b5b", face = "bold"),
    axis.text  = element_text(color = "#1f3b5b", size = 11)
  )

fun_hist











###Troubleshooting

cols <- c("#f3ead3", "#9fd8cb", "#2a9d8f", "#5b3f8c")

# Hand-drawn legend: position and image
bb <- sf::st_bbox(cos_boundary_wgs84)
dx <- unname(bb["xmax"] - bb["xmin"])
dy <- unname(bb["ymax"] - bb["ymin"])

bar_img <- grid::rasterGrob(
  matrix(rev(grDevices::colorRampPalette(cols)(100)), ncol = 1),
  interpolate = TRUE
)

bx0 <- unname(bb["xmax"]) + 0.03 * dx
bx1 <- bx0 + 0.025 * dx
by0 <- unname(bb["ymin"]) + 0.35 * dy
by1 <- unname(bb["ymin"]) + 0.65 * dy

fun_index_map <- ggplot() +
  geom_spatraster(data = density_log, aes(fill = after_stat(value))) +
  scale_fill_gradientn(
    colours  = cols,
    na.value = "transparent",
    guide    = "none"
  ) +
  geom_sf(
    data = cos_boundary_wgs84,
    fill = NA, color = "#102540", linewidth = 0.8
  ) +
  annotation_custom(bar_img, xmin = bx0, xmax = bx1, ymin = by0, ymax = by1) +
  annotate("text", x = bx0, y = by1 + 0.03 * dy, label = "Fun score",
           hjust = 0, fontface = "bold", colour = "#1f3b5b", size = 4.5) +
  annotate("text", x = bx1 + 0.01 * dx, y = by1, label = "High",
           hjust = 0, colour = "#1f3b5b", size = 4) +
  annotate("text", x = bx1 + 0.01 * dx, y = by0, label = "Low",
           hjust = 0, colour = "#1f3b5b", size = 4) +
  annotation_scale(
    location = "bl", width_hint = 0.2,
    text_col = "black", bar_cols = c("black", "white"), line_col = "black"
  ) +
  annotation_north_arrow(
    location = "br",
    pad_x = unit(-1.8, "cm"), pad_y = unit(-0.2, "cm"),
    height = unit(1.2, "cm"), width = unit(1.2, "cm"),
    style = north_arrow_fancy_orienteering(
      fill = c("black", "white"), line_col = "black", text_col = "black"
    )
  ) +
  coord_sf(clip = "off") +
  labs(title = "Adventurer Fun Index: Taverns, Cafes, and Public Commons") +
  theme_void() +
  theme(
    legend.position = "none",
    plot.background = element_rect(fill = "#a89f87", color = NA),
    plot.title.position = "plot",
    plot.title = element_text(color = "#1f3b5b", face = "bold", size = 16,
                              hjust = 0.5, margin = margin(t = 20, b = 10))
  )

fun_index_map







fun_vals <- terra::values(density_log, na.rm = TRUE)[, 1]
fun_df   <- data.frame(value = fun_vals)

# most cells are 0 (nothing nearby), which would dwarf every other bar,
# so keep only cells that have some score
fun_df <- fun_df[fun_df$value > 0, , drop = FALSE]

rng <- range(fun_df$value)

fun_hist <- ggplot(fun_df, aes(x = value)) +
  geom_histogram(
    aes(fill = after_stat(x)),
    binwidth = 0.25,
    color = "#a89f87",
    linewidth = 0.3
  ) +
  scale_fill_gradientn(
    colours = c("#f3ead3", "#9fd8cb", "#2a9d8f", "#5b3f8c"),
    limits  = rng,
    guide   = "none"
  ) +
  labs(
    title = "Adventurer Opportunities Across Dragonfall Kingdom",
    x = "Fun score",
    y = "Number of grid cells"
  ) +
  coord_cartesian(
    xlim = c(1.75, 3.25),
    ylim=c(0, 1600)
  ) +
  theme_minimal() +
  theme(
    plot.background  = element_rect(fill = "#a89f87", color = NA),
    panel.background = element_rect(fill = "#f3ead3", color = NA),
    panel.grid       = element_blank(),
    plot.title = element_text(color = "#1f3b5b", face = "bold",
                              size = 16, hjust = 0.5),
    axis.title = element_text(color = "#1f3b5b", face = "bold"),
    axis.text  = element_text(color = "#1f3b5b", size = 11)
  )

fun_hist








###Taverns to Inns analysis
# Get Colorado Springs boundary for OSM query
cs_bbox <- getbb("Colorado Springs, Colorado, USA")

# Download hotels
hotels_osm <- opq(bbox = cs_bbox) %>%
  add_osm_feature(
    key = "tourism",
    value = "hotel"
  ) %>%
  osmdata_sf()



# Hotel points
hotel_points <- hotels_osm$osm_points[
  !is.na(hotels_osm$osm_points$tourism) &
    hotels_osm$osm_points$tourism == "hotel",
]

# Hotel polygons converted to points
hotel_polygons <- hotels_osm$osm_polygons

hotel_centroids <- st_point_on_surface(hotel_polygons)

# Keep geometry only and combine
hotel_points <- hotel_points["geometry"]
hotel_centroids <- hotel_centroids["geometry"]

hotels <- rbind(
  hotel_points,
  hotel_centroids
)




plot(st_geometry(hotels))


plot(st_geometry(cos_boundary_wgs84),
     col = "#f3ead3",
     border = "#3e3a34",
     main = "Inns of Dragonfall Kingdom")

plot(st_geometry(hotels),
     col = "#8f8265",
     pch = 19,
     cex = 0.6,
     add = TRUE)

# Keep only hotels within Colorado Springs
# Repair Colorado Springs boundary
cos_boundary_fixed <- st_make_valid(cos_boundary_wgs84)

# Keep only hotels within Colorado Springs
hotels_cs <- st_filter(
  hotels,
  cos_boundary_fixed
)

# Check how many hotels remain
nrow(hotels_cs)



# Match tavern coordinates to hotels
taverns <- st_transform(
  tavern_points,
  st_crs(hotels_cs)
)

# Keep only taverns within Colorado Springs
taverns_cs <- st_filter(
  taverns,
  cos_boundary_fixed
)

# Count taverns
nrow(taverns_cs)



# Convert to a projected coordinate system (meters)
hotels_m <- st_transform(hotels_cs, 32613)
taverns_m <- st_transform(taverns_cs, 32613)

# Find the nearest hotel to each tavern
nearest_hotel <- st_nearest_feature(
  taverns_m,
  hotels_m
)

# Calculate distance to nearest hotel in meters
taverns_m$distance_m <- as.numeric(
  st_distance(
    taverns_m,
    hotels_m[nearest_hotel, ],
    by_element = TRUE
  )
)


taverns_m$journey <- cut(
  taverns_m$distance_m,
  breaks = c(-Inf, 500, 1000, Inf),
  labels = c(
    "A Short Stumble Home",
    "A Moonlit Wander",
    "A Long Journey to Bed"
  )
)

table(taverns_m$journey)



ggplot() +
  
  # Colorado Springs boundary
  geom_sf(
    data = cos_boundary_fixed,
    fill = "#f3ead3",
    color = "#3e3a34",
    linewidth = 0.4
  ) +
  
  # Taverns: larger colored circles
  geom_sf(
    data = taverns_m,
    aes(fill = journey),
    shape = 21,
    color = "#3e3a34",
    size = 3,
    stroke = 0.4
  ) +
  
  # Inns: small dark blue squares
  geom_sf(
    data = hotels_m,
    shape = 15,
    color = "#344e5c",
    size = 1.2,
    alpha = 0.7
  ) +
  
  scale_fill_manual(
    values = c(
      "A Short Stumble Home" = "#527a55",
      "A Moonlit Wander" = "#c49a45",
      "A Long Journey to Bed" = "#a34a3a"
    ),
    name = "Journey to the Nearest Inn"
  ) +
  
  guides(
    fill = guide_legend(
      nrow = 3,
      byrow = TRUE
    )
  ) +
  
  labs(
    title = "Last Call in Dragonfall",
    subtitle = "The Journey from Tavern to Inn",
    caption = "Straight-line distance to nearest hotel | OpenStreetMap data"
  ) +
  
  theme_void() +
  
  theme(
    plot.title = element_text(
      size = 18,
      face = "bold",
      color = "#3e3a34"
    ),
    plot.subtitle = element_text(
      size = 12,
      color = "#8f8265"
    ),
    legend.position = "bottom",
    legend.title = element_text(
      face = "bold",
      color = "#3e3a34"
    ),
    plot.caption = element_text(
      size = 8,
      color = "#8f8265"
    )
  )
















# MAP 1: INNS OF DRAGONFALL KINGDOM

inn_map <- ggplot() +
  
  # Colorado Springs boundary
  geom_sf(
    data = cos_boundary_fixed,
    fill = "#f3ead3",
    color = "#3e3a34",
    linewidth = 0.4
  ) +
  
  # Inn locations
  geom_sf(
    data = hotels_cs,
    shape = 15,
    color = "#344e5c",
    size = 2
  ) +
  
  # Scale bar - bottom left
  annotation_scale(
    location = "bl",
    width_hint = 0.25,
    pad_x = unit(0.5, "cm"),
    pad_y = unit(0.5, "cm"),
    text_col = "#FFFFFF"
  ) +
  
  # North arrow - bottom right
  annotation_north_arrow(
    location = "br",
    which_north = "true",
    pad_x = unit(0.5, "cm"),
    pad_y = unit(0.5, "cm"),
    style = north_arrow_fancy_orienteering(
      fill = c("#3e3a34", "#FFFFFF"),
      line_col = "#3e3a34"
    )
  ) +
  
  labs(
    title = "Inns of Dragonfall Kingdom",
    subtitle = "Where Adventurers Rest Their Weary Heads",
    caption = "Hotel locations | OpenStreetMap data"
  ) +
  
  theme_void() +
  
  theme(
    # Brown background
    plot.background = element_rect(
      fill = "#A9A38B",
      color = NA
    ),
    
    panel.background = element_rect(
      fill = "#A9A38B",
      color = NA
    ),
    
    # Centered blue title
    plot.title = element_text(
      size = 18,
      face = "bold",
      color = "#1f3b5b",
      hjust = 0.5
    ),
    
    # Centered white subtitle
    plot.subtitle = element_text(
      size = 11,
      color = "#FFFFFF",
      hjust = 0.5
    ),
    
    # No legend
    legend.position = "none",
    
    # Caption
    plot.caption = element_text(
      size = 8,
      color = "#3e3a34"
    )
  )

# Display map
print(inn_map)







# MAP 2: LAST CALL IN DRAGONFALL

tavern_map <- ggplot() +
  
  # Colorado Springs boundary
  geom_sf(
    data = cos_boundary_fixed,
    fill = "#f3ead3",
    color = "#3e3a34",
    linewidth = 0.4
  ) +
  
  # Taverns classified by distance to nearest inn
  geom_sf(
    data = taverns_m,
    aes(fill = journey),
    shape = 21,
    color = "#3e3a34",
    size = 3,
    stroke = 0.4
  ) +
  
  # Fantasy color scheme
  scale_fill_manual(
    values = c(
      "A Short Stumble Home" = "#527a55",
      "A Moonlit Wander" = "#c49a45",
      "A Long Journey to Bed" = "#a34a3a"
    ),
    name = "Journey to the Nearest Inn"
  ) +
  
  # Scale bar - bottom left
  annotation_scale(
    location = "bl",
    width_hint = 0.25,
    pad_x = unit(0.5, "cm"),
    pad_y = unit(0.5, "cm"),
    text_col = "#FFFFFF"
  ) +
  
  # North arrow - bottom right
  annotation_north_arrow(
    location = "br",
    which_north = "true",
    pad_x = unit(0.5, "cm"),
    pad_y = unit(0.5, "cm"),
    style = north_arrow_fancy_orienteering(
      fill = c("#3e3a34", "#FFFFFF"),
      line_col = "#3e3a34"
    )
  ) +
  
  # Titles and caption
  labs(
    title = "Last Call in Dragonfall",
    subtitle = "The Journey from Tavern to Inn",
    caption = "Straight-line distance to nearest hotel | OpenStreetMap data"
  ) +
  
  theme_void() +
  
  theme(
    # Brown background
    plot.background = element_rect(
      fill = "#A9A38B",
      color = NA
    ),
    
    panel.background = element_rect(
      fill = "#A9A38B",
      color = NA
    ),
    
    # Centered blue title
    plot.title = element_text(
      size = 18,
      face = "bold",
      color = "#1f3b5b",
      hjust = 0.5
    ),
    
    # Centered white subtitle
    plot.subtitle = element_text(
      size = 11,
      color = "#FFFFFF",
      hjust = 0.5
    ),
    
    # Legend
    legend.position = "bottom",
    
    legend.direction = "vertical",
    
    legend.title = element_text(
      face = "bold",
      color = "#1f3b5b",
      size = 11,
      hjust = 0.5
    ),
    
    legend.text = element_text(
      color = "#FFFFFF",
      size = 10
    ),
    
    # Add a border around the legend
    legend.background = element_rect(
      fill = "#A9A38B",
      color = "#3e3a34",
      linewidth = 0.7
    ),
    
    # Add space inside the legend box
    legend.margin = margin(
      t = 8,
      r = 12,
      b = 8,
      l = 12
    ),
    
    # Reduce space between map and legend
    legend.box.spacing = unit(0.1, "cm"),
    
    # Caption
    plot.caption = element_text(
      size = 8,
      color = "#3e3a34",
      margin = margin(t = 10)
    )
    
  ) +  # This closes theme()
  
  # Arrange legend vertically
  guides(
    fill = guide_legend(
      nrow = 3,
      byrow = TRUE,
      title.position = "top",
      title.hjust = 0.5
    )
  )

# Display map
print(tavern_map)