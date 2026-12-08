#=====Install and load libraries ===========
install.packages("sf")
install.packages('ggplot2')
install.packages("data.table")
install.packages("tmap")
install.packages("dplyr")
install.packages("patchwork")
library('sf')
library("ggplot2")
library('data.table')
library("tmap")
library("dplyr")
library("patchwork")

#======================Getting shapefiles and tables/other data==================
ColSpr_Elev_data <- read.csv('data/Elev_Contour.dbf')
ColSpr_Elev <- st_read('data/Elev_Contour.shp')
USA_county <- read_sf('data/tl_2026_us_county/tl_2026_us_county.shx')
cosp <- read_sf('data/VECTOR_Colorado_Springs_CO_7_5_Min_Shape/Shape/CellGrid_7_5Minute.shp')
ColSprBound <- read_sf('data/Municipal_Boundaries.shp')


#read data into variables
El_paso <- read.csv('data/County_Boundary.csv')
El_paso_SHP <- st_read('data/County_Boundary/County_Boundary.shp')
Roads <- st_read("data/tl_2026_08041_roads/tl_2026_08041_roads.shp")
Roads_CVS <- st_read("data/tl_2026_08041_roads/tl_2026_08041_roads.shp")
Waterarea <-st_read("data/tl_2026_08041_areawater/tl_2026_08041_areawater.shp")
Waterline <-st_read("data/tl_2026_08041_linearwater/tl_2026_08041_linearwater.shp")

#=================Map 1 Code Dragons===========================================
#looking and filtering datasets
View(ColSpr_Elev)
ELPASO <-USA_county %>% filter(STATEFP == '08',NAME == 'El Paso')
View(ELPASO)

#map of contour lines
sf_map_CSE <- ggplot(ColSpr_Elev) + 
  geom_sf(fill = "white", color = "black", linewidth = 0.3) +
  theme_void()
sf_map_CSE

#map of el paso border
sf_map_ELPASO <- ggplot(ELPASO)+ 
  geom_sf(fill = "white", color = "black", linewidth = 0.3) +
  theme_void()
sf_map_ELPASO

#map of 7 by 5 grid
sf_map_cosp <- ggplot(cosp) + 
  geom_sf(fill = "white", color = "black", linewidth = 0.3) +
  theme_void()
sf_map_cosp

#7 by 5 and elvation map not working
sf_map_combined <- ggplot() +
  geom_sf(data = cosp, fill = "white", color = "black", linewidth = 0.3) +
  geom_sf(data = ColSpr_Elev, fill = "white", color = "red", linewidth = 0.3) +
  theme_void()
# Display the combined map
sf_map_combined


#worksssssss
ColSpr_Elev$CONTOURELE <- as.numeric(ColSpr_Elev$CONTOURELE)

# Distribution of the elevation in table
ColSpr_Elev %>%
  ggplot(aes(x = CONTOURELE)) +
  geom_histogram(bins = 20, fill = "#69b3a2", color = "white")
#Plot elevation as set of reds
my_colors <- brewer.pal(9, "Reds")
my_colors <- colorRampPalette(my_colors)(10)
class_of_county <- cut(ColSpr_Elev$CONTOURELE,10)
my_colors <-my_colors[as.numeric(class_of_county)]
plot(st_geometry(ColSpr_Elev), xlim = c(-104.875,-104.750), ylim = c(38.750,38.875), col = my_colors)

#======================start of Dragon Threat index, first elevation==========
# Define colors for next map
my_colors1<- terrain.colors(length(ColSpr_Elev$CONTOURELE))
# Plot using sf geometry
plot(
  st_geometry(ColSpr_Elev),
  xlim = c(-104.875, -104.750),
  ylim = c(38.750, 38.875),
  col  = my_colors1,
  main = "Colorado Springs Elevation Map",
)

box()
axis(1)
axis(2)

#different map colors
elev_colors <- c(
  "#006400",  # dark green (low)
  "#7FFF00",  # light green
  "#FFD700",  # gold/yellow
  "#FF4500",  # brown
  "#FF0000"   # white (high)
)
ColSpr_Elev <- st_transform(ColSpr_Elev, 4326)  # WGS84

# Plot with limits
plot(st_geometry(ColSpr_Elev),
     xlim = c(-104.875, -104.75),
     ylim = c(38.75, 38.85),
     col = elev_colors
)

#Convert elevation field to numeric
ColSpr_Elev$CONTOURELE <- as.numeric(ColSpr_Elev$CONTOURELE)
#Filter elevations above 6500 feet
Elev_above6500 <- ColSpr_Elev %>%
  filter(CONTOURELE > 6500)
#View the filtered dataset
View(Elev_above6500)
Elev_table <- ColSpr_Elev %>%
  st_drop_geometry() %>%
  filter(CONTOURELE > 6500) %>%
  group_by(CONTOURELE) %>%
  summarise(Number_of_features = n()) %>%
  arrange(CONTOURELE)
View(Elev_table)

ColSpr_Elev <- ColSpr_Elev %>%
  mutate(
    Elev_Category = case_when(
      CONTOURELE < 6500 ~ "Below Threshold",
      CONTOURELE >= 6500 & CONTOURELE < 7000 ~ "Low Threat",
      CONTOURELE >= 7000 & CONTOURELE < 7500 ~ "Mid Threat",
      CONTOURELE >= 7500 ~ "High Threat"
    )
  )
ggplot(ColSpr_Elev) +
  geom_sf(aes(color = Elev_Category), linewidth = 0.3) +
  scale_color_manual(
    values = c(
      "Below Threshold" = "gray70",
      "Low Threat" = "yellow",
      "Mid Threat" = "orange",
      "High Threat" = "red"
    )
  ) +
  labs(
    title = "Elevation Classification for Dragon Threat Index",
    color = "Threat Level"
  ) +
  theme_void()
Elev_Threat_Table <- ColSpr_Elev %>%
  st_drop_geometry() %>%
  group_by(Elev_Category) %>%
  summarise(
    Minimum_Elevation = min(CONTOURELE, na.rm = TRUE),
    Maximum_Elevation = max(CONTOURELE, na.rm = TRUE),
    Number_of_Contours = n()
  ) %>%
  arrange(Minimum_Elevation)
View(Elev_Threat_Table)
ColSpr_Elev <- ColSpr_Elev %>%
  mutate(
    Elev_Threat_Score = case_when(
      CONTOURELE < 6500 ~ 0,
      CONTOURELE >= 6500 & CONTOURELE < 7000 ~ 1,
      CONTOURELE >= 7000 & CONTOURELE < 7500 ~ 2,
      CONTOURELE >= 7500 ~ 3
    )
  )

#_______________________________________BANDITS_________________________________________
#==========================================plot and map 1=======================================
ELPAROAD <- ggplot(Roads)+ 
  geom_sf(fill = "white", color = "black", linewidth = 0.3) +
  theme_void()
ELPAROAD
#Making projection closer to colorado springs and making sure it is on the same coords
cos_bbox_ll <- st_bbox(c(
  xmin = -104.96,  # West past Manitou Springs & Crystal Park
  xmax = -104.70,  # East past Powers Blvd / Airport
  ymin = 38.76,    # South past Broadmoor / Cheyenne Mountain
  ymax = 38.98     # North past Briargate / Air Force Academy
), crs = 4326)
cos_bbox_proj <- st_bbox(st_transform(st_as_sfc(cos_bbox_ll), crs = 32613))

#______________________________MAP2 code_________________________________
# Count road lines within 200m of every road
Roads_proj <- st_transform(Roads, crs = 32613)
road_buffers <- st_buffer(Roads_proj, dist = 200)
nearby_lines <- lengths(st_intersects(road_buffers, Roads_proj))
# Making breaks and invert the scale: FEWER roads nearby = HIGH Bandit Risk (Red)
Roads_proj <- Roads_proj %>%
  mutate(
    nearby_count = nearby_lines,
    bandit_risk = cut(
      nearby_count,
      breaks = c(0, 10, 50, Inf),
      labels = c("High Bandit Risk (Isolated)", "Middle", "Low Bandit Risk (Dense)"),
      include.lowest = TRUE
    )
  ) %>%
  arrange(desc(bandit_risk))
#==========================================plot and map 2=======================================
ELPAROAD <- ggplot(Roads_proj) +
  geom_sf(aes(color = bandit_risk), linewidth = 0.45, alpha = 0.9) +
  scale_color_manual(
    name = "Bandit Proximity",
    values = c(
      "High Bandit Risk (Isolated)" = "#d73027",
      "Middle"                      = "#FFBF00",
      "Low Bandit Risk (Dense)"    = "#339900"
    ),
    breaks = c(
      "High Bandit Risk (Isolated)",
      "Middle",
      "Low Bandit Risk (Dense)"
    )
  ) +
  coord_sf(
    xlim = c(cos_bbox_proj["xmin"], cos_bbox_proj["xmax"]),
    ylim = c(cos_bbox_proj["ymin"], cos_bbox_proj["ymax"]),
    expand = FALSE
  ) +
  labs(
    title = "Bandit Heat Map based on Inverse Road Network Proximity",
    subtitle = "Isolated roads with low neighboring road density within 200m"
  ) +
  theme_void() +
  theme(
    plot.background  = element_rect(fill = "#8f8265", color = NA),
    panel.background = element_rect(fill = "#8f8265", color = NA),
    plot.title       = element_text(color = "#21395C", face = "bold", size = 14, margin = margin(t = 10, l = 10)),
    plot.subtitle    = element_text(color = "#CFD5D9", size = 10, margin = margin(t = 4, b = 8, l = 10)),
    legend.position  = "right",
    legend.title     = element_text(color = "#21395C", face = "bold", size = 11),
    legend.text      = element_text(color = "gray90", size = 10),
    legend.margin    = margin(r = 12)
  )

ELPAROAD

jpeg("plot/ELPAROAD.jpeg")
print(ELPAROAD)
dev.off()
#_____________________________MAP3code________________________________________________
# 1. Helper to convert lat/lon bounds into your projected CRS and break down regions
make_bbox <- function(xmin, xmax, ymin, ymax) {
  st_bbox(st_transform(st_as_sfc(
    st_bbox(c(xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax), crs = 4326)
  ), crs = 32613))
}
bbox_main    <- make_bbox(-104.96, -104.70, 38.76, 38.98)  # Full region
bbox_manitou <- make_bbox(-104.94, -104.89, 38.845, 38.875) # Manitou Springs
bbox_cos     <- make_bbox(-104.84, -104.80, 38.820, 38.855) # Downtown Colorado Springs

# 3. Main Map white dashed boxes showing the zoomed areas
p_main <- ggplot(Roads_proj) +
  geom_sf(aes(color = bandit_risk), linewidth = 0.4, alpha = 0.9) +
  geom_sf(data = st_as_sfc(bbox_manitou), fill = NA, color = "white", linetype = "dashed", linewidth = 0.55) +
  geom_sf(data = st_as_sfc(bbox_cos),     fill = NA, color = "white", linetype = "dashed", linewidth = 0.55) +
  risk_colors +
  coord_sf(
    xlim = c(bbox_main["xmin"], bbox_main["xmax"]),
    ylim = c(bbox_main["ymin"], bbox_main["ymax"]),
    expand = FALSE
  ) +
  theme_void() +
  theme(
    plot.background  = element_rect(fill = "#8f8265", color = NA),
    panel.background = element_rect(fill = "#8f8265", color = NA),
    legend.title     = element_text(color = "#21395C", face = "bold", size = 11),
    legend.text      = element_text(color = "gray90", size = 9.5)
  )

# 4. Inset 1: Manitou Springs
p_manitou <- ggplot(Roads_proj) +
  geom_sf(aes(color = bandit_risk), linewidth = 0.65, alpha = 0.95) +
  risk_colors +
  coord_sf(
    xlim = c(bbox_manitou["xmin"], bbox_manitou["xmax"]),
    ylim = c(bbox_manitou["ymin"], bbox_manitou["ymax"]),
    expand = FALSE
  ) +
  labs(title = "Manitou Springs") +
  theme_void() +
  theme(
    plot.background  = element_rect(fill = "#8f8265", color = "gray45", linewidth = 0.6),
    panel.background = element_rect(fill = "#8f8265", color = NA),
    plot.title       = element_text(color = "#21395C", face = "bold", size = 10, hjust = 0.5, margin = margin(t = 4, b = 4)),
    legend.position  = "none"
  )

# 5. Inset 2: Downtown Colorado Springs
p_cos <- ggplot(Roads_proj) +
  geom_sf(aes(color = bandit_risk), linewidth = 0.65, alpha = 0.95) +
  risk_colors +
  coord_sf(
    xlim = c(bbox_cos["xmin"], bbox_cos["xmax"]),
    ylim = c(bbox_cos["ymin"], bbox_cos["ymax"]),
    expand = FALSE
  ) +
  labs(title = "Colorado Springs") +
  theme_void() +
  theme(
    plot.background  = element_rect(fill = "#8f8265", color = "gray45", linewidth = 0.6),
    panel.background = element_rect(fill = "#8f8265", color = NA),
    plot.title       = element_text(color = "#21395C", face = "bold", size = 10, hjust = 0.5, margin = margin(t = 4, b = 4)),
    legend.position  = "none"
  )
# Define the exact grid layout and colors
layout_design <- "
  AAB
  AAC
  AAD"
risk_colors <- scale_color_manual(
  name = "Bandit Proximity",
  values = c(
    "High Bandit Risk (Isolated)" = "#d73027",
    "Middle"                      = "#FFBF00",
    "Low Bandit Risk (Dense)"    = "#339900"
  ),
  breaks = c(
    "High Bandit Risk (Isolated)",
    "Middle",
    "Low Bandit Risk (Dense)"
  )
)
#===================================Plot and map 3===========================================
ELPAROAD <- p_main + p_manitou + p_cos + guide_area() +
  plot_layout(
    design = layout_design,
    heights = c(1, 1, 0.75),
    guides = "collect"
  ) +
  plot_annotation(
    title = "Bandit Heat Map based on Inverse Road Network Proximity",
    subtitle = "Isolated roads with low neighboring road density within 200m",
    theme = theme(
      plot.background = element_rect(fill = "#8f8265", color = NA),
      plot.title      = element_text(color = "#21395C", face = "bold", size = 14, margin = margin(t = 10, l = 10)),
      plot.subtitle   = element_text(color = "gray80", size = 10, margin = margin(t = 4, b = 8, l = 10))
    )
  ) &
  theme(
    panel.background      = element_rect(fill = "#8f8265", color = NA),
    plot.background       = element_rect(fill = "#8f8265", color = NA),
    legend.background     = element_rect(fill = "#8f8265", color = NA),
    legend.box.background = element_rect(fill = "#8f8265", color = NA),
    legend.key            = element_rect(fill = "#8f8265", color = NA)
  )
ELPAROAD


#_______________________________________WATER TROLLS_________________________________________
#=======================================MAp 1============================================
ELPAWATER <- ggplot() +
  geom_sf(data = Waterarea, fill = "white", color = "black", linewidth = 0.3) +
  geom_sf(data = Waterline, color = "blue", linewidth = 0.3) +
  geom_sf(data = Roads_proj, color = "black", linewidth = 0.3)
theme_void()

ELPAWATER
#-------------------------------------------Map 2 code------------------------------------
#Making variables for map
Waterarea_proj <- st_transform(Waterarea, crs = 32613)
Waterline_proj <- st_transform(Waterline, crs = 32613)

Waters_proj <- bind_rows(
  Waterarea_proj %>% select(geometry),
  Waterline_proj %>% select(geometry)
)
road_buffers <- st_buffer(Roads_proj, dist = 200)
water_nearby <- lengths(st_intersects(road_buffers, Waters_proj))

Roads_proj <- Roads_proj %>%
  mutate(
    water_count = water_nearby,
    toll_risk = cut(
      water_count,
      breaks = c(0, 1, 5, Inf),
      labels = c("Low Troll risk (No Water)", "Middle risk", "High Troll risk (Water Crossing)"),
      include.lowest = TRUE
    )
  ) %>%
  arrange(toll_risk)
#==========================================plot and map 2=======================================
Trollrisk <- ggplot() +
  geom_sf(data = Waters_proj, fill = "#1b3b5a", color = "#2c5e8a", linewidth = 0.25, alpha = 0.6) +
  geom_sf(data = Roads_proj, aes(color = toll_risk), linewidth = 0.45, alpha = 0.9) +
  scale_color_manual(
    name = "Water Troll Risk",
    values = c(
      "High Troll risk (Water Crossing)" = "#d73027",  # Red (bridges, creek crossings, canyons)
      "Middle risk"                      = "#FFBF00",  # Gold/Orange (near creeks/drainages)
      "Low Troll risk (No Water)"        = "#339900"   # Blue (dry roads away from water)
    ),
    breaks = c(
      "High Troll risk (Water Crossing)",
      "Middle risk",
      "Low Troll risk (No Water)"
    )
  ) +
  coord_sf(
    xlim = c(cos_bbox_proj["xmin"], cos_bbox_proj["xmax"]),
    ylim = c(cos_bbox_proj["ymin"], cos_bbox_proj["ymax"]),
    expand = FALSE
  ) +
  labs(
    title = "Water Troll Risk Map based on Water Proximity to Roads",
    subtitle = "Roads within 200m of creeks, rivers, and water bodies highlight prime bridge & crossing bottlenecks"
  ) +
  theme_void() +
  theme(
    plot.background  = element_rect(fill = "#8f8265", color = NA),
    panel.background = element_rect(fill = "#8f8265", color = NA),
    plot.title       = element_text(color = "#21395C", face = "bold", size = 14, margin = margin(t = 10, l = 10)),
    plot.subtitle    = element_text(color = "gray80", size = 10, margin = margin(t = 4, b = 8, l = 10)),
    legend.position  = "right",
    legend.title     = element_text(color = "#21395C", face = "bold", size = 11),
    legend.text      = element_text(color = "gray90", size = 9.5),
    legend.margin    = margin(r = 12)
  )

Trollrisk
jpeg("plot/Trollrisk.jpeg")
print(Trollrisk)
dev.off()

####Combined maps####
#check the coords, resoluion and extent
crs(ColSpr_Elev)
crs(ELPAROAD)
crs(Trollrisk)
res(ColSpr_Elev)
res(ELPAROAD)
res(Trollrisk)
ext(ColSpr_Elev)
ext(ELPAROAD)
ext(Trollrisk)
ELPAROAD <- project(ELPAROAD, ColSpr_Elev)
Trollrisk <- project(Trollrisk, ColSpr_Elev)

ELPAROAD <- resample(ELPAROAD, ColSpr_Elev)
Trollrisk <- resample(Trollrisk, ColSpr_Elev)
# Stack the three maps
threat_stack <- c(ColSpr_Elev, ELPAROAD, Trollrisk)

# Calculate composite threat index
composite_threat <- app(threat_stack, mean, na.rm = TRUE)
#WEIGHTED IF WHATED composite_threat <- (ColSpr_Elev * 0.40) +(ELPAROAD * 0.35) +(Trollrisk * 0.25)
plot(composite_threat,
     main = "Combined Threat Index",
     col = hcl.colors(100, "YlOrRd"))
rcl <- matrix(c(
  0, 0.2, 1,
  0.2, 0.4, 2,
  0.4, 0.6, 3,
  0.6, 0.8, 4,
  0.8, 1.01, 5
), ncol = 3, byrow = TRUE)

threat_classes <- classify(composite_threat, rcl)

plot(threat_classes,
     main = "Final Composite Threat Index",
     col = c("darkgreen", "lightgreen",
             "yellow", "orange", "red"))


#============================Combined threat map===================
#Make sure Dragon data uses the same projection as the roads
Dragon_Lines <- ColSpr_Elev %>%
  filter(Elev_Threat_Score > 0) %>%
  st_transform(32613)
#Limit Dragon contours to your study area
Dragon_Lines <- st_crop(Dragon_Lines, cos_bbox_proj)
#Limit roads to Colorado Springs study area
Combined_Threat <- st_crop(Roads_proj, cos_bbox_proj)
#Calculate Bandit and Troll scores
Combined_Threat <- Combined_Threat %>%
  mutate(
    Bandit_Score = case_when(
      bandit_risk == "High Bandit Risk (Isolated)" ~ 3,
      bandit_risk == "Middle" ~ 2,
      bandit_risk == "Low Bandit Risk (Dense)" ~ 1,
      TRUE ~ 0
    ),
    Troll_Score = case_when(
      toll_risk == "High Troll risk (Water Crossing)" ~ 3,
      toll_risk == "Middle risk" ~ 2,
      toll_risk == "Low Troll risk (No Water)" ~ 1,
      TRUE ~ 0
    )
  )
#Buffer roads by 200 meters
Road_Buffers <- st_buffer(Combined_Threat, 200)
#Find nearby elevation contours
Dragon_Intersections <- st_intersects(
  Road_Buffers,
  Dragon_Lines
)
#Calculate highest nearby elevation threat
Dragon_Scores <- vapply(Dragon_Intersections, function(x) {
  if (length(x) == 0) {
    return(0)
  } else {
    return(max(Dragon_Lines$Elev_Threat_Score[x], na.rm = TRUE))
  }
}, numeric(1))
#Attach Dragon scores to roads
Combined_Threat$Dragon_Score <- Dragon_Scores
Combined_Threat <- Combined_Threat %>%
  mutate(
    Combined_Score = Bandit_Score +
      Troll_Score +
      Dragon_Score,
    Threat_Level = case_when(
      Combined_Score <= 2 ~ "Low",
      Combined_Score <= 4 ~ "Moderate",
      Combined_Score <= 6 ~ "High",
      Combined_Score <= 9 ~ "Extreme"
    )
  )
Combined_Threat_Map <- ggplot(Combined_Threat) +
  geom_sf(
    aes(color = Threat_Level),
    linewidth = 0.65
  ) +
  scale_color_manual(
    values = c(
      "Low" = "#339900",
      "Moderate" = "#FFBF00",
      "High" = "#FF6600",
      "Extreme" = "#d73027"
    ),
    drop = FALSE
  ) +
  labs(
    title = "Colorado Springs Combined Threat Map",
    subtitle = "Dragon + Bandit + Troll Threat Index",
    color = "Overall Threat"
  ) +
  coord_sf(
    xlim = c(cos_bbox_proj["xmin"], cos_bbox_proj["xmax"]),
    ylim = c(cos_bbox_proj["ymin"], cos_bbox_proj["ymax"]),
    expand = FALSE
  ) +
  theme_void() +
  theme(
    plot.background = element_rect(fill = "#8f8265"),
    panel.background = element_rect(fill = "#8f8265"),
    plot.title = element_text(
      color = "#21395C",
      face = "bold",
      size = 16
    ),
    plot.subtitle = element_text(color = "gray90"),
    legend.position = "right"
  )
#Display map
Combined_Threat_Map