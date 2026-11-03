library(dplyr)
library(sf)
library(mapview)
library(ordinal)
library(rcompanion)
library(MASS)
library(VGAM)
library(tidyverse)
library(ggplot2)
library(gofcat)
library(rms)
library(readxl)
library(DataExplorer) # Exploratory data analysis
library(vcd) # Goodness of fit parameters
library(car) # Goodness of fit
library(popbio) # calculate elasticities
library(ggplot2)
library(h3jsr) # to get the h3 grid
library(osmdata)
library(vegan) # to calculate entropy among variables

mapviewOptions(basemaps = c("OpenStreetMap", "Esri.WorldImagery", "Esri.WorldGrayCanvas"))

# 0. Script description and base objects ---------------------------------------------------------
### Lisbon Municipality polygon
lisboa_geo <- st_read("Data/Lisboa.gpkg") |> st_transform(4326)
lisboa_bbox <- st_bbox(lisboa_geo)

### H3 grid, resolution 9
lisboa_grid <- lisboa_geo |> h3jsr::polygon_to_cells(res = 9, simple = FALSE) |> 
  tidyr::unnest(h3_addresses)
lisboa_grid <- h3jsr::cell_to_polygon(unique(lisboa_grid$h3_addresses), simple = FALSE) |>
  st_transform(3763)
#mapview(lisboa_grid)



# 1. Read and join datasets ------------------------------------------------
## 1.1. Read the initial datasets ----------------------------------------------
F_data_original <- read_excel("Data/Assignment_Database_final.xlsx", sheet = "Frequency_Accident", skip = 1)
# view(F_data_original)
S_data_original <- read_excel("Data/Assignment_Database_final.xlsx", sheet = "Severity_Accident", skip = 1)
# View(S_data_original)

## 1.2. Join frequency and severity data by ID_Accident ----------------------------------------------
data_merged <- left_join(
  S_data_original,
  F_data_original,
  by = "ID_Accident",
  ) |>
  data.frame()

## 1.3. Severity level classification ------------------------------
# 0 - no injury
# 1 - slight injury
# 2 - serious injury
# 3 - fatal
data_merged <- data_merged |>
  dplyr::select(-Ano,-Datahora) |>
  add_count(ID_Accident, name = "People_Involved") |> # Count number of people involved in each accident
  mutate(
    Severity_Level = case_when(
      Fatal_Injury > 0 ~ 2,
      Serious_Injury > 0 ~ 1,
      TRUE ~ 0
      ))
View(data_merged)
# summary(data_merged)

## 1.4. "Re-aggregate" by accident -------------------------------
data_accidents <- data_merged |>
  dplyr::select(-Age, -Gender, -Severity, -ID) |> # remove columns that are unique to the victim
  distinct(ID_Accident, .keep_all = TRUE)
View(data_accidents)
# summary(data_accidents)

## 1.5. Create a geo layer to be able to visualize the accidents -------------------------------
data_geo <- data_accidents |> 
  st_as_sf(coords = c("Longitude","Latitude"), na.fail = FALSE, crs = st_crs(4326)) |> # turn the data into a spatial object
  filter(!st_is_empty(geometry)) |> # mapview does not function correctly with missing geometry inputs. As a first version, we just remove the NA geometries
  st_transform(3763)
# View(data_geo)
mapview(data_geo, zcol = "People_Involved", col.regions = colorRampPalette(c("white","darkred")))
mapview(data_geo, zcol = "Severity_Level", col.regions = colorRampPalette(c("white","darkred")))

## 1.6. Kernel density plot (made with AI) -----------------------------------------------------
# coords <- st_coordinates(data_geo) |> as.data.frame()
# ggplot() +
#   stat_density_2d_filled(
#     data = coords, 
#     aes(X, Y, fill = after_stat(level)), # creates density levels for the points distribution
#     alpha = 1, # opacity of the density layer
#     contour_var = "ndensity"
#   ) +
#   geom_sf(data = data_geo, size = 0.3, alpha = 0.3) +
#   coord_sf(crs = 3763) +
#   scale_fill_viridis_d(option = "inferno") +
#   theme_minimal() +
#   labs(fill = "Density")

# 2. Preliminary data analysis ----------------------------------------------
plot_histogram(data_merged$People_Involved)
mean(data_merged$People_Involved)
var(data_merged$People_Involved)
var(data_merged$People_Involved)/mean(data_merged$People_Involved)

## 2.1. Aggregation to H3 res 9 grid -----------------------------------------
points_in_grid <- data_geo |> st_join(lisboa_grid["h3_address"], left = TRUE) # Assigning each point to a grid cell
grid_attributes <- points_in_grid |> st_drop_geometry() |> # Getting each grid cell's attributes
  group_by(h3_address) |>
  summarise(
    # Count basic variables, number of accidents, people involved and mean severity per grid cell.
    n_accidents = n(),
    n_victims = sum(People_Involved),
    n_injuries_slight = sum(Slight_Injury),
    n_injuries_serious = sum(Serious_Injury),
    n_injuries_fatal = sum(Fatal_Injury),
    mean_severity = mean(Severity_Level),
    
    # Count number of accidents in daytime and nighttime, including "Dawn or dusk" as nighttime.
    # Also calculate the percentage of accidents at nighttime.
    n_accidents_daytime = sum(Brightness == "During the day" | Brightness == "During the day and very sunny"),
    n_accidents_nighttime = sum(Brightness == "Night with lighting" | Brightness == "Night without lighting" | Brightness == "Dawn or dusk"),
    ratio_accidents_nighttime = n_accidents_nighttime/(n_accidents_daytime + n_accidents_nighttime),
    
    # Count number and ratios of accidents at intersections (highway accidents don't count to the ratio)
    n_accidents_intersection = sum(Intersection_road == "At the intersection" | Intersection_road == "At the junction" | Intersection_road == "At the roundabout"),
    n_accidents_not_intersection = sum(Intersection_road == "Not at the intersection"),
    n_accidents_highway = sum(Intersection_road == "entry ramp" | Intersection_road == "Deceleration lane" | Intersection_road == "Acceleration lane"),
    ratio_accidents_intersection = n_accidents_intersection/(n_accidents_intersection + n_accidents_not_intersection),
    
    # Number of accidents of each type
    n_accidents_collision = sum(Type_of_Crash == "Collision between vehicles"),
    n_accidents_runover = sum(Type_of_Crash == "Hit by a vehicle"),
    n_accidents_lost_control = sum(Type_of_Crash == "Lost control of vehicle")
  )

grid_attributes$entropy_type_of_crash <- vegan::diversity(
  as.matrix(sf::st_drop_geometry(grid_attributes) |>
              dplyr::select(n_accidents_collision, # only select the relevant columns
                            n_accidents_runover, 
                            n_accidents_lost_control)
  ),
  index = "shannon"
) / log(3) # divide by log(3) to normalise (the maximum value for entropy is log(3))
  
accidents_grid <- lisboa_grid |> left_join(grid_attributes, by = "h3_address") |> # Aggregating info to grid cells
  mutate( # remove NAs and replace with zeros
    n_accidents = coalesce(n_accidents, 0L),
    n_victims = coalesce(n_victims, 0L),
    n_injuries_slight = coalesce(n_injuries_slight, 0L),
    n_injuries_serious = coalesce(n_injuries_serious, 0L),
    n_injuries_fatal = coalesce(n_injuries_fatal, 0L),
    mean_severity = coalesce(mean_severity, 0L),
    
    n_accidents_daytime = coalesce(n_accidents_daytime, 0L),
    n_accidents_nighttime = coalesce(n_accidents_nighttime, 0L),
    ratio_accidents_nighttime = coalesce(ratio_accidents_nighttime, 0L),
    
    n_accidents_intersection = coalesce(n_accidents_intersection, 0L),
    n_accidents_not_intersection = coalesce(n_accidents_not_intersection, 0L),
    n_accidents_highway = coalesce(n_accidents_highway, 0L),
    ratio_accidents_intersection = coalesce(ratio_accidents_intersection, 0L),
    
    n_accidents_collision = coalesce(n_accidents_collision, 0L),
    n_accidents_runover = coalesce(n_accidents_runover, 0L),
    n_accidents_lost_control = coalesce(n_accidents_lost_control, 0L),
    entropy_type_of_crash = coalesce(entropy_type_of_crash, 0L)
  )

st_write(accidents_grid, "Data/accidents_grid9.gpkg", delete_dsn = TRUE)

## 2.2. Fetch road data from OSM ------------------------------------------
# Fetched once from OSM, only fetch again if file is lost (query limits are not great)
# lisboa_roads <- opq(bbox = lisboa_bbox, osm_types = "way") |>
#   add_osm_feature(key = "highway", 
#                   value = c("motorway","motorway_link","trunk","trunk_link",
#                             "primary","secondary","tertiary","residential")
#                   ) |>
#   osmdata_sf(quiet = FALSE)
# lisboa_roads <- lisboa_roads$osm_lines
# lisboa_roads <- lisboa_roads |> dplyr::select(osm_id, name, highway, geometry) |> st_transform(3763)
# st_write(lisboa_roads, "Data/lisboa_roads.gpkg", delete_dsn = TRUE)
lisboa_roads <- st_read("Data/lisboa_roads.gpkg")
# mapview(lisboa_roads, zcol = "highway")

## 2.3. Intersect grid with road network ---------------------------------
accidents_grid_roads <- accidents_grid[lengths(st_intersects(accidents_grid, lisboa_roads)) > 0, ]

# mapview(accidents_grid_roads, zcol = "n_accidents")
# mapview(accidents_grid_roads, zcol = "n_victims")
# mapview(accidents_grid_roads, zcol = "n_injuries_slight")
# mapview(accidents_grid_roads, zcol = "n_injuries_serious")
# mapview(accidents_grid_roads, zcol = "n_injuries_fatal")
# mapview(accidents_grid_roads, zcol = "mean_severity")
# mapview(accidents_grid_roads, zcol = "ratio_accidents_nighttime")
# mapview(accidents_grid_roads, zcol = "ratio_accidents_intersection")
# mapview(accidents_grid_roads, zcol = "entropy_type_of_crash")


# 3. First model ---------------------------------------------------------
## 3.1. First model (Poisson) -----------------------------------------------------------
# First model. Offset is not being used due to unavailability of traffic volumes data.
model1 = glm(
  n_accidents ~ ratio_accidents_nighttime + ratio_accidents_intersection + entropy_type_of_crash, # + offset(traffic_volume)
  family = poisson(link = "log"),
  data = accidents_grid_roads |> st_drop_geometry() |> data.frame(),
  method = "glm.fit"
)

### NEXT STEPS:
# Add the following variables to model:
# Type_of_Road (percentage of accidents in not main roads?)
# Atmospheric_Factors (percentage of accidents in bad weather)
# Road_Carach (percentage of accidents in one-way roads)
# Geometry1 (percentage of accidents in non-straight segments)
