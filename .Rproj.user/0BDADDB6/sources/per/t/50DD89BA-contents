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
data_merged <-  data_merged |>
  select(-"Ano",-"Datahora")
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
  select(-"Age", -"Gender", -"Severity", -"ID") |> # remove columns that are unique to the victim
  distinct(ID_Accident, .keep_all = TRUE)
View(data_accidents)
# summary(data_accidents)

## 1.5. Create a geo layer to be able to visualize the accidents -------------------------------
data_geo <- data_accidents |> 
  st_as_sf(coords = c("Longitude","Latitude"), na.fail = FALSE, crs = st_crs(4326)) |> # turn the data into a spatial object
  filter(!st_is_empty(geometry)) |> # mapview does not function correctly with missing geometry inputs. As a first version, we just remove the NA geometries
  st_transform(3763)
# View(data_geo)
mapview(data_geo, zcol="People_Involved")
mapview(data_geo, zcol="Severity_Level")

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
    n_accidents = n(),
    n_victims = sum(People_Involved),
    n_injuries_slight = sum(Slight_Injury),
    n_injuries_serious = sum(Serious_Injury),
    n_injuries_fatal = sum(Fatal_Injury),
    mean_severity = mean(Severity_Level)
  )
accidents_grid <- lisboa_grid |> left_join(grid_attributes, by = "h3_address") |> # Aggregating info to grid cells
  mutate( # remove NAs and replace with zeros
    n_accidents = coalesce(n_accidents, 0L),
    n_victims = coalesce(n_victims, 0L),
    n_injuries_slight = coalesce(n_injuries_slight, 0L),
    n_injuries_serious = coalesce(n_injuries_serious, 0L),
    n_injuries_fatal = coalesce(n_injuries_fatal, 0L),
    mean_severity = coalesce(mean_severity, 0L)
  )
mapview(accidents_grid, zcol = "n_accidents")
#st_write(accidents_grid, "Data/accidents_grid9.gpkg", delete_dsn = TRUE)


## 2.2. Fetch road data from OSM ------------------------------------------
lisboa_roads <- opq(bbox = lisboa_bbox, osm_types = "way") |>
  add_osm_feature(key = "highway", 
                  value = c("motorway","motorway_link","trunk","trunk_link",
                            "primary","secondary","tertiary","residential")
                  ) |>
  osmdata_sf(quiet = FALSE)
lisboa_roads <- lisboa_roads$osm_lines
lisboa_roads <- lisboa_roads |> dplyr::select(osm_id, name, highway, geometry) |> st_transform(3763) 
mapview(lisboa_roads, zcol = "highway")

## 2.3. Intersect grid with road network ---------------------------------
accidents_grid_roads <- accidents_grid[lengths(st_intersects(accidents_grid, lisboa_roads)) > 0, ]
mapview(accidents_grid_roads, zcol = "n_accidents")



# 3. First model ---------------------------------------------------------
## 3.1. First model (Poisson) -----------------------------------------------------------
# model1 = glm(
#   People_Involved ~ Parish + Type_of_Road + Type_of_Crash + Brightness + offset(log(People_Involved)),
#   family = poisson(link = "log"),
#   data = data_accidents,
#   method = "glm.fit"
# )
