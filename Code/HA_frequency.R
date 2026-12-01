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

# Script structure:
# 0. Creation of base objects (Lisbon boundaries and grid)
# 1. Reading and joining datasets from crash frequency and severity.
# 2. Preliminary data analysis and aggregation of crashes to the grid.
# 3. Crash frequency modelling (3.1. - Poisson, 3.2. - Negative Binomial).
# 4. File export.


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
    n_accidents_time_day = sum(Brightness == "During the day" | Brightness == "During the day and very sunny"),
    n_accidents_time_night = sum(Brightness == "Night with lighting" | Brightness == "Night without lighting" | Brightness == "Dawn or dusk"),
    ratio_accidents_time_night = n_accidents_time_night / (n_accidents_time_day + n_accidents_time_night),
    
    # Count number and ratios of accidents at intersections (highway accidents don't count to the ratio)
    n_accidents_intersection_true = sum(Intersection_road == "At the intersection" | Intersection_road == "At the junction" | Intersection_road == "At the roundabout"),
    n_accidents_intersection_false = sum(Intersection_road == "Not at the intersection" | Intersection_road == "entry ramp" | Intersection_road == "exit ramp"),
    ratio_accidents_intersection = n_accidents_intersection_true / (n_accidents_intersection_true + n_accidents_intersection_false),
    
    # Count number and ratios of accidents at main roads
    # Note that all municipal roads (including 2ª Circular, Calçada de Carriche, etc.) are 
    # classified as "Local Access Street", which is a limitation of the dataset.
    n_accidents_road_main = sum( 
      Type_of_Road == "Bridge" |             # Ponte 25 de Abril
      Type_of_Road == "Highway" |            # Actual motorways ("Auto-estradas", A2 and A5)
      Type_of_Road == "Main Distributor" |   # IPs ("Itinerários Principais", almost highways)
      Type_of_Road == "Local Distributor" |  # ICs ("Itinerários Complementares", also almost highways)
      Type_of_Road == "Other"                # Includes access roads to highways
      ),
    n_accidents_road_minor = sum(Type_of_Road == "Local Access Street"), # All other roads
    ratio_accidents_road_main = n_accidents_road_main / (n_accidents_road_main + n_accidents_road_minor),
    
    # Number and ratio of accidents in good or bad weather 
    n_accidents_weather_good = sum(Atmospheric_Factors == "Good weather"),
    n_accidents_weather_bad = sum(
      Atmospheric_Factors == "Rain" | 
      Atmospheric_Factors == "Fog" | 
      Atmospheric_Factors == "Strong Wind"),
    ratio_accidents_weather_bad = n_accidents_weather_bad / (n_accidents_weather_bad + n_accidents_weather_good),
    
    # Number and ratio of accidents in straight or curved segments
    n_accidents_geometry_straight = sum(Geometry_1 == "Straight segment"),
    n_accidents_geometry_curved = sum(Geometry_1 == "Curved segment"),
    ratio_accidents_geometry_curved = n_accidents_geometry_curved / (n_accidents_geometry_curved + n_accidents_geometry_straight),
    
    # Number and ratio of accidents in flat or sloped segments
    n_accidents_geometry_flat = sum(Geometry_2 == "on a flat section"),
    n_accidents_geometry_slope = sum(Geometry_2 == "on a sloped section" | Geometry_2 == "on a hillcrest"),
    ratio_accidents_geometry_slope = n_accidents_geometry_slope / (n_accidents_geometry_slope + n_accidents_geometry_flat),    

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
    
    n_accidents_time_day = coalesce(n_accidents_time_day, 0L),
    n_accidents_time_night = coalesce(n_accidents_time_night, 0L),
    ratio_accidents_time_night = coalesce(ratio_accidents_time_night, 0L),
    
    n_accidents_intersection_true = coalesce(n_accidents_intersection_true, 0L),
    n_accidents_intersection_false = coalesce(n_accidents_intersection_false, 0L),
    ratio_accidents_intersection = coalesce(ratio_accidents_intersection, 0L),
    
    n_accidents_road_main = coalesce(n_accidents_road_main, 0L), 
    n_accidents_road_minor = coalesce(n_accidents_road_minor, 0L),
    ratio_accidents_road_main = coalesce(ratio_accidents_road_main, 0L),
    
    n_accidents_weather_good = coalesce(n_accidents_weather_good, 0L), 
    n_accidents_weather_bad = coalesce(n_accidents_weather_bad, 0L),
    ratio_accidents_weather_bad = coalesce(ratio_accidents_weather_bad, 0L),
    
    n_accidents_geometry_straight = coalesce(n_accidents_geometry_straight, 0L), 
    n_accidents_geometry_curved = coalesce(n_accidents_geometry_curved, 0L),
    ratio_accidents_geometry_curved = coalesce(ratio_accidents_geometry_curved, 0L),
    
    n_accidents_geometry_flat = coalesce(n_accidents_geometry_flat, 0L), 
    n_accidents_geometry_slope = coalesce(n_accidents_geometry_slope, 0L),
    ratio_accidents_geometry_slope = coalesce(ratio_accidents_geometry_slope, 0L),
    
    n_accidents_collision = coalesce(n_accidents_collision, 0L),
    n_accidents_runover = coalesce(n_accidents_runover, 0L),
    n_accidents_lost_control = coalesce(n_accidents_lost_control, 0L),
    entropy_type_of_crash = coalesce(entropy_type_of_crash, 0L)
  )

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
# mapview(accidents_grid_roads, zcol = "ratio_accidents_time_night")
# mapview(accidents_grid_roads, zcol = "ratio_accidents_intersection")
# mapview(accidents_grid_roads, zcol = "ratio_accidents_main_road")
# mapview(accidents_grid_roads, zcol = "ratio_accidents_weather_bad")
# mapview(accidents_grid_roads, zcol = "ratio_accidents_geometry_curved")
# mapview(accidents_grid_roads, zcol = "ratio_accidents_geometry_slope")
# mapview(accidents_grid_roads, zcol = "entropy_type_of_crash")


# 3. Frequency models ---------------------------------------------------------
## 3.1. Base Model (Poisson) -----------------------------------------------------------
# Base model. Offset is not being used due to unavailability of traffic volumes data.

freq_model1 = glm(
  n_accidents ~ ratio_accidents_time_night + 
                ratio_accidents_intersection + 
                ratio_accidents_road_main +
                ratio_accidents_weather_bad + 
                ratio_accidents_geometry_curved + 
                ratio_accidents_geometry_slope +
                entropy_type_of_crash, # + offset(traffic_volume)
  family = poisson(link = "log"),
  data = accidents_grid_roads |> st_drop_geometry() |> data.frame(),
  method = "glm.fit"
)

summary(freq_model1)
# All signals look well (all independent variables positively correlate with the dependent, which makes sense).
# All variables apart from "ratio_accidents_geometry_curved" are statistically significant at p = 0.01.
# Furthermore, residual deviance (1185.6) is higher than degrees of freedom (700), meaning there is likely overdispersion.

nagelkerke(freq_model1)
# McFadden pseudo-R2: 0.348 - this is a good result, corresponding approximately to a 0.8 "linear" R2.
# This means the model fits the data correctly.
# However, the p-value given by the LR test is much lower than 0.05 (3.714e-307),
# meaning there is significant overdispersion of data.
# This means we should run a negative binomial model, to see if it better captures the data.

Anova(freq_model1, type = "III", test = "Wald")
# The type III test maintains the significance of all variables (apart from "ratio_accidents_geometry_curved").
# This means all statistically significant variables "independently contribute" to the model.


## 3.2. Improved model (Negative Binomial) ------------------------------------------------------------------
# Improved model, using the same variables as the base.

freq_model2 = glm.nb(
  n_accidents ~ ratio_accidents_time_night + 
    ratio_accidents_intersection + 
    ratio_accidents_road_main +
    ratio_accidents_weather_bad + 
    ratio_accidents_geometry_curved + 
    ratio_accidents_geometry_slope +
    entropy_type_of_crash, # + offset(traffic_volume)
  data = accidents_grid_roads |> st_drop_geometry() |> data.frame(),
)

summary(freq_model2)
# The results are similar to that of the Poisson model. All signals and statistically significant variables are maintained.
# The residual deviance is now 688.35, very close to the 700 degrees of freedom, meaning there is no over- or under- dispersion.

nagelkerke(freq_model2)
# Pseudo-R2 is smaller (0.19) but not comparable to the base model.
# Likelihood ratio test: LogLik.diff -305.69; p.value 8.59e-128
# The models will only be compared through AIC and BIC.

Anova(freq_model2, type = "III", test = "Wald")
# Similar results to those of the base model.


### 3.3. AIC and BIC ----------------------------------------------------------
aic <- data.frame(freq_model1 = AIC(freq_model1), freq_model2 = AIC(freq_model2))
bic <- data.frame(freq_model1 = BIC(freq_model1), freq_model2 = BIC(freq_model2))

# Smaller AIC and BIC -> better model
# In this case, both of them are smaller for the negative binomal model (although the difference is not big)
# meaning the NB is a better model relative to the Poisson.

#      freq_model_1   freq_model2
# AIC      2716          2547
# BIC      2752          2588

## 3.4. Elasticities --------------------------------------------------------------------
elasticity <- data.frame(
  variable = c("ratio_accidents_time_night", 
               "ratio_accidents_intersection", 
               "ratio_accidents_road_main", 
               "ratio_accidents_geometry_slope", 
               "entropy_type_of_crash"),
  elasticity = c(as.numeric(freq_model2$coefficients["ratio_accidents_time_night"] * mean(accidents_grid_roads$ratio_accidents_time_night)/mean(accidents_grid_roads$n_accidents)), 
                 as.numeric(freq_model2$coefficients["ratio_accidents_intersection"] * mean(accidents_grid_roads$ratio_accidents_intersection)/mean(accidents_grid_roads$n_accidents)), 
                 as.numeric(freq_model2$coefficients["ratio_accidents_road_main"] * mean(accidents_grid_roads$ratio_accidents_road_main)/mean(accidents_grid_roads$n_accidents)), 
                 as.numeric(freq_model2$coefficients["ratio_accidents_geometry_slope"] * mean(accidents_grid_roads$ratio_accidents_geometry_slope)/mean(accidents_grid_roads$n_accidents)), 
                 as.numeric(freq_model2$coefficients["entropy_type_of_crash"] * mean(accidents_grid_roads$entropy_type_of_crash)/mean(accidents_grid_roads$n_accidents))
                 ))

# 4. Save and export -------------------------------------------------------------
st_write(accidents_grid_roads, "Data/accidents_grid.gpkg", delete_dsn = TRUE)
write.csv(accidents_grid_roads, "Data/accidents_grid.csv")

saveRDS(freq_model1, "Data/freq_model_poisson.rds")
saveRDS(freq_model2, "Data/freq_model_NB.rds")
