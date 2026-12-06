#####################################################################
################ Analysis of public toilets in Paris ################
#####################################################################

#### 0. Data download ####

# IRIS (download geojson version for smooth code): https://data.iledefrance.fr/explore/dataset/iris/export/
# Toilets (download csv version for smooth code): https://opendata.paris.fr/explore/assets/sanisettesparis/export/?disjunctive.type=&disjunctive.arrondissement=&disjunctive.horaire=&disjunctive.acces_pmr=&disjunctive.relais_bebe=&disjunctive.statut=&basemap=jawg.dark&location=12%2C48.85987%2C2.35199
# Water (Seine etc) (download geojson version for smooth code), for prettier maps:https://data.iledefrance.fr/explore/dataset/reseau-hydrographique-principal-simplifie-dile-de-france1/export/
# Arrondissements: https://www.data.gouv.fr/datasets/arrondissements-1?resource_id=4765fe48-35fd-4536-b029-4727380ce23c
# Parks: https://opendata.paris.fr/explore/assets/espaces_verts/export/

#### 1. Environment ####

# EVERYONE MUST SPECIFY ITS OWN 
# Then, please comment your line when pushing on git so that we don't have to
# type it down each time 

# Here, we can put the path to the folder with the data and not rename the data
# so that the call is the same afterwards

# Adele's path:
# data_path <- "C:/Users/minia/Desktop/masters/m2_sqd/MQS/data/final_project"



#### 2. Packages ####

# To load packages
# Everytime you use a new package, please put it here so the code runs smoothly

library(haven)
library(tidyr)
library(dplyr)
library(readr)
library(sf)
# Easier to clean and to harmonize variable names and formats
library(janitor)
library(ggplot2)


#### 3. Import ####

# For the code to run: download the data to CSV for toilets and Json for iris 
# and do not rename it

iris <- st_read(paste0(data_path, "/iris.geojson")) |>
  clean_names()
toilettes <- read_delim(file = paste0(data_path, "/sanisettesparis.csv"), delim = ";")|>
  clean_names()



#### 4. Toilet location ####

# To split the coordinates into latitudes and longitudes 
toilettes <- toilettes |>
  separate(geo_point_2d, into = c("latitude", "longitude"), sep = ",")

# Longitude and Latitude must be inverted here
toilettes_geom <- st_as_sf(toilettes, 
         coords = c("longitude", "latitude"), 
         crs = 4326 # specify the projection; WGS84 is a standard projection for global mapping. 
)


#### 5. Adele: by night, by day maps ####

# One of the ideas: show the difference in toilet accessibility by day and 
# by night, to see whether toilets are only available 24/7 in some areas

# First, I recode the opening hours to only 2 categories 
# To have a preview (only once):
# table(toilettes$horaire)

toilettes_geom_bnbd <- toilettes_geom |> 
  mutate(horaire = case_when(
    horaire == "24/24h" ~ "night",
    TRUE ~ "day")
  )

# Then the map (by day)
# Filter the IRIS on Paris only 

iris_adele <- iris |> 
  filter(startsWith(code_insee, "75"))

# I also added the Seine to make it prettier (and also because it helps differenciate
# "rive gauche" from "rive droite" visually, and to identify which arrondissement
# is which) 

water <- st_read(paste0(data_path, "/reseau-hydrographique-principal-simplifie-dile-de-france1.geojson")) |>
  clean_names()

# And also the arrondissement borders to have a easier map to read

ardt <- st_read(paste0(data_path, "/arrondissements.geojson")) |>
  clean_names()

# Last, I added the parks and green spaces because schedules of public toilets 
# opening often depend on park openings. Both toilets and parks are linked so 
# I thought useful to represent it 

parks <- st_read(paste0(data_path, "/espaces_verts.geojson")) |>
  clean_names()

# Step needed to center the map on Paris: st_bbox(iris)
st_bbox(iris_adele)

# Plot the toilets locations
ggplot() +
  # display IRIS as a layer
  geom_sf(data = iris_adele,
          fill = "light yellow",
          size = 0.01,
          color = "#D3D3D3"
  ) +
  
  # Adding the arrondissement here
  # Choice of colors based on this: https://htmlcolorcodes.com/colors/shades-of-gray/
  geom_sf(data = ardt,
          size = 0.02,
          color = "#36454F"
  ) +
  
  # Adding the parks
  # Choice of colors based on this: https://htmlcolorcodes.com/colors/shades-of-green/
  geom_sf(data = parks,
          fill = "#AFE1AF"
  ) +
  
  # Rivers here
  # Color was chosen here: https://www.toutes-les-couleurs.com/en/blue-color.php
  geom_sf(data = water, color = "#5472AE", linewidth = 0.6) +
  
  # add toilets as another layer
  geom_sf(data = toilettes_geom_bnbd, 
          color = "dark green",    
          size = 0.5,       
          alpha = 0.5       # set transparency
  ) + 
  coord_sf(
    xlim = st_bbox(iris_adele)[c("xmin", "xmax")],
    ylim = st_bbox(iris_adele)[c("ymin", "ymax")]
  ) +
  theme_void() +
  labs(title = "Toilets available during the day in Paris")

# I can't add more info on the map as my computer is already slowing down at this point

# Then, the map by night
# First filter only toilets available at nightime

# Then, adapt colors to represent nighttime



