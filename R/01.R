#####################################################################
################ Analysis of public toilets in Paris ################
######################## Group 1, Subgroup 1 ########################
#####################################################################

#### 0. Data download ####

# IRIS (download geojson version for smooth code): https://data.iledefrance.fr/explore/dataset/iris/export/
# Toilets (download csv version for smooth code): https://opendata.paris.fr/explore/assets/sanisettesparis/export/?disjunctive.type=&disjunctive.arrondissement=&disjunctive.horaire=&disjunctive.acces_pmr=&disjunctive.relais_bebe=&disjunctive.statut=&basemap=jawg.dark&location=12%2C48.85987%2C2.35199
# Water (Seine etc) (download geojson version for smooth code), for prettier maps:https://data.iledefrance.fr/explore/dataset/reseau-hydrographique-principal-simplifie-dile-de-france1/export/
# Arrondissements: https://www.data.gouv.fr/datasets/arrondissements-1?resource_id=4765fe48-35fd-4536-b029-4727380ce23c
# Parks: https://opendata.paris.fr/explore/assets/espaces_verts/export/
# Demographic data: https://www.insee.fr/fr/statistiques/8647014#consulter

#### 1. Environment ####

# EVERYONE MUST SPECIFY ITS OWN 
# Then, please comment your line when pushing on git so that we don't have to
# type it down each time 

# Here, we can put the path to the folder with the data and not rename the data
# so that the call is the same afterwards

# Adele's path:
# data_path <- "C:/Users/minia/Desktop/masters/m2_sqd/MQS/data/final_project"

# Alice's path:
# data_path <- "C:/Users/alice/Documents/13_M2_SQD/Methods_QS/HY_finalproject"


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

##### 5.1 By day #####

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
day_map <- ggplot() +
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
          fill = "#C1E1C1"
  ) +
  
  # Rivers here
  # Color was chosen here: https://www.toutes-les-couleurs.com/en/blue-color.php
  geom_sf(data = water, color = "#5472AE", linewidth = 0.6) +
  
  # add toilets as another layer
  geom_sf(data = toilettes_geom_bnbd, 
          color = "#355E3B",    # the color looks a lot like the parks, maybe more contrast needed?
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


##### 5.2 By night #####

# First filter only toilets available at nightime

toilettes_geom_bnbd_night <- toilettes_geom_bnbd |> 
  filter(horaire == "night")

# Then, adapt colors to represent nighttime

night_map <- ggplot() +
  geom_sf(data = iris_adele,
          fill = "#24445C",
          size = 0.01,
          color = "#56739A"
  ) +

  geom_sf(data = ardt,
          size = 0.02,
          color = "#E5E4E2"
  ) +
  
  geom_sf(data = parks,
          fill = "#355E3B"
  ) +
  
  geom_sf(data = water, color = "#26619C", linewidth = 0.6) +
  
  geom_sf(data = toilettes_geom_bnbd_night, 
          color = "#FDDA0D",    
          size = 0.5,       
          alpha = 0.5       # set transparency
  ) + 
  coord_sf(
    xlim = st_bbox(iris_adele)[c("xmin", "xmax")],
    ylim = st_bbox(iris_adele)[c("ymin", "ymax")]
  ) +
  theme_void() +
  labs(title = "Toilets available during the night in Paris")

##### 5.3 Combination of the maps #####

combined <- ggpubr::ggarrange(day_map, night_map, nrow=2, ncol=2,
                              labels = c("Day map", "Night map"))

print(combined)

# Export the combined map
ggsave("by_day_by_night.png", plot = combined, 
       width = 9, height = 9, 
       dpi = 300 # resolution
)


#### 6. Alice: Chloropleth map of toilets by arrondissement ####

# To get a better sense of the toilets repartition,
# I did two Chloropleth maps of toilets by arrondissement.
# The first one is in absolute numbers by arrondissement.
# The second one is a toilet ratio by 10,000 inhabitants,
# highlighting the population's density

##### 6.1. Create a variable to count the number of toilets by arrondissement #####

toilet_counts <- toilettes_geom %>%
  st_drop_geometry() %>%
  group_by(arrondissement) %>%
  summarise(n_toilets = sum(!is.na(arrondissement)))
# Set the arrondissement as integer
toilet_counts$arrondissement <- as.integer(toilet_counts$arrondissement) # setting as integer type

# Modifying the arrondissement geometry dataframe
# so as to have a common arrondissement variable
ardt_edit <- ardt %>%
  select(n_sq_ar, l_ar, geometry, c_arinsee) %>%
  mutate(arrondissement = paste0("750", 
    substr(as.character(ardt$n_sq_ar), 8, 10), sep="")) %>%
    # creating an arrondissement variable compatible with the toilet_counts dataframe
  select(-n_sq_ar)
# Set the arrondissement as integer here too
ardt_edit$arrondissement <- as.integer(ardt_edit$arrondissement) 

# Join the toilet counts to the arrondissement boundaries
toilet_counts_arr <- ardt_edit %>%
  left_join(toilet_counts,
            by = "arrondissement")

##### 6.2. Chloropleth Map of Toilet counts by arrondissement in Paris #####

# To have an idea of the toilet counts distribution
# hist(toilet_counts_arr$n_toilets)

# Create the map using custom breaks
toilet_count_map <- ggplot() +
  geom_sf(data = toilet_counts_arr,
          aes(fill = n_toilets), 
          size = 0.2,
          color = "white") +  
  scale_fill_distiller(type="seq", 
                       palette = "Greys",
                       breaks = c(10, 20, 30, 40, 50, 60, 70), # specify custom breaks
                       direction = 1,
                       ) +
  geom_sf_label(data = ardt_edit,
                aes(label = l_ar),          # add a layer of labels using the nhood variable
                 size = 3,                # size of the label text
                 color = "black",           # color of the text
                 fill = "white",            # background fill color
                 label.padding = unit(0.1, "lines"),  # padding around the text
                 linewidth = 0,            # thickness of the border around the label
                 alpha = 0.5) +               # set transparency of the background
  theme_void() +
  labs(fill = "Toilet Count",
       title = "Toilet counts by arrondissement in Paris")

##### 6.3. Creating a measure to have a ratio numbers of Toilets by 10,000 inhabitants in Paris #####

# Downloading demographic data
demo_data <- read_delim(file = paste0(data_path, "/base-ic-evol-struct-pop-2022.csv"), delim = ";") %>%
  clean_names() 

demo_data_paris <- demo_data %>%
  filter(startsWith(com, "75")) %>%
  select(iris, com, p22_pop)         # Keeping only the data on population numbers
# Same number of rows than iris_adele (992), so it is coherent

# Create a dataframe for population by arr
pop_count_arr <- demo_data_paris %>%
  group_by(com) %>%
  summarise(pop_arr = sum(p22_pop))

# Join attributes (population count) to geometry at the arrondissement level
arr_joined <- merge(
  x = ardt_edit,  
  y = pop_count_arr,
  by.x = "c_arinsee",
  by.y = "com",
  all.x = TRUE
)
# Validate geometries
arr_joined <- st_make_valid(arr_joined)
# Making sure arrondissement variable is integer 
arr_joined$arrondissement <- as.integer(arr_joined$arrondissement)

# Create a measure of toilet counts relative to population density
toilet_ratio_arr <- arr_joined %>%
  left_join(toilet_counts,
            by = "arrondissement") %>%
  mutate(toilet_pop_ratio = n_toilets/pop_arr*10000)

##### 6.4. Chloropleth Map of Toilet ratio for 10,000 inhabitants by arrondissement #####

# To have an idea of toilet ratio distribution:
# hist(toilet_ratio_arr$toilet_pop_ratio)

# Visualize as a Chloropleth map this toilet ratio for 10,000 inhabitants
toilet_ratio_map <- ggplot() +
  geom_sf(data = toilet_ratio_arr,
          aes(fill = toilet_pop_ratio), 
          size = 0.2,
          color = "white") +  
  scale_fill_distiller(type="seq", 
                       palette = "Greys",
                       direction = 1,
                       ) +
  geom_sf_label(data = ardt_edit,
                aes(label = l_ar),          # add a layer of labels using the nhood variable
                 size = 3,                  # size of the label text
                 color = "black",           # color of the text
                 fill = "white",            # background fill color
                 label.padding = unit(0.1, "lines"),  # padding around the text
                 linewidth = 0,             # thickness of the border around the label
                 alpha = 0.5) +             # set transparency of the background
  theme_void() +
  labs(fill = "Toilets Ratio",
       title = "Toilets ratio for 10,000 inhabitants by arrondissement in Paris")

##### 6.5. Export the two maps #####

ggsave("toilet_counts_by_arr.png",
      plot = toilet_count_map, 
      width = 9, height = 9, 
      dpi = 300 # resolution
)

ggsave("toilet_ratio_by_arr.png",
      plot = toilet_ratio_map, 
      width = 9, height = 9, 
      dpi = 300 # resolution
)


#### 7. Toilets compared to each Mayor's Political Affiliation ####

##### 7.1. Create Mayor's political affiliation dataframe #####

# As there were no open database listing each final Mayor's political party,
# But only data on the voting results by census tract 
# without mention of political party of candidates,
# I decided to create a small dataframe from the results, easy to check by others.

# Creating a vector with each Arrondissement Mayor's Name
Mayors_name <- c("Ariel Weil", "Ariel Weil", "Ariel Weil", "Ariel Weil",
                 # Paris Centre gathers the 4 first arrondissement
                 "Florence Berthout", "Jean-Pierre Lecoq", "Rachida Dati",
                 "Catherine Lécuyer", "Delphine Bürkli", "Alexandra Cordebard",
                 "David Belliard", "Lucie Castets", "Jérôme Coumet",
                 "Carine Petit", "Philippe Goujon", "Jérémy Redler",
                 "Geoffroy Boulard", "Éric Lejoindre", "François Dagnaud",
                 "Éric Pliez")

# Creating a vector with each Arrondissement Mayor's Political Party
Mayors_party <- c("Parti Socialiste", "Parti Socialiste", "Parti Socialiste", "Parti Socialiste",
                  # Paris Centre gathers the 4 first arrondissement
                  "Horizons", "Les Républicains", "Les Républicains",
                  "Les Républicains", "Horizons", "Parti Socialiste",
                  "Les Ecologistes", "Divers Gauche", "Divers Gauche",
                  "Les Ecologistes", "Les Républicains", "Les Républicains",
                  "Les Républicains", "Parti Socialiste", "Parti Socialiste",
                  "Divers Gauche")

# Creating a dataframe with Mayor's name and political party by arrondissement
Mayors_arr <- data.frame(
  arrondissement = sort(ardt_edit$arrondissement),
  Mayors_name = as.factor(Mayors_name),
  Mayors_Party = as.factor(Mayors_party))

# Check if each Mayor correspond to the arrondissement
# head(Mayors_arr, 20)

##### 7.2. Create a PropSymbol and Choropleth Map #####

# Create arrondissement centroids in order to create a PropSymbol Map
ardt_cent <- st_centroid(ardt_edit)

# Join the centered toilet counts to the mayors' political affiliation
Mayors_toilet_cent <- ardt_cent %>%
  left_join(toilet_counts, by = "arrondissement") %>%
  left_join(Mayors_arr, by = "arrondissement") %>%
  arrange(desc(n_toilets)) # sort to ensure small points would be plotted in front of big points

Mayors_toilet_shapes <- ardt_edit %>%
  left_join(toilet_counts, by = "arrondissement") %>%
  left_join(Mayors_arr, by = "arrondissement")

# Set the color manual for each political party
cols <- c("Parti Socialiste" = "hotpink",
          "Les Républicains" = "navy",
          "Divers Gauche" = "lightpink",
          "Horizons" = "royalblue",
          "Les Ecologistes" = "lightgreen")

# Create the choropleth map (fill color, Political Party) 
# combined with the proportional symbol map (size, toilet counts) 
Mayors_toilet_count_map <- ggplot() +
  geom_sf(data = ardt_edit,                # first layer for Paris geometry
          size = 0.2,                      # size of arrondissement boundaries
          color = "white"                  # colour of the boundaries
          ) +
  geom_sf(data = Mayors_toilet_shapes,     # second layer for Mayor's Political Party
          aes(fill = Mayors_party),        # choose Political Party as main variable
          size = 0.2,                      # size of boundaries
          color = "white"                  # colour of boundaries
  ) +
  scale_fill_manual(values = cols          # specify the color manual chosen before
  ) +
  geom_sf(data = Mayors_toilet_cent,       # third layer for centered circles showing the toilet counts
          aes(size = n_toilets),           # choose toilet count as main variable
          shape = 21,                      # shape of symbol: here circle
          fill = "white",                  # colour of the symbol
          alpha = 1,                       # no transparency
          color = "lightgrey"              # boundary of the symbol
  ) +                                      
  scale_size(range = c(1, 20)              # specify the range of symbol sizes
  ) +
  geom_sf_label(data = Mayors_toilet_cent,
                aes(label = n_toilets),    # add a layer to show the number of toilets
                 size = 3,                 # size of the label text
                 color = "black",          # color of the text
                 fill = "white",           # background fill color
                 label.padding = unit(0.1, "lines"),  # padding around the text
                 linewidth = 0,            # thickness of the border around the label
                 alpha = 0.5               # set transparency of the background
  ) +
  theme_void() +
  guides(fill = guide_legend(title = "Mayor's Political affiliation"), 
         size = guide_legend(title = "Toilet Count")) +     # combine legends
  labs(title = "Choropleth/Proportional Symbol Map of Toilets in Paris")

##### 7.3. Export the Map #####

ggsave("Politic_toilet_counts_by_arr.png",
      plot = Mayors_toilet_count_map, 
      width = 9, height = 9, 
      dpi = 300 # resolution
)