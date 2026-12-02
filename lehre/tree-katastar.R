
library(tidyverse)
library(sf)
library(httr2)

# Vienna tree register (Baumkataster)
# url <- "https://data.wien.gv.at/daten/geo"
# 
# response <- request(url) |>
#   req_url_query(
#     service = "WFS",
#     request = "GetFeature",
#     version = "1.1.0",
#     typeName = "ogdwien:BAUMKATOGD",
#     srsName = "EPSG:4326",
#     outputFormat = "csv"
#   ) |>
#   req_perform()
# 
# # Read downloaded CSV
# trees_raw <- read_csv(
#   I(resp_body_string(response)),
#   show_col_types = FALSE,
#   name_repair = "unique"
# )

trees_raw <- read_csv("teaching/katastar-Nov-2026.csv")
sample <- trees_raw |> filter(PFLANZJAHR!= 0) |> slice(grep("Gemeine Fichte", GATTUNG_ART)) 
sample |> ggplot(aes(x = 2026-PFLANZJAHR, y = STAMMUMFANG)) + geom_point() + facet_wrap(~GATTUNG_ART) + geom_smooth(method="lm")

trees_sf <- trees_raw |>
  mutate(geometry = st_as_sfc(SHAPE, crs = 4326)) |>
  st_as_sf(sf_column_name = "geometry")

trees_sf |> slice(grep("Schlangenhautkiefer", GATTUNG_ART)) |> write_csv("Schlangenhautkiefern.csv")
trees_sf |> filter(PFLANZJAHR!= 0) |> slice(grep("Picea pungens 'Glauca'", GATTUNG_ART)) |> write_csv("Blaufichten.csv")
trees_sf |> filter(PFLANZJAHR!= 0) |> slice(grep("Gemeine Fichte", GATTUNG_ART)) |> write_csv("Gemeine-fichten.csv")

sample <- trees_sf |> filter(PFLANZJAHR!= 0) |> slice(grep("Gemeine Fichte", GATTUNG_ART)) 
sample |> ggplot(aes(x = 2026-PFLANZJAHR, y = STAMMUMFANG)) + geom_point() + facet_wrap(~GATTUNG_ART) + geom_smooth(method="lm")



# Prepare variables
trees <- trees_raw |>
  transmute(
    tree_id = BAUM_ID,
    district = BEZIRK,
    street = OBJEKT_STRASSE,
    species = GATTUNG_ART,
    
    planting_year = parse_number(as.character(PFLANZJAHR)),
    
    # Approximate age in years
    age = year(Sys.Date()) - planting_year,
    
    # Trunk circumference (usually cm)
    circumference = as.numeric(STAMMUMFANG),
    
    # Keep the original text representation as well
    circumference_text = STAMMUMFANG_TXT,
    
    height = BAUMHOEHE,
    crown_diameter = KRONENDURCHMESSER,
    
    tree_number = BAUMNUMMER
  )

# Inspect
glimpse(trees)
summary(trees$age)
summary(trees$circumference)


library("leaflet")
library(leaflet)
sample |> leaflet() |> addTiles() |> addCircleMarkers(radius=3, fill="#12552B")
