#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Load Packages ----------------------------------------------------------------
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
suppressMessages({
  library(shiny)
  library(shinythemes)
  library(leaflet)
  library(maps)
  library(rintrojs)
  library(sf)
  library(dplyr)
  library(leafem)
  library(leaflet.extras)
  library(leaflet.extras2)
})
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Load Data --------------------------------------------------------------------
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
load("combined.RData")

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Add state boundaries ---------------------------------------------------------
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
states <- st_as_sf(map("state", plot = FALSE, fill = TRUE))
states <- st_transform(states, st_crs(combined))


#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Species Groups Colors --------------------------------------------------------
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

species_colors <- c("Mackerel/Cobia" = "#298c1d",
                    "Mackerel/Cobia, Reef Fish, Spiny Lobster, Shrimp" = "#E69F00",
                    "Reef Fish" = "#1c52d9",
                    "Shrimp" = "#CC79A7",
                    "Spiny Lobster" = "#34ebeb")




#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Simplify Jurisdictional Boundaries -------------------------------------------
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~


boundary_names <- c("Federal Waters Boundary Line",
                    "Reef Fish Jurisdictional Boundary Line",
                    "Spanish Mackerel Gulf",
                    "King Mackerel Western Zone",
                    "King Mackerel Northern Zone",
                    "King Mackerel Southern Zone")

# Keep original data intact
combined_display <- combined

# Identify jurisdictional boundary rows
boundary_rows <- which(combined_display$Name %in% boundary_names)

# Project boundaries to meters
boundary_sf <- combined_display[boundary_rows, ] %>%
  st_transform(5070)

# Simplify geometries (100-meter tolerance)
boundary_sf <- st_simplify(boundary_sf, dTolerance = 100, preserveTopology = TRUE)

# Transform back to WGS84
boundary_sf <- st_transform(boundary_sf, 4326)

# Replace only boundary geometries in display copy
st_geometry(combined_display)[boundary_rows] <- st_geometry(boundary_sf)

# Royal Red Exception: Separate line from polygons
royal_red_line_sf <- combined_display %>%
  filter(Name == "Royal Red 100-Fathom Exemption")

other_polygons <- combined_display %>%
  filter(Name != "Royal Red 100-Fathom Exemption")