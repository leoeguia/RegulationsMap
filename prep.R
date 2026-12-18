# #~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# # Load Packages ----------------------------------------------------------------
# #~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# 
# library(shiny)
# library(shinythemes)
# library(leaflet)
# library(sf)
# library(maps)
# library(dplyr)
# 
# 
# #~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# # 1. READ DATA -----------------------------------------------------------------
# #~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# rm(list=ls())
# df <- read.csv("GOM_Areas_Regulations_Combo.csv")
# 
# #Shapefile Data
# newdat <- st_read("GOM_Fishery/GOM_FMA_Combo.shp",quiet = TRUE)
# newdat <- st_transform(newdat, 4326)
# 
# #Federal Waters
# fedwaters <- st_read("GOM_FedWatersBoundary/MSA_FMC_GOM_FedWaters.shp",quiet = TRUE)
# fedwaters <- st_transform(fedwaters, 4326)
# 
# #Reef Fish Boundary
# #reef_bound <- st_read("MSA_FMC_GOM_Fedwaters_ReefFish/MSA_FMC_GOM_Fedwaters_ReefFish.shp",quiet = TRUE)
# reef_bound <- st_read("9nmi_Gulf_Reef_Fish_Boundary/Gulf_Reef_Fish_9nmi_ln.shp",quiet = TRUE)
# reef_bound <- st_transform(reef_bound, 4326)
# 
# #Cobia Boundary
# cobia_bound <- st_read("cobia/cobia_new_po.shp",quiet = TRUE)
# cobia_bound <- st_transform(cobia_bound, 4326)
# 
# #L&W Pinnacles and Scamp Reef
# lw_scamp <- st_read("LWPinnacles/L_&_W_Pinnacles_and_Scamp_Reef.shp",quiet = TRUE)
# lw_scamp <- st_transform(lw_scamp, 4326)
# 
# #Lobster Trap
# lobster <- st_read("lobster_trap_gear/lobster_trap_gear_po.shp",quiet = TRUE)
# lobster <- st_transform(lobster, 4326)
# 
# #Texas Closure Updated
# texas <- st_read("texas_closure_sf/Texas_po.shp",quiet = TRUE)
# texas <- st_transform(texas, 4326)
# 
# 
# #Texas Closure Exemption Updated
# texas_exemp <- st_read("texas_closure_sf/Texas_except_po.shp",quiet = TRUE)
# texas_exemp <- st_transform(texas_exemp, 4326)
# 
# #Seasonal Longline Closure
# season_ll <- st_read("gulf_reefll_seasonal_sf_0/Gulf_ReefLL_seasonal_po.shp",quiet = TRUE)
# season_ll <- st_transform(season_ll, 4326)
# 
# #Longline Buoy Restriction
# ll_buoy <- st_read("reef_fish_longline_buoy/shapefile_reef_fish_longline_buoy_gear_po_GOMx_SERO.shp",quiet = TRUE)
# ll_buoy <- st_transform(ll_buoy, 4326)
# 
# #Reef Fish Stressed Area
# rf_stressed <- st_read("shapefile_reef_fish_stressed_gomx_sero/shapefile_reef_fish_stressed_po_GOMx_SERO.shp",quiet = TRUE)
# rf_stressed <- st_transform(rf_stressed, 4326)
# 
# #~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# # 2. FUNCTION TO PARSE COORDINATES FROM df -------------------------------------
# #~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# 
# parse_coords <- function(x) {
# 
#   if (is.na(x) || trimws(x) == "") {
#     return(NULL)
#   }
# 
#   # Fix mangled degree/minute characters
#   x <- gsub("┬░", "°", x, fixed = TRUE)
#   x <- gsub("ΓÇ▓", "'", x, fixed = TRUE)
# 
# 
#   ## DMS format -----
# 
# 
#   if (grepl("°", x, fixed = TRUE)) {
# 
#     pairs <- unlist(regmatches(x,gregexpr("[0-9]+\\.?[0-9]*°[0-9]+\\.?[0-9]*'\\s*,\\s*[0-9]+\\.?[0-9]*°[0-9]+\\.?[0-9]*'",x)))
# 
#     coords <- do.call(rbind,lapply(pairs, function(p) {
# 
#         nums <- as.numeric(unlist(regmatches(p,gregexpr("[0-9]+\\.?[0-9]*",p))))
# 
#         lat <- nums[1] + nums[2] / 60
#         lon <- -(nums[3] + nums[4] / 60)
# 
#         c(lon, lat)
#       }))
# 
#   } else {
# 
# 
#     ## Decimal format -----
# 
# 
#     pairs <- strsplit(x, ",")[[1]]
# 
#     pairs <- gsub("^[[:space:]]*[A-Z]:[[:space:]]*","",pairs)
# 
#     nums <- as.numeric(unlist(lapply(pairs, function(p) {
# 
#           as.numeric(unlist(regmatches(p,gregexpr("-?[0-9]+\\.?[0-9]*",p))))
# 
#         })))
# 
#     coords <- matrix(nums,ncol = 2,byrow = TRUE)
# 
#     # Decimal coordinates are west longitude
#     coords[, 1] <- -abs(coords[, 1])
# 
#   } #else
# 
#   ## Close polygon -----
#   if (!all(coords[1, ] == coords[nrow(coords), ])) {
# 
#     coords <- rbind(coords, coords[1, ])
# 
#   }
# 
#   coords
# } #parse_coords
# 
# 
# #~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# # 3. CREATE POLYGONS FROM THE CSV COORDINATES ----------------------------------
# #~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# 
# coords <- lapply(df$BCoords_LAT_LON,parse_coords)
# 
# has_coords <- !sapply(coords,is.null)
# 
# df_map <- df[has_coords, ]
# coords_map <- coords[has_coords]
# 
# 
# #~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# # 4. FIX THE THREE INVALID POLYGONS --------------------------------------------
# #~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# 
# # ID 5
# coords_map[[5]] <- coords_map[[5]][c(1:8, 9, 11, 10, 12),]
# 
# # ID 7
# coords_map[[7]] <- coords_map[[7]][c(1, 2, 4, 5, 3, 6),]
# 
# # ID 36
# coords_map[[24]] <- coords_map[[24]][c(1, 3, 2, 4, 5),]
# 
# 
# #~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# # 5. CREATE sf OBJECT FROM CSV COORDINATES -------------------------------------
# #~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# 
# df_sf <- st_sf(df_map,geometry = st_sfc(lapply(coords_map,function(x) {
# 
#         st_polygon(list(x))
# 
#       }), crs = 4326))
# 
# 
# # Check geometry
# stopifnot(all(st_is_valid(df_sf)))
# 
# #~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# # 6. CREATE MATCHING NAMES -----------------------------------------------------
# #~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# 
# # Names in df_sf
# df_sf <- df_sf %>%
#   mutate(match_name = Name)
# 
# 
# # Names in newdat
# newdat <- newdat %>%
#   mutate(match_name = recode(Name,"East Flower Garden Bank" = "East Flower Garden Banks",
#                                   "West Flower Garden Bank" = "West Flower Garden Banks",
#                                   "Pulley Ridge" = "Pulley Ridge HAPC",
#                                   "KingMackarel Western Zone" = "King Mackarel Western Zone",
#                                   "KingMackarel Florida West Coast Northern" = "King Mackarel Northern Zone",
#                                   "KingMackarel Florida West Coast Southern" = "King Mackarel Southern Zone"))
# 
# df_sf %>%
#   st_drop_geometry() %>%
#   filter(Name %in% c("Pulley Ridge HAPC","East Flower Garden Banks","West Flower Garden Banks")) %>%
#   select(Name, match_name)
# #~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# # 7. CLEAN UP THE DISPLAY NAMES IN THE NEW SHAPEFILE ---------------------------
# #~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# 
# newdat$Name[newdat$Name == "KingMackarel Western Zone"] <- "King Mackerel Western Zone"
# 
# newdat$Name[newdat$Name == "KingMackarel Florida West Coast Northern"] <- "King Mackerel Florida West Coast Northern"
# 
# newdat$Name[newdat$Name == "KingMackarel Florida West Coast Southern"] <- "King Mackerel Florida West Coast Southern"
# 
# 
# #~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# # 8. IDENTIFY UNIQUE NEW POLYGONS ----------------------------------------------
# #~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# 
# # Tortugas has five polygons with the same name, so handle those separately
# 
# newdat_unique <- newdat %>%
#   filter(Name != "Tortugas Shrimp Sanctuary")
# 
# #~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# # 9. REPLACE OLD CSV GEOMETRY WITH NEW SHAPEFILE GEOMETRY ----------------------
# #~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# 
# # Start with ALL regulatory records from df
# combined <- df
# 
# # Match each df record to its corrected geometry in df_sf using the unique Name field
# df_index <- match(combined$Name,df_sf$Name)
# 
# # Add the corrected df_sf geometry to the matching df rows
# # Rows without coordinates will initially have no geometry
# combined <- st_as_sf(combined,geometry = st_geometry(df_sf)[df_index], crs = 4326)
# 
# # Create the matching key
# combined <- combined %>%
#   mutate(match_name = Name)
# 
# 
# # Replace geometry with newdat geometry for areas where there is exactly ONE matching polygon in newdat
# 
# newdat_one <- newdat %>%
#   add_count(match_name) %>%
#   filter(n == 1)
# 
# new_index <- match(combined$match_name, newdat_one$match_name)
# 
# has_new_geometry <- !is.na(new_index)
# 
# combined$geometry[has_new_geometry] <-st_geometry(newdat_one)[new_index[has_new_geometry]]
# 
# #~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# # 10. ADD MULTI-POLYGON AREAS FROM NEW SHAPEFILE -------------------------------
# #~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# 
# # These areas have multiple polygons in newdat but only one regulatory record in df.
# multi_names <- c("Reef Fish Stressed Area","King Mackarel Western Zone","King Mackarel Northern Zone","King Mackarel Southern Zone")
# 
# 
# # Get the df attributes and create the matching key
# multi_attributes <- df %>%
#   filter(Name %in% multi_names) %>%
#   mutate(match_name = Name)
# 
# 
# # Get the newdat polygons
# multi_polygons <- newdat %>%
#   filter(match_name %in% multi_names)
# 
# 
# # Remove the empty df records for these areas from combined
# combined <- combined %>%
#   filter(!Name %in% multi_names)
# 
# 
# # Attach the df attributes to each newdat polygon
# multi_polygons <- multi_polygons %>%
#   left_join(multi_attributes %>%
#       st_drop_geometry(),
#       by = "match_name",
#       suffix = c(".newdat", ""))
# 
# 
# # Keep the df attributes plus the newdat geometry
# multi_polygons <- multi_polygons %>%
#   select(all_of(names(df)),geometry)
# 
# 
# # Add the multi-polygon areas to combined
# combined <- bind_rows(combined,multi_polygons)
# 
# 
# # Recreate the matching key
# combined <- combined %>%
#   mutate(match_name = Name)
# 
# combined %>%
#   filter(Name %in% c("Reef Fish Stressed Area",
#                      "King Mackarel Western Zone",
#                      "King Mackarel Northern Zone",
#                      "King Mackarel Southern Zone")) %>%
#   mutate(has_geometry = !st_is_empty(geometry)) %>%
#   st_drop_geometry() %>%
#   count(Name, has_geometry)
# 
# 
# #~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# # 11. ADD SPECIES-GROUP FILTER -------------------------------------------------
# #~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# 
# combined <- combined %>%
#   mutate(Species_Group_Filter = case_when(Species_Group ==
#                                             "Mackerel/Cobia, Reef Fish, Spiny Lobster, Shrimp" ~
#                                             "Mackerel/Cobia;Reef Fish;Spiny Lobster;Shrimp",
#                                           TRUE ~ Species_Group))
# 
# 
# #~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# # 12. HANDLE THE FIVE TORTUGAS SHRIMP SANCTUARY POLYGONS -----------------------
# #~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# 
# # Get the five Tortugas polygons from newdat
# tortugas_new <- newdat %>%
#   filter(Name == "Tortugas Shrimp Sanctuary")
# 
# 
# 
#   ## Determine southwest → northeast order -----
# 
#   tortugas_centroids <- st_centroid(tortugas_new$geometry)
# 
#   tortugas_new <- tortugas_new %>%
#     mutate(centroid_lon = st_coordinates(tortugas_centroids)[, 1],
#            centroid_lat = st_coordinates(tortugas_centroids)[, 2]) %>%
#     arrange(centroid_lon,centroid_lat)
# 
# 
# 
#   ## Assign the df records in southwest → northeast order -----
# 
#   tortugas_new$df_name <- c("Tortugas Shrimp Sanctuary NFGHP",
#                             "Tortugas Shrimp Sanctuary WGV",
#                             "Tortugas Shrimp Sanctuary TUVW",
#                             "Tortugas Shrimp Sanctuary FQUT",
#                             "Tortugas Shrimp Sanctuary NFGHP")
# 
# 
#   # Check the assignment before proceeding
#   tortugas_new %>%
#     st_drop_geometry() %>%
#     select(Name,centroid_lon,centroid_lat,df_name)
# 
# 
# 
#   ## Get the regulatory attributes from df -----
# 
# 
#   tortugas_attributes <- df %>%
#     filter(Name %in% unique(tortugas_new$df_name))
# 
# 
#   tortugas_new <- tortugas_new %>%
#     left_join(tortugas_attributes,by = c("df_name" = "Name"))
# 
# 
# 
#   ## Replace geometry for the four existing Tortugas records -----
# 
#   for (i in 1:4) {
# 
#     idx <- which(combined$Name == tortugas_new$df_name[i])
#     combined$geometry[idx] <-tortugas_new$geometry[i]
# 
#   }
# 
# 
#   ## Add the fifth polygon as NFGHP2 -----
# 
#   nfgp2 <- combined %>%
#     filter(Name == "Tortugas Shrimp Sanctuary NFGHP") %>%
#     mutate(Name = "Tortugas Shrimp Sanctuary NFGHP2", geometry = tortugas_new$geometry[5])
# 
# 
#   combined <- bind_rows(combined,nfgp2)
# 
#   ##Check
#   tortugas_new %>%
#     st_drop_geometry() %>%
#     select(Name,centroid_lon,centroid_lat,df_name)
# 
#   valid <- st_is_valid(combined)
# 
#   combined %>%
#     st_drop_geometry() %>%
#     mutate(row = row_number(),
#            valid = valid,
#            reason = st_is_valid(combined, reason = TRUE)) %>%
#     filter(!valid) %>%
#     select(row, Name, reason)
# 
#   # How many records do we have?
#   nrow(combined)
# 
#   # Compare original and final area names
#   setdiff(df$Name, combined$Name)
# 
#   # Anything in combined that wasn't in the original df?
#   setdiff(combined$Name, df$Name)
# 
#   # Check for duplicate names
#   combined %>%
#     count(Name) %>%
#     filter(n > 1) %>%
#     arrange(desc(n))
# 
# 
# #~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# # 13. ADD ADDITIONAL MANAGEMENT AREAS AND HAPCS --------------------------------
# #~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# 
# # #Reef Fish Federal Boundary Line
# # combined$geometry[44] <- reef_bound$geometry
# 
# #Federal Waters Boundary Line
# combined$geometry[45] <- fedwaters$geometry
# 
# #Cobia Management Area
# combined$geometry[46] <- cobia_bound$geometry[3]
# 
# #L&W Pinnacles and Scamp Reef
# combined$geometry[51] <- lw_scamp$geometry
# 
# #Updated Texas Closure
# combined$geometry[8] <- texas$geometry
# 
# #Reef Fish Bottom Longline Seasonal Prohibition
# combined$geometry[6] <- season_ll$geometry
# 
# 
# ## Multi-polygon areas -----
# 
# #Reef Fish Longline and Buoy Gear Restricted Area
# ll_buoy_merged <- st_union(ll_buoy)
# ll_buoy2 <- st_sf(Name = "Reef Fish Longline and Buoy Gear Restricted Area",
#                   geometry = ll_buoy_merged)
# 
# combined$geometry[5] <- ll_buoy2$geometry
# 
# #Reef Fish Stressed Area
# rf_stressed_merged <- st_union(rf_stressed)
# rf_stressed2 <- st_sf(Name = "Reef Fish Stressed Area",
#                       geometry = rf_stressed_merged)
# 
# combined$geometry[52] <- rf_stressed2$geometry
# 
# 
# 
# ## Reef Fish Boundary -----
#   ## John's Reef Fish Boundary is a series of lines and does not contain the southern boundary, so we need to extract those lines from the federal waters boundary polygon
# plot(st_geometry(fedwaters), col = NA, border = "red")
# plot(st_geometry(reef_bound), add = TRUE, col = "blue")
# 
# # Get the boundary coordinates
# fedwaters_coords <- st_coordinates(fedwaters)
# 
# # Plot and number every 10th vertex
# fedwaters_vertices <- data.frame(vertex = seq_len(nrow(fedwaters_coords)),
#                                  lon = fedwaters_coords[, 1],
#                                  lat = fedwaters_coords[, 2])
# 
# 
# plot(fedwaters_vertices$lon,fedwaters_vertices$lat,type = "l", asp = 1, xlab = "Longitude", ylab = "Latitude")
# 
# points(fedwaters_vertices$lon,fedwaters_vertices$lat, pch = 16,  cex = 0.4)
# 
# 
# # identify(fedwaters_vertices$lon, fedwaters_vertices$lat, labels = fedwaters_vertices$vertex, n = 2)
# 
# fedwaters_vertices %>%
#   filter(vertex %in% c(345, 1291, 1, 2)) %>%
#   print()
# 
# fedwaters_vertices %>%
#   filter(vertex %in% c(345, 1291, 1, 2)) %>%
#   arrange(vertex)
# 
# n <- nrow(fedwaters_coords)
# 
# 
# path1_idx <- c(345:1291)
# 
# path2_idx <- c(1,2)
# 
# path1 <- fedwaters_coords[path1_idx, 1:2]
# path2 <- fedwaters_coords[path2_idx, 1:2]
# 
# plot(fedwaters_vertices$lon, fedwaters_vertices$lat, type = "l",  asp = 1, xlab = "Longitude", ylab = "Latitude")
# 
# lines(path1, col = "blue", lwd = 2)
# lines(path2, col = "red", lwd = 2)
# 
# legend("bottomright",legend = c("Path 1", "Path 2"),col = c("blue", "red"),lwd = 2)
# 
# # Extract the desired boundary segment
# fedwaters_line_coords1 <- fedwaters_coords[c(1,2),1:2]
# fedwaters_line_coords1 <- fedwaters_line_coords1[!duplicated(as.data.frame(fedwaters_line_coords1)),]
# 
# fedwaters_line_coords2 <- fedwaters_coords[c(345:1291),1:2]
# fedwaters_line_coords2 <- fedwaters_line_coords2[!duplicated(as.data.frame(fedwaters_line_coords2)),]
# 
# # Create LINESTRING geometry
# fedwaters_line1 <- st_sfc(st_linestring(fedwaters_line_coords1),crs = st_crs(reef_bound))
# fedwaters_line2 <- st_sfc(st_linestring(fedwaters_line_coords2),crs = st_crs(reef_bound))
# 
# # Combine
# reef_bound_comb <- st_union(c(st_geometry(reef_bound), fedwaters_line1, fedwaters_line2))
# 
# # Transform to projected CRS
# reef_bound_5070 <- st_transform(reef_bound, 5070)
# fedwaters_line1_5070 <- st_transform(fedwaters_line1, 5070)
# fedwaters_line2_5070 <- st_transform(fedwaters_line2, 5070)
# 
# 
# # Combine
# rf_bound_comb <- st_union(c(st_geometry(reef_bound_5070), fedwaters_line1_5070, fedwaters_line2_5070))
# rf_bound_noded <- st_node(rf_bound_comb)
# 
# plot(st_geometry(rf_bound_noded), col = "blue", lwd = 2)
# 
# plot(st_geometry(fedwaters_line1_5070),
#      add = TRUE, col = "red", lwd = 4)
# 
# plot(st_geometry(fedwaters_line2_5070),
#      add = TRUE, col = "green", lwd = 4)
# 
# st_length(rf_bound_comb)
# 
# st_length(rf_bound_noded)
# 
# # Convert noded geometry into individual line segments
# rf_segments <- st_cast(rf_bound_noded, "LINESTRING")
# 
# # Merge connected line segments where possible
# rf_merged <- st_line_merge(rf_bound_noded)
# 
# # Count distinct connected components
# length(st_cast(rf_merged, "LINESTRING"))
# 
# rf_lines <- st_cast(rf_merged, "LINESTRING")
# 
# vapply(
#   seq_along(rf_lines),
#   function(i) nrow(st_coordinates(rf_lines[i])),
#   integer(1)
# )
# 
# rf_snapped <- st_snap(
#   rf_merged,
#   rf_merged,
#   tolerance = 100
# )
# 
# rf_snapped <- st_node(st_union(rf_snapped))
# 
# rf_bound_poly <- st_polygonize(rf_snapped)
# 
# rf_polygons <- st_collection_extract(
#   rf_bound_poly,
#   "POLYGON"
# )
# 
# st_area(rf_polygons)
# 
# # Keep the largest polygon
# largest_idx <- which.max(st_area(rf_polygons))
# 
# rf_bound <- st_sf(
#   geometry = rf_polygons[largest_idx]
# ) %>%
#   st_transform(4326)
# 
# # Plot
# plot(st_geometry(rf_bound), col = "lightblue")
# plot(st_geometry(reef_bound_comb), add = TRUE, col = 'red')
# 
# combined$geometry[44] <- rf_bound$geometry
# st_write(rf_bound, "Reef_Fish_Boundary_Polygon/Reef_Fish_Boundary_Polygon.shp")
# #~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# # 14. Lobster Traps ------------------------------------------------------------
# #~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# #Need to add combined columns to rbind to combined
# 
# lobster_merge <- st_sf("ID"= seq(from = 59, to = 118, by = 1),
#                             "Name" = paste0("Lobster Trap Gear Closed Area ", lobster$LOBSTER_ID),
#                             "MERGE_SRC" = "lobster_trap_gear",
#                             "depth_m" = "",
#                             "Regs" = "Yes",
#                             "Area_Sqkm" = 15.3,
#                             "AreaSQMile" = 5.9,
#                             "Type" = "FMA",
#                             "ID.1" = NA,
#                             "Area_Name" = paste0("Lobster Trap Gear Closed Area ", lobster$LOBSTER_ID),
#                             "Species_Group" = "Spiny Lobster",
#                             "Species" = "SL_Spiny Lobster",
#                             "Posession" = "",
#                             "Fishing_Gear_Prohibition" = "Fishing with spiny lobster trap gear is prohibited year-round",
#                             "Regulation" = "Fishing with spiny lobster trap gear is prohibited year-round in areas in the EEZ off the Florida Keys to protect threatened Staghorn and Elkhorn corals.",
#                             "Recreational" = "no",
#                             "Commercial" = "yes",
#                             "Type.of.Regulation" = "commercial",
#                             "Anchoring_Allowed" = "yes",
#                             "BCoords_LAT_LON" = "",
#                             "appearance" = "solid",
#                             "match_name" = paste0("Lobster Trap Gear Closed Area ", lobster$LOBSTER_ID),
#                             "Species_Group_Filter" = "Spiny Lobster",
#                             "geometry" = lobster$geometry)
# 
# 
# 
# combined <- rbind(combined, lobster_merge)
# 
# 
# #~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# # 15. Change Hogfish Boundary to Line at southern point ------------------------
# #~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# 
# hogfish_coords <- combined %>%
#   filter(Name == "Gulf Hogfish Management Area") %>%
#   st_coordinates() %>%
#   as.data.frame()
# 
# # Coordinate range
# summary(hogfish_coords[, c("X", "Y")])
# 
# # Southernmost 20 coordinates
# hogfish_coords %>%
#   arrange(Y) %>%
#   head(20)
# 
# southern_coords <- hogfish_coords %>%
#   filter(Y <= 25.1621)
# 
# # plot(southern_coords$X,southern_coords$Y,
# #      type = "l", asp = 1, lwd = 2,
# #      xlab = "Longitude",
# #      ylab = "Latitude",
# #      main = "Gulf Hogfish Management Area - Southern Boundary")
# 
# hogfish_line <- st_sfc(st_linestring(matrix(c(southern_coords$X[4],southern_coords$Y[4],
#                                               southern_coords$X[5],southern_coords$Y[5]),
#                                             ncol = 2, byrow = TRUE)),
#                        crs = 4326)
# 
# hogfish_line <- st_sf(Name = "Gulf Hogfish Management Area", geometry = hogfish_line)
# 
# combined$geometry[14] <- hogfish_line$geometry
# 
# #~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# # 16. ROYAL RED EXEMPTION ------------------------------------------------------
# #~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# 
# 
# # Extract the polygon boundary
# royal_red_boundary <- st_cast(st_boundary(st_geometry(texas_exemp)),"LINESTRING")
# 
# # Get the boundary coordinates
# royal_red_coords <- st_coordinates(royal_red_boundary)
# 
# # Plot and number every 10th vertex
# royal_red_vertices <- data.frame(vertex = seq_len(nrow(royal_red_coords)),
#                                  lon = royal_red_coords[, 1],
#                                  lat = royal_red_coords[, 2])
# 
# 
# plot(royal_red_vertices$lon,royal_red_vertices$lat,type = "l", asp = 1, xlab = "Longitude", ylab = "Latitude")
# 
# points(royal_red_vertices$lon,royal_red_vertices$lat, pch = 16,  cex = 0.4)
# 
# # Click southwest corner and northeast corner
# # identify(royal_red_vertices$lon, royal_red_vertices$lat, labels = royal_red_vertices$vertex, n = 2)
# 
# royal_red_vertices %>%
#   filter(vertex %in% c(83, 84, 85, 282, 283, 284)) %>%
#   print()
# 
# royal_red_vertices %>%
#   filter(vertex %in% c(83, 84, 282, 284)) %>%
#   arrange(vertex)
# 
# n <- nrow(royal_red_coords)
# 
# # Path 1: increasing vertex order, wrapping around
# path1_idx <- c(283:n, 1:84)
# 
# # Path 2: decreasing vertex order
# path2_idx <- rev(84:283)
# 
# path1 <- royal_red_coords[path1_idx, 1:2]
# path2 <- royal_red_coords[path2_idx, 1:2]
# 
# plot(royal_red_vertices$lon, royal_red_vertices$lat, type = "l",  asp = 1, xlab = "Longitude", ylab = "Latitude")
# 
# lines(path1, col = "blue", lwd = 2)
# lines(path2, col = "red", lwd = 2)
# 
# legend("bottomright",legend = c("Path 1", "Path 2"),col = c("blue", "red"),lwd = 2)
# 
# # Extract the desired boundary segment
# royal_red_line_coords <- royal_red_coords[c(283:nrow(royal_red_coords), 1:84),1:2]
# 
# royal_red_line_coords <- royal_red_line_coords[!duplicated(as.data.frame(royal_red_line_coords)),]
# 
# # Create LINESTRING geometry
# royal_red_line <- st_sfc(st_linestring(royal_red_line_coords),crs = st_crs(texas_exemp))
# 
# royal_red <- st_sf("ID"= 110,
#                    "Name" = "Royal Red 100-Fathom Exemption",
#                    "MERGE_SRC" = "texas_closure_sf",
#                    "depth_m" = "182.88",
#                    "Regs" = "Yes",
#                    "Area_Sqkm" = "",
#                    "AreaSQMile" = "",
#                    "Type" = "FMA",
#                    "ID.1" = NA,
#                    "Area_Name" = "Royal Red 100-Fathom Exemption",
#                    "Species_Group" = "Shrimp",
#                    "Species" = "SH_Royal Red Shrimpr",
#                    "Posession" = "",
#                    "Fishing_Gear_Prohibition" = "From 30 minutes after official sunset on May 15 to 30 minutes after official sunset on July 15, trawling for royal red shrimp is only permitted seaward of the 100-fathom depth contour (this line)",
#                    "Regulation" = "From 30 minutes after official sunset on May 15 to 30 minutes after official sunset on July 15, trawling for royal red shrimp is only permitted seaward of the 100-fathom depth contour (this line).",
#                    "Recreational" = "no",
#                    "Commercial" = "yes",
#                    "Type.of.Regulation" = "commercial",
#                    "Anchoring_Allowed" = "yes",
#                    "BCoords_LAT_LON" = "",
#                    "appearance" = "line - dashed",
#                    "match_name" = "Texas Closure - Royal Red Exemption",
#                    "Species_Group_Filter" = "Shrimp",
#                    "geometry" = royal_red_line[1])
# 
# 
# 
# combined <- rbind(combined, royal_red)
# #~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# # 17. ADD UNIQUE ID FOR MAP FEATURES -------------------------------------------
# #~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# 
# combined <- combined %>%
#   mutate(map_id = row_number())
# 
# 
# #~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# # 18. FINAL EDITS --------------------------------------------------------------
# #~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# 
#   ## Fishing Restrictions -----
#   combined$Fishing_Gear_Prohibition[c(39,40,41,42,51,52,53,54)] <- combined$Regulation[c(39,40,41,42,51,52,53,54)]
#   combined$Posession[c(55,56,58,59)] <- combined$Regulation[c(55,56,58,59)]
# 
#   ## Drop Unneccessary Boundaries -----
#   combined <- combined[-c(13, # Keys Hogfish Management Area
#                           15, # Seasonal Shallow Warer Grouper Closure
#                           43, # Shrimp/Stone Crab Separation Zone II
#                           48, # Duplicate Spanish Mackerel Line
#                           49, # Mackerel/Cobia Jurisdictional Boundary Line
#                           50, # South Atlantic Jurisdictional Boundary
#                           53,54),] #Duplicate Reef Fish Stressed Areas
# 
# 
#   ## Fix Mackerel/Cobia -----
#   # Drop Duplicate Old King Mackerel Zones and Cobia Zone
#   combined <- combined[-c(43, #Cobia
#                           50,51,52),]
# 
#   # Fix Mackerel Spelling
#   combined$Name <- gsub("\\b(Mackarel|Mackaral)\\b", "Mackerel", combined$Name, ignore.case = TRUE)
# 
# 
#   #Calculate polygon areas
#   combined$area_m2 <- as.numeric(sf::st_area(combined))
# 
# #~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# # 19. Pre-compute Popup Content ------------------------------------------------
# #~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# 
#   format_coord <- function(x) {
#     deg <- floor(abs(x))
#     minutes <- (abs(x) - deg) * 60
#     paste0(deg, "°", sprintf("%06.3f", minutes), "'")
#   }
# 
#   combined$popup <- vapply(seq_len(nrow(combined)), function(i) {
# 
#     coords <- st_coordinates(combined$geometry[i])
# 
#     coord_rows <- paste0("<tr>",
#                          "<td style='padding:4px; border:1px solid #ddd;'>",
#                          ifelse(coords[, "Y"] >= 0,
#                                 paste0(format_coord(coords[, "Y"]), " N"),
#                                 paste0(format_coord(coords[, "Y"]), " S")),
#                          "</td>",
#                          "<td style='padding:4px; border:1px solid #ddd;'>",
#                          ifelse(coords[, "X"] >= 0,
#                                 paste0(format_coord(coords[, "X"]), " E"),
#                                 paste0(format_coord(coords[, "X"]), " W")),
#                          "</td>","</tr>",collapse = "")
# 
#     paste0("<strong>", combined$Name[i], "</strong><br><br>",
#            "<strong>Anchoring Allowed:</strong> ",
#            combined$Anchoring_Allowed[i], "<br><br>",
#            "<strong>Species Group:</strong> ",
#            combined$Species_Group[i], "<br><br>",
#            "<strong>Regulation:</strong><br>",
#            combined$Regulation[i], "<br><br>",
#            "<strong>Coordinates:</strong><br>",
#            "<div style='max-height:200px; overflow-y:auto;'>",
#            "<table style='border-collapse:collapse; width:100%;'>",
#            "<tr>",
#            "<th style='padding:4px; border:1px solid #ddd;'>Latitude</th>",
#            "<th style='padding:4px; border:1px solid #ddd;'>Longitude</th>",
#            "</tr>", coord_rows, "</table>","</div>")
# 
#   }, character(1))
# 
# 
# #~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# # 20. FINAL CHECKS -------------------------------------------------------------
# #~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# 
# ## Geometry Check -----
# combined <- st_as_sf(combined, crs = 4326)
# 
# valid <- st_is_valid(combined)
# 
# combined %>%
#   st_drop_geometry() %>%
#   mutate(row = row_number(),
#          valid = valid,
#          reason = st_is_valid(combined,reason = TRUE)) %>%
#   filter(!valid) %>%
#   select(row, Name, reason)
# 
# #~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# # 21. CHECK THE FINAL DATASET --------------------------------------------------
# #~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# 
# cat("Rows in original df:", nrow(df), "\n")
# 
# cat("Rows in df with coordinates:", nrow(df_sf),"\n")
# 
# cat("Rows in final combined:",nrow(combined), "\n")
# 
# cat("Invalid geometries:", sum(!st_is_valid(combined)), "\n")
# 
# 
# 
# ## Polygon Checks -----
# # combined %>%
# #   filter(st_is_empty(geometry) | is.na(st_dimension(geometry))) %>%
# #   st_drop_geometry() %>%
# #   select(Name)
# #
# # combined %>%
# #   mutate(
# #     has_geometry = !st_is_empty(geometry) &
# #       !is.na(st_dimension(geometry))
# #   ) %>%
# #   st_drop_geometry() %>%
# #   select(Name, has_geometry)
# #
# # combined %>%
# #   filter(st_is_empty(geometry)) %>%
# #   st_drop_geometry() %>%
# #   select(
# #     Name,
# #     BCoords_LAT_LON
# #   )
# 
# 
# #~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# # 22. Add state boundaries -----------------------------------------------------
# #~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# 
# states <- st_as_sf(map("state", plot = FALSE, fill = TRUE))
# states <- st_transform(states, st_crs(df_sf))
# 
# #~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# # 23. SAVE FINAL MAP DATA ------------------------------------------------------
# #~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# 
# save(combined, file = "combined.RData")
# 
