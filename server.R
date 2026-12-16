#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Helper Functions -------------------------------------------------------------
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

make_hatch_lines <- function(x, spacing = 4000) {
  
  # Work in a projected coordinate system so spacing is in meters
  x <- sf::st_transform(x, 5070)
  
  hatch_list <- lapply(seq_len(nrow(x)), function(i) {
    
    polygon <- sf::st_geometry(x)[i]
    bb <- sf::st_bbox(polygon)
    
    # Generate parallel diagonal lines across the polygon's bounding box
    h <- as.numeric(bb["ymax"] - bb["ymin"])
    
    c_values <- seq(as.numeric(bb["xmin"] + bb["ymin"]),
                    as.numeric(bb["xmax"] + bb["ymax"]),
                    by = spacing)
    
    x0 <- as.numeric(bb["xmin"]) - h
    x1 <- as.numeric(bb["xmax"]) + h
    
    line_geometries <- lapply(c_values, function(cc) {
      sf::st_linestring(matrix(c(x0, cc - x0,
                                 x1, cc - x1),
                               ncol = 2, byrow = TRUE))
    })
    
    lines <- sf::st_sfc(line_geometries,crs = sf::st_crs(x))
    
    # line_sf <- sf::st_sf(hatch_color = rep(x$hatch_color[i], length(lines)),geometry = lines)
    line_sf <- sf::st_sf(hatch_color = rep(x$hatch_color[i], length(lines)),
                         area_name = rep(x$Name[i], length(lines)),
                         Species_Group = rep(x$Species_Group[i], length(lines)),
                         Anchoring_Allowed = rep(x$Anchoring_Allowed[i], length(lines)),
                         geometry = lines)
    
    polygon_sf <- sf::st_sf(geometry = polygon)
    
    # Clip the diagonal lines to the polygon
    sf::st_intersection(line_sf, polygon_sf)
    
  })
  
  hatch_list <- Filter(function(x) nrow(x) > 0, hatch_list)
  
  if (length(hatch_list) == 0) {
    return(NULL)
  }
  
  hatch_lines <- do.call(rbind, hatch_list)
  
  # Keep only line geometries; discard points where lines
  # merely touch polygon boundaries
  hatch_lines <- hatch_lines[
    as.character(sf::st_geometry_type(hatch_lines)) %in%
      c("LINESTRING", "MULTILINESTRING"),
  ]
  
  if (nrow(hatch_lines) == 0) {
    return(NULL)
  }
  
  # Convert individual lines to multilinestrings
  hatch_lines <- sf::st_cast(hatch_lines,"MULTILINESTRING",warn = FALSE)
  
  sf::st_transform(hatch_lines, 4326)
}

#Precompute Temporary Area Hatch Lines
temp_areas_all <- combined %>%
  filter(appearance == "temporary-hatched") %>%
  mutate(hatch_color = unname(species_colors[Species_Group]))

hatch_lines_all <- make_hatch_lines(temp_areas_all)

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Map Settings  ----------------------------------------------------------------
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
options(shiny.fullstacktrace = TRUE)
server <- function(input, output, session) {

  output$map <- renderLeaflet({

    #leaflet() %>%
    map <- leaflet(options = leafletOptions(preferCanvas = TRUE)) %>%
      
      addMapPane("hatchPane", zIndex = 399) %>%
      #ESRI Oceans Basemap
      addTiles(urlTemplate = "https://server.arcgisonline.com/ArcGIS/rest/services/Ocean/World_Ocean_Base/MapServer/tile/{z}/{y}/{x}",
        attribution = "Esri, GEBCO, NOAA, National Geographic, Garmin, HERE, Geonames.org, and the GIS User Community") %>%
      
      #Adjust view
      setView(lng = -89.5,
              lat = 27.5,
              zoom = 6)%>%
      
      #Add state lines
      addPolylines(data = states, color = "black",
                   weight = 1, opacity = 0.5,fill = FALSE) %>%
      
      #Adds mouse coordinates
      addMouseCoordinates()%>%
      
      #Adds logo to bottom left
      addControl(html = "<img src='logo.jpg' style='width:100px;'>",
                 position = "bottomleft")%>%
      
      #Screenshot function
      addEasyprint(options = easyprintOptions(
                   hidden = TRUE,
                   exportOnly = TRUE,
                   filename = "Gulf_Fisheries_Map",
                   sizeModes = "CurrentSize",
                   tileWait = 5000,
                   hideControlContainer = FALSE))
    #Labels
    map <- htmlwidgets::onRender(map,
      "
  function(el, x) {

    var map = this;

    function loadScript(url) {
      return new Promise(function(resolve, reject) {
        var script = document.createElement('script');
        script.src = url;
        script.onload = resolve;
        script.onerror = reject;
        document.head.appendChild(script);
      });
    }

    loadScript('https://unpkg.com/esri-leaflet@3.0.19/dist/esri-leaflet.js')
      .then(function() {
        return loadScript('https://unpkg.com/esri-leaflet-vector@4.3.2/dist/esri-leaflet-vector.js');
      })
      .then(function() {

        if (!L.esri || !L.esri.Vector) {
          console.error('Esri Leaflet Vector failed to initialize.');
          return;
        }

        var oceanReference = L.esri.Vector.vectorTileLayer(
  '6061e78281f94bb6a671d11253d41f6e',
  {
    style: function(style) {

  // Remove ocean depth labels
  style.layers = style.layers.filter(function(layer) {
    return layer.id !== 'Ocean point/Depth';
  });

  return style;
}
  }
);

        oceanReference.addTo(map);

      })
      .catch(function(error) {
        console.error('Unable to load Esri libraries:', error);
      });

  }
  "
    ) #htmlwidgets::onRender
  }) #renderLeaflet

  
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Observe Screenshot and Coordinate Search -----------------------------------
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
  ## Screenshot -----
  observeEvent(input$screenshot, {
    leafletProxy("map", session = session) %>%
      easyprintMap(sizeModes = "CurrentSize",
                   filename = "Gulf_Fisheries_Map")
  })
  
  ## Coordinate Search -----
  observeEvent(input$coordinate_search, {
    coord_text <- trimws(input$coordinates)
    
    # Split latitude and longitude
    coords <- strsplit(coord_text, ",")[[1]]
    
    if (length(coords) != 2) {
      showNotification("Enter coordinates as latitude, longitude.",
                       type = "error")
      return()
    }
    
    # Function to convert decimal degrees or degrees decimal minutes
    convert_coord <- function(x, is_latitude = TRUE) {
      x <- trimws(x)
      
      # Detect direction
      direction <- toupper(substr(x, nchar(x), nchar(x)))
      
      if (direction %in% c("N", "S", "E", "W")) {
        x <- trimws(substr(x, 1, nchar(x) - 1))
      } else {
        direction <- ""
      }
      
      # Extract numbers
      nums <- regmatches(x,gregexpr("[0-9]+\\.?[0-9]*", x))[[1]]
      
      nums <- as.numeric(nums)
      
      if (length(nums) == 1) {
        value <- nums[1]
        
      } else if (length(nums) == 2) {
        value <- nums[1] + nums[2] / 60
        
      } else {
        return(NA_real_)
      }
      
      # Apply direction
      if (direction %in% c("S", "W")) {
        value <- -value
      }
      
      if (direction %in% c("N", "E")) {
        value <- abs(value)
      }
      
      # Apply negative sign if explicitly entered
      if (grepl("-", x) && direction == "") {
        value <- -value
      }
      
      value
    }
    
    latitude <- convert_coord(coords[1], TRUE)
    longitude <- convert_coord(coords[2], FALSE)
    
    # Validate
    if (!is.finite(latitude) || !is.finite(longitude) ||
        abs(latitude) > 90 || abs(longitude) > 180) {
      showNotification("Invalid coordinates. Check your latitude and longitude.",
                       type = "error")
      return()
    }
    
    # Add marker and zoom
    leafletProxy("map", session = session) %>%
      clearGroup("Coordinate Search") %>%
      addMarkers(lng = longitude,
                 lat = latitude,
                 group = "Coordinate Search",
                 popup = paste0("<strong>Entered Location</strong><br>",
                                "Latitude: ", latitude, "<br>",
                                "Longitude: ", longitude)) %>%
      setView(lng = longitude,
              lat = latitude,
              zoom = 9)
    
  }) #observeEvent
  
  ### Clear Coordinate Search Marker -----
  
  observeEvent(input$coordinates, {
    
    if (is.null(input$coordinates) ||
        trimws(input$coordinates) == "") {
      
      leafletProxy("map", session = session) %>%
        clearGroup("Coordinate Search")
      
    }
    
  }, ignoreInit = TRUE)
  
  ### Clear Input Selections -----
  observeEvent(input$clear, {
    updateCheckboxInput(session, "anchoring", value = FALSE)
    updateRadioButtons(session, "sector", selected = character(0))
    updateCheckboxGroupInput(session, "species_group", selected = character(0))
    updateCheckboxGroupInput(session, "boundary", selected = character(0))
  })
  
 


#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Jurisdictional Boundary Filtering --------------------------------------------
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
  observe({
    
    boundary_choices <- character(0)
    
    ## Recreational
    if ("rec" %in% input$sector) {
      
      boundary_choices <- c("Federal Waters" = "fed waters",
                            "Reef Fish" = "reef fish",
                            #"Cobia Migratory Group" = "cobia",
                            "Spanish Mackerel" = "spanish")
    }
    
    ## Commercial
    if ("comm" %in% input$sector) {
      
      if (!is.null(input$species_group) &&
          length(input$species_group) > 0) {
        
        ## Commercial Reef Fish
        if ("Reef Fish" %in% input$species_group) {
          
          boundary_choices <- c(boundary_choices,
                                "Federal Waters" = "fed waters",
                                "Reef Fish" = "reef fish")
        }
        
        ## Commercial Mackerel/Cobia
        if ("Mackerel/Cobia" %in% input$species_group) {
          
          boundary_choices <- c(boundary_choices,
                                "Federal Waters" = "fed waters",
                                #"Cobia Migratory Group" = "cobia",
                                "Spanish Mackerel" = "spanish",
                                "King Mackerel Zones" = "king")
          
        }else{
          
          boundary_choices <- c(boundary_choices,"Federal Waters" = "fed waters")
          
        }
        
      }
    }
    
    ## Remove duplicate choices
    boundary_choices <- boundary_choices[!duplicated(unname(boundary_choices))]
    
    ## Keep only selections that are still available
    selected_boundaries <- intersect(input$boundary,unname(boundary_choices))
    
    updateCheckboxGroupInput(session = session,
                             inputId = "boundary",
                             choices = boundary_choices,
                             selected = selected_boundaries)
    
  })
  
  
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Observe Map Filters --------------------------------------------------------
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
  observe({
    
    ## Sector Filtering -----
    sector_match <- rep(FALSE, nrow(combined))
    
    special_names <- c("Federal Waters Boundary Line",
                       "Reef Fish Jurisdictional Boundary Line",
                       "Gulf Hogfish Management Area",
                       #"Cobia Migratory Group Management Boundary",
                       "Spanish Mackerel Gulf",
                       "King Mackerel Western Zone",
                       "King Mackerel Northern Zone",
                       "King Mackerel Southern Zone")
    
    special_area <- combined$Name %in% special_names
      ### Recreational filtering -----
      if ("rec" %in% input$sector) {
        sector_match <- sector_match |(combined$Recreational == "yes" & !special_area)
      }
    
      ### Commercial filtering -----
      if ("comm" %in% input$sector) {
        commercial_match <- combined$Commercial == "yes" & !special_area
      
        #### Species Group filtering -----
        if (!is.null(input$species_group) && length(input$species_group) > 0) {
          commercial_match <- commercial_match &
            vapply(combined$Species_Group_Filter,function(x) {
                if (is.na(x)) return(FALSE)
                any(strsplit(x, ";", fixed = TRUE)[[1]] %in% input$species_group)
              },
              logical(1))
          
        } else {
          
          commercial_match[] <- FALSE
          
        }
          ##### Reef Fish Longline Filtering -----
        longline_names <- c("Reef Fish Bottom Longline Seasonal Prohibition",
                            "Reef Fish Longline and Buoy Gear Restricted Area")
        
        # Exclude these areas from the general commercial filter
        commercial_match <- commercial_match & !(combined$Name %in% longline_names)
        
        # Add them back only when selected
        longline_match <- rep(FALSE, nrow(combined))
        
        if ("comm" %in% input$sector && "Reef Fish" %in% input$species_group &&
            !is.null(input$longline) && length(input$longline) > 0) {
          
          longline_match <- combined$Name %in% input$longline
        }
          
          
        # #### Commercial restriction type filtering -----
        # if (!is.null(input$restriction_type) &&
        #     length(input$restriction_type) > 0) {
        #   
        #   restriction_match <- rep(FALSE, nrow(combined))
        #   
        #   if ("gear" %in% input$restriction_type) {
        #     restriction_match <- restriction_match |
        #       !is.na(combined$Fishing_Gear_Prohibition) &
        #       combined$Fishing_Gear_Prohibition != ""
        #   }
        #   
        #   if ("possession" %in% input$restriction_type) {
        #     restriction_match <- restriction_match |
        #       !is.na(combined$Posession) &
        #       combined$Posession != ""
        #   }
        #   
        #   commercial_match <- commercial_match & restriction_match
        # }
      
      sector_match <- sector_match | commercial_match | longline_match
    }
    
    ## Anchoring Allowed -----
    # Anchoring-prohibited areas remain independent of sector filtering
    anchoring_match <- if (isTRUE(input$anchoring)) {
      combined$Anchoring_Allowed == "no"
      } else {
      rep(FALSE, nrow(combined))
    }
    
    # Gulf Hogfish area is controlled by the Reef Fish boundary checkbox
    anchoring_match[combined$Name == "Gulf Hogfish Management Area"] <- FALSE
    
    ## Jurisdictional Boundaries -----
    special_match <- rep(FALSE, nrow(combined))
    
    
    if (!is.null(input$boundary) && length(input$boundary) > 0) {
      
      if ("fed waters" %in% input$boundary) {
        special_match <- special_match | combined$Name == "Federal Waters Boundary Line"
      }
      
      if ("reef fish" %in% input$boundary) {
        special_match <- special_match | combined$Name %in% c("Reef Fish Jurisdictional Boundary Line",
                                                              "Gulf Hogfish Management Area")
      }
      
      # if ("cobia" %in% input$boundary) {
      #   special_match <- special_match | combined$Name == "Cobia Migratory Group Management Boundary"
      # }
      
      if ("spanish" %in% input$boundary) {
        special_match <- special_match |combined$Name == "Spanish Mackerel Gulf"
      }
      
      if ("king" %in% input$boundary) {
        special_match <- special_match |combined$Name %in% c("King Mackerel Western Zone",
                                                             "King Mackerel Northern Zone",
                                                             "King Mackerel Southern Zone")
      }
    }

    
    
    ## Combine Filters -----
    #areas <- combined[sector_match | anchoring_match | special_match,]
    areas <- combined_display[sector_match | anchoring_match | special_match,]
    
    areas$sector_match <- sector_match[sector_match | anchoring_match | special_match]
    
    areas$anchoring_match <- anchoring_match[sector_match | anchoring_match | special_match]
    
    areas$special_match <- special_match[sector_match | anchoring_match | special_match]
    
    areas <- areas %>%
      arrange(desc(area_m2))
    
    polygon_areas <- areas %>%
      filter(Name != "Royal Red 100-Fathom Exemption")
    
    # ### Popup -----
    # areas$popup <- vapply(seq_len(nrow(areas)), function(i) {
    #   
    #   coords <- st_coordinates(areas$geometry[i])
    #   
    #   # Convert decimal degrees to degrees + decimal minutes
    #   format_coord <- function(x) {
    #     deg <- floor(abs(x))
    #     minutes <- (abs(x) - deg) * 60
    #     paste0(deg, "°", sprintf("%06.3f", minutes),"'")
    #   }
    #   
    #   coord_rows <- paste0("<tr>",
    #     
    #     # Latitude
    #     "<td style='padding:4px; border:1px solid #ddd;'>",
    #     ifelse(coords[, "Y"] >= 0, paste0(format_coord(coords[, "Y"]), " N"),
    #                                paste0(format_coord(coords[, "Y"]), " S")),
    #     "</td>",
    #     
    #     # Longitude
    #     "<td style='padding:4px; border:1px solid #ddd;'>",
    #     ifelse(coords[, "X"] >= 0, paste0(format_coord(coords[, "X"]), " E"),
    #                                paste0(format_coord(coords[, "X"]), " W")),
    #     "</td>",
    #     "</tr>",
    #     collapse = "")
    #   
    #   paste0("<strong>", areas$Name[i], "</strong><br><br>",
    #          "<strong>Anchoring Allowed:</strong> ",areas$Anchoring_Allowed[i], "<br><br>",
    #          "<strong>Regulation:</strong><br>",areas$Regulation[i], "<br><br>",
    #          "<strong>Coordinates:</strong><br>",
    #          "<div style='max-height:200px; overflow-y:auto;'>",
    #          "<table style='border-collapse:collapse; width:100%;'>",
    #          "<tr>",
    #          "<th style='padding:4px; border:1px solid #ddd;'>Latitude</th>",
    #          "<th style='padding:4px; border:1px solid #ddd;'>Longitude</th>",
    #          "</tr>",
    #          coord_rows,
    #          "</table>",
    #          "</div>")
    #   
    # }, character(1))
    

    proxy <- leafletProxy("map", session = session) %>%
      clearGroup("Management Areas") %>%
      clearGroup("Management Area Hatching") %>%
      removeControl("dynamicLegend")
    
    
    ## Dynamic Map Legend -----
    
    legend_items <- character(0)
    
    # Species groups
    current_groups <- unique(as.character(areas$Species_Group))
    current_groups <- current_groups[!is.na(current_groups) & current_groups != ""]
    current_groups <- current_groups[current_groups %in% names(species_colors)]
    
    if("comm" %in% input$sector){
    if (length(current_groups) > 0) {
      for (group in current_groups) {
        legend_items <- c(legend_items,paste0("<div><span style='display:inline-block; width:18px; height:4px;",
                                              "background:", species_colors[group],
                                              "; margin-right:6px;'></span>",
                                              group, "</div>"))
      }
    }
    }
    # Anchoring prohibited
    if (any(areas$anchoring_match, na.rm = TRUE)) {
      legend_items <- c(legend_items,"<div><span style='display:inline-block; width:18px; height:4px;
                                      background:red; margin-right:6px;'></span>
                                      Anchoring prohibited</div>")
    }
    # 
    # # Jurisdictional boundaries
    # if (any(areas$Name %in% c(
    #   "Federal Waters Boundary Line",
    #   "Reef Fish Jurisdictional Boundary Line"
    # ))) {
    #   legend_items <- c(
    #     legend_items,
    #     "<div><span style='display:inline-block; width:18px; height:4px;
    #  background:black; margin-right:6px;'></span>
    #  Jurisdictional boundary</div>"
    #   )
    # }
    
    # Dashed boundaries
    if (any(areas$appearance == "line - dashed", na.rm = TRUE)) {
      legend_items <- c(legend_items,"<div><span style='display:inline-block; width:18px;
                                     border-top:2px dashed black; margin-right:6px;'></span>
                                     Dashed boundary</div>")
    }
    
    # Temporary hatched areas
    if (any(areas$appearance == "temporary-hatched", na.rm = TRUE)) {
      legend_items <- c(legend_items,"<div><span style='display:inline-block; width:18px; height:12px;
                                     background:repeating-linear-gradient(135deg, #555,
                                     #555 2px, white 2px, white 5px);
                                     margin-right:6px;'></span>
                                     Temporary area (hatched)</div>")
    }
    
    # Build and add legend
    legend_html <- paste0("<div style='background:white; padding:10px; border-radius:5px;
                           box-shadow:0 1px 5px rgba(0,0,0,0.4);
                           font-size:12px; line-height:1.6;'>",
                           "<strong>Map Legend</strong><br>",
                          paste(legend_items, collapse = ""),"</div>")
    
    if("comm" %in% input$sector){
    proxy %>%
      addControl(html = htmltools::HTML(legend_html),
                 position = "topright",
                 layerId = "dynamicLegend")
    }
    if (nrow(areas) == 0) {
      return()
    }
    
    ## Polygon Appearance -----
    
    
    # Clear previous hatch lines
    proxy %>%
      clearGroup("Management Area Hatching")
    
    
    # Regular management polygons
    
    ## Commercial
    if ("comm" %in% input$sector) {
    proxy %>%
      addPolygons(data = polygon_areas, fillColor = ~ifelse(input$anchoring & Anchoring_Allowed == "no","#FF0000",
                                             ifelse(Name == "King Mackerel Western Zone","#9ACD32",
                                             ifelse(Name == "King Mackerel Northern Zone","#28A745",
                                             ifelse(Name =="King Mackerel Southern Zone", "#14452F",
                                             #ifelse(Name == "Reef Fish Longline and Buoy Gear Restricted Area", "#074bf7",
                                             ifelse(Name == "Reef Fish Stressed Area", "#028fed",
                                                    species_colors[Species_Group]))))),
        
                  fillOpacity = ~ifelse(input$anchoring & Anchoring_Allowed == "no",0.75,
                                        ifelse(Name %in% c("Reef Fish Stressed Area",
                                                           "King Mackerel Western Zone",
                                                           "King Mackerel Northern Zone",
                                                           "King Mackerel Southern Zone"), 0.15,
                                               ifelse(Name == "Reef Fish Longline and Buoy Gear Restricted Area",0.25,
                                                      ifelse(appearance == "solid",0.50,0)))),
                  
                  color = ~ifelse(Name == "Federal Waters Boundary Line","#000000",
                           ifelse(Name == "Reef Fish Jurisdictional Boundary Line", "#000080",
                           ifelse(Name == "Gulf Hogfish Management Area", "#1c52d9",
                           ifelse(anchoring_match & !(sector_match | special_match),"#FF0000",
                                  species_colors[Species_Group])))),
                  
                  weight = ~ifelse(input$anchoring & Anchoring_Allowed == "no",3, 
                            ifelse(Name %in% c("Reef Fish Stressed Area",
                                               "Reef Fish Longline and Buoy Gear Restricted Area"),0.50,2)),
                  
                  opacity = 1,
                  
                  dashArray = ~ifelse(appearance == "line - dashed","8, 6", "0"),
                  
                  group = "Management Areas",
                  label = ~Name,
                  popup = ~popup)
      
        if ("Shrimp" %in% input$species_group) {
          proxy %>%
      addPolylines(data = royal_red_line_sf,
                   color = "#b30465",
                   weight = 2,
                   opacity = 1,
                   group = "Management Areas",
                   label = ~Name,
                   popup = ~popup)
        }
    }
    
    ## Recreational
    else {
      proxy %>%
        addPolygons(data = polygon_areas, fillColor = ~ifelse(input$anchoring & Anchoring_Allowed == "no","#FF0000","#E69F00"),
                    
                    fillOpacity = ~ifelse(input$anchoring & Anchoring_Allowed == "no",0.75,
                                          ifelse(Name == "Reef Fish Stressed Area", 0.15,
                                                 ifelse(appearance == "solid",0.50,0))),
                    
                    color = ~ifelse(Name == "Federal Waters Boundary Line","#000000",
                                    ifelse(Name == "Reef Fish Jurisdictional Boundary Line", "#000080",
                                           ifelse(Name == "Gulf Hogfish Management Area", "#1c52d9",
                                                  ifelse(anchoring_match & !(sector_match | special_match),"#FF0000",
                                                         "#E69F00")))),
                    
                    weight = ~ifelse(input$anchoring & Anchoring_Allowed == "no",3, 
                                     ifelse(Name == "Reef Fish Stressed Area",0.50,2)),
                    
                    opacity = 1,
                    
                    dashArray = ~ifelse(appearance == "line - dashed","8, 6", "0"),
                    
                    group = "Management Areas",
                    label = ~Name,
                    popup = ~popup)
    }
    
    # # Create hatch lines for temporary-hatched polygons
    # temp_areas <- areas %>%
    #   filter(appearance == "temporary-hatched") %>%
    #   mutate(hatch_color = ifelse(input$anchoring & Anchoring_Allowed == "no","#FF0000",
    #                               species_colors[Species_Group]))
    # 
    # 
    # # Add hatch lines if temporary polygons are present
    # if (nrow(temp_areas) > 0) {
    #   
    #   hatch_lines <- make_hatch_lines(temp_areas)
    #   
    #   if (!is.null(hatch_lines)) {
    #     
    #     proxy %>%
    #       addPolylines(data = hatch_lines,
    #                    color = ~hatch_color,
    #                    weight = 1.5,
    #                    opacity = 0.9,
    #                    group = "Management Area Hatching")
    #   }
    # }
    
    # Hatch Lines for temporary-hatched polygons
    temp_area_names <- areas$Name[areas$appearance == "temporary-hatched"]
    
    if (length(temp_area_names) > 0 && !is.null(hatch_lines_all)) {
      
      hatch_lines <- hatch_lines_all %>%
        filter(area_name %in% temp_area_names) %>%
        mutate(hatch_color = ifelse(input$anchoring & Anchoring_Allowed == "no", "#FF0000",
                                    unname(species_colors[Species_Group])))
      
      # if (nrow(hatch_lines) > 0) {
      #   
      #   proxy %>%
      #     addPolylines(data = hatch_lines,
      #                  color = ~hatch_color,
      #                  weight = 1.5,
      #                  opacity = 0.9,
      #                  group = "Management Area Hatching")
      # }
      if (nrow(hatch_lines) > 0) {
        
        ## Seasonal Bottom Longline Prohibition
        seasonal_hatch <- hatch_lines %>%
          filter(area_name %in% c("Reef Fish Bottom Longline Seasonal Prohibition",
                                  "Texas Closure"))
        
        ## All Other Hatch Lines
        other_hatch <- hatch_lines %>%
          filter(!area_name %in% c("Reef Fish Bottom Longline Seasonal Prohibition",
                                   "Texas Closure"))
        
        ## Draw Seasonal Hatch Lines Below Polygons
        if (nrow(seasonal_hatch) > 0) {
          proxy %>%
            addPolylines(data = seasonal_hatch,
                         color = ~hatch_color,
                         weight = 1.5,
                         opacity = 0.9,
                         options = pathOptions(pane = "hatchPane"),
                         group = "Management Area Hatching")
        }
        
        ## Draw Remaining Hatch Lines Normally
        if (nrow(other_hatch) > 0) {
          proxy %>%
            addPolylines(data = other_hatch,
                         color = ~hatch_color,
                         weight = 1.5,
                         opacity = 0.9,
                         group = "Management Area Hatching")
        }
      }
    }
  }) # observe
  
}