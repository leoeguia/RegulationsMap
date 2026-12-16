

ui <- fluidPage(theme = shinytheme("cerulean"),
  titlePanel("Gulf Fisheries Regulations Map", windowTitle = "Gulf Regulations Map"),
  introjsUI(),sidebarLayout(
   
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~    
  # Sidebar --------------------------------------------------------------------
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~  
    sidebarPanel(width = 2,
                             
      ## Introduction Text -----
      helpText("This tool displays federal fishing management areas and boundaries in the Gulf of America with associated fishing or anchoring regulations made by the Gulf Council and NOAA.
               For species specific regulations please visit our",
               tags$a(href = "https://gulfcouncil.org/fishing-regulations/federal-fishing-regulations/",
                      target = "_blank", "federal fishing regulations")),
      
      ## Anchoring check box -----
      checkboxInput(inputId = "anchoring",
                    label = "Highlight areas where anchoring is not allowed", 
                    value = FALSE),
      br(),
      
      ## Sector filters -----
      radioButtons(inputId = "sector",
                         label = "Select Fishing Sector:",
                         choices = c("Recreational" = "rec",
                                     "Commercial" = "comm"),
                         selected = character(0)),
      
      # checkboxGroupInput(inputId = "sector",
      #                    label = "Select Fishing Sector:",
      #                    choices = c("Recreational" = "rec",
      #                                "Commercial" = "comm"),
      #                    selected = character(0)),
      # 
      
      ## FMP Filter -----
      conditionalPanel(condition = "input.sector =='comm'",
        checkboxGroupInput(inputId = "species_group",
                           label = "Fishery:",
                           choices = c("Mackerel/Cobia",
                                       "Reef Fish",
                                       "Spiny Lobster",
                                       "Shrimp"),
                           selected = character(0))),
      
      ## Commercial Restriction Type Filter -----
      # conditionalPanel(condition = "input.sector.includes('comm')",
      #   checkboxGroupInput(inputId = "restriction_type",
      #     label = "Filter for specific restriction type:",
      #     choices = c("Gear" = "gear",
      #                 "Possession" = "possession"),
      #     selected = character(0))),
      
      ## Reef Fish Longline Specific Filters -----
      conditionalPanel(condition = "input.sector == 'comm' && input.species_group.includes ('Reef Fish')",
                       checkboxGroupInput(inputId = "longline",
                                          label = "Longline Restrictions",
                                          choices = c("Bottom Longline Seasonal Prohibition" = "Reef Fish Bottom Longline Seasonal Prohibition",
                                                      "Longline and Buoy Gear Restricted Area" = "Reef Fish Longline and Buoy Gear Restricted Area"),
                                          selected = character(0))),
      
      
      
      ## Jurisdictional Boundaries -----
      conditionalPanel(condition = "input.sector && input.sector.length > 0",
                       checkboxGroupInput(inputId = "boundary", 
                                          label = "Jurisdictional Boundary",
                                          choices = character(0),
                                          selected = character(0))),
      
      br(),
      
      ## Clear Selections -----
      actionButton("clear", "Clear selections"),
      
      br(),
      
      
      ## Disclaimer text -----
      helpText("This tool is prepared for general purposes and has no legal force or effect.
               Visit the", 
               tags$a(href = "https://www.ecfr.gov/", target = "_blank", "eCFR"), 
               "for official regulations.",
               br(),br(),
              
      ## LAST UPDATED TEXT -----
               "Last Modified: 12/15/2026"), #UPDATE EVERY TIME
      
      ## Contact Email -----
      tags$p("Email:", tags$a(href = "mailto:gulfcouncil@gulfcouncil.org", 
                              "gulfcouncil@gulfcouncil.org"))
      
      
      ),#sidebarPanel
      
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~ 
  # Main Panel -----------------------------------------------------------------
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    mainPanel(width = 10,fluidRow(
      
      ## Coordinate search bar -----
        column(width = 5,textInput("coordinates","Search coordinates (Lat, Long):",
               placeholder = "27 30, -89 30")),
        
        column(width = 2,
          br())),
      
      ## Map -----
      tags$div(style = "position: relative;",leafletOutput("map", height = "800px"),
        
        ### Screenshot -----
        actionButton("screenshot",label = NULL,icon = icon("camera"),
          title = "Download map screenshot",
          style = paste("position: absolute;",
                        "bottom: 20px;",
                        "right: 20px;",
                        "z-index: 1000;",
                        "background-color: white;",
                        "border: 1px solid #666;")))
      
      
      ) #mainPanel
    ), #sidebarLayout
  
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Coordinate search HTML -------------------------------------------------------
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
  tags$script(HTML("$(document).on('keydown', '#coordinates', function(e) {
                   if (e.key === 'Enter') {
                   e.preventDefault();
                   Shiny.setInputValue('coordinate_search', Math.random());
                  }
              });"))


) #fluidPage