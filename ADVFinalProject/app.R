library(leaflet)
library(shinydashboard)
library(collapsibleTree)
library(shinycssloaders)
library(DT)
library(tigris)
library(rsconnect)
library(shiny)
library(markdown)
library(tidyverse)
library(sf)

# Credit: Dashboard is inspired by
# Biodiversity in National Parks
# by Alessio Benedetti

# STREETLIGHT SECTION
load("data/streetlight_data.RData")

# PARKS SECTION
parks <- read.csv("data/Parks_Locations_and_Features.csv")

# Count park locations by type
park_type_summary <- parks %>%
  count(Park_Type) %>%
  arrange(desc(n))

# Count park locations by ZIP code
park_zip_summary <- parks %>%
  count(Zip_Code) %>%
  arrange(desc(n))

# Select park feature variables
park_features <- parks %>%
  select(Aqua_Feat__Pool:Water_Feature)

# Count locations with each recorded feature
feature_summary <- park_features %>%
  summarise(across(everything(),
                   ~sum(.x > 0, na.rm = TRUE))) %>%
  pivot_longer(
    cols = everything(),
    names_to = "Feature",
    values_to = "Count"
  ) %>%
  arrange(desc(Count))

# Select the top 10 recreational features
top_features <- feature_summary %>%
  slice_head(n = 10)

# Create recreational feature filter choices
feature_choices <- feature_summary %>%
  filter(Count > 0) %>%
  arrange(Feature) %>%
  pull(Feature)

# Clean feature names for dropdown menu
names(feature_choices) <- gsub("_+", " ", feature_choices)

# Rename features for visualization
top_features <- top_features %>%
  mutate(Feature = recode(
    Feature,
    "Playground__Local" = "Local Playground",
    "Open_Turf" = "Open Turf",
    "Open_Water" = "Open Water",
    "Basketball" = "Basketball",
    "Shelter__Group" = "Group Shelter",
    "Ballfield" = "Ballfield",
    "Tennis" = "Tennis",
    "Passive_Node" = "Passive Node",
    "MP_Field__Large" = "Large Multipurpose Field",
    "Natural_Area" = "Natural Area"
  ))

# Convert parks dataframe into spatial data
parks.spatial <- st_as_sf(
  parks,
  coords = c("Lon", "Lat"),
  crs = 4326
)

# Create color palette based on park type
park_pal <- colorFactor(
  palette = "Dark2",
  domain = parks.spatial$Park_Type
)

# Create popup information
parks.spatial <- parks.spatial %>%
  mutate(
    popup = paste0(
      "<b>", Park_Name, "</b><br>",
      "Park Type: ", Park_Type, "<br>",
      "Address: ", Address
    )
  )

#SPATIAL SECTION!!!
# CRIME SECTION
crime <- read.csv("data/SB_PoliceData.csv")

# LIGHTS SECTION

#lights <- read.csv("data/Street_Lights.csv")

# Remove the outlier from long/lat
crime_clean <- crime %>%
  filter(!(lat == min(lat) & lon == min(lon)))

# Convert crime date to date format
crime_clean <- crime_clean %>%
  mutate(date = as.Date(date))

# Convert crime dataframe into spatial data
crime.spatial <- st_as_sf(crime_clean,
                          coords = c("lon", "lat"),
                          crs = 4326)

# Get South Bend council district boundaries
district_url <- paste0("https://gis.southbendin.gov/arcgis/rest/services/",
                       "LandRecords/PublicEssentials/MapServer/2/query?",
                       "where=1%3D1&outFields=Num&returnGeometry=true",
                       "&outSR=4326&f=geojson")

# Establish council districts
crime_districts <- st_read(district_url, quiet = TRUE) %>%
  rename(District = Num) %>%
  st_transform(26916) %>%
  st_make_valid() %>%
  arrange(District)

# Get South Bend council district boundaries
district_url <- paste0(
  "https://gis.southbendin.gov/arcgis/rest/services/",
  "LandRecords/PublicEssentials/MapServer/2/query?",
  "where=1%3D1&outFields=Num&returnGeometry=true",
  "&outSR=4326&f=geojson"
)

# Establish council districts
crime_districts <- st_read(district_url, quiet = TRUE) %>%
  rename(District = Num) %>%
  st_transform(26916) %>%
  st_make_valid() %>%
  arrange(District)

# Clean crime data and join council districts
crime_analysis <- crime.spatial %>%
  filter(!is.na(date)) %>%
  # add in an id column
  mutate(record_id = row_number()) %>%
  st_transform(26916) %>%
  st_join(crime_districts %>% select(District)) %>%
  distinct(record_id, .keep_all = TRUE)

# Get projected coordinates
crime_coords <- st_coordinates(crime_analysis)

# Assign crime records to 250-meter grid cells
crime_records <- crime_analysis %>%
  st_drop_geometry() %>%
  mutate(grid_x = floor(crime_coords[, 1] / 250) * 250,
         grid_y = floor(crime_coords[, 2] / 250) * 250)

# Establish date range
crime_min_date <- min(crime_records$date)
crime_max_date <- max(crime_records$date)

# Convert streetlights dataframe into spatial data
lights.spatial <- st_transform(
  city_streetlights,
  coords = c("Lon", "Lat"),
  crs = 4326
)

# Creating color palette based on streetlight brightness
light_pal <- colorFactor(
  palette = c(
    "#A16207",
    "#EAB308",
    "#2563EB",
    "#808080"
  ),
  domain = c(
    "Low Output",
    "Moderate Output",
    "High Output",
    "Unknown"
  ),
  ordered = TRUE
)

# Create streetlight popup information
lights.spatial <- lights.spatial %>%
  mutate(
    popup = paste0(
      "<b>Streetlight Information</b><br>",
      "Address: ", Address, "<br>",
      "Ownership: ", Owner_Group, "<br>",
      "Bulb Type: ", Bulb_Clean, "<br>",
      "Lumens: ", Lumens_Clean, "<br>",
      "Brightness: ", Brightness_Group
    )
  )

#####################################
# INTEGRATED SPATIAL ANALYSIS SECTION
#####################################

# Transform spatial datasets to a common projected CRS
lights_analysis <- st_transform(
  lights.spatial,
  crs = 26916
)

parks_analysis <- st_transform(
  parks.spatial,
  crs = 26916
)

# Assigning streetlights to council districts
lights_analysis <- lights_analysis %>%
  mutate(light_id = row_number()) %>%
  st_join(crime_districts %>% select(District)) %>%
  distinct(light_id, .keep_all = TRUE)

# Assigning parks to council districts
parks_analysis <- parks_analysis %>%
  mutate(park_id = row_number()) %>%
  st_join(crime_districts %>% select(District)) %>%
  distinct(park_id, .keep_all = TRUE)

# Assigning streetlights to 250-meter grid cells
lights_coords <- st_coordinates(lights_analysis)

lights_records <- lights_analysis %>%
  st_drop_geometry() %>%
  mutate(
    grid_x = floor(lights_coords[, 1] / 250) * 250,
    grid_y = floor(lights_coords[, 2] / 250) * 250
  )

# Assigning parks to 250-meter grid cells
parks_coords <- st_coordinates(parks_analysis)

parks_records <- parks_analysis %>%
  st_drop_geometry() %>%
  mutate(
    grid_x = floor(parks_coords[, 1] / 250) * 250,
    grid_y = floor(parks_coords[, 2] / 250) * 250
  )
# Summarize police records by grid cell
crime_grid_summary <- crime_records %>%
  group_by(grid_x, grid_y) %>%
  summarise(
    Crime_Count = n(),
    .groups = "drop"
  )

# Summarize streetlights by grid cell
lights_grid_summary <- lights_records %>%
  group_by(grid_x, grid_y) %>%
  summarise(
    Streetlight_Count = n(),
    Low_Output = sum(Brightness_Group == "Low Output"),
    Moderate_Output = sum(Brightness_Group == "Moderate Output"),
    High_Output = sum(Brightness_Group == "High Output"),
    Unknown_Output = sum(Brightness_Group == "Unknown"),
    .groups = "drop"
  )

# Summarize park locations by grid cell
parks_grid_summary <- parks_records %>%
  group_by(grid_x, grid_y) %>%
  summarise(
    Park_Count = n(),
    .groups = "drop"
  )

# Combine police records, streetlights, and parks
integrated_grid_summary <- crime_grid_summary %>%
  full_join(
    lights_grid_summary,
    by = c("grid_x", "grid_y")
  ) %>%
  full_join(
    parks_grid_summary,
    by = c("grid_x", "grid_y")
  )

# Replacing missing grid counts with zero
integrated_grid_summary <- integrated_grid_summary %>%
  mutate(
    Crime_Count = replace_na(Crime_Count, 0),
    Streetlight_Count = replace_na(Streetlight_Count, 0),
    Low_Output = replace_na(Low_Output, 0),
    Moderate_Output = replace_na(Moderate_Output, 0),
    High_Output = replace_na(High_Output, 0),
    Unknown_Output = replace_na(Unknown_Output, 0),
    Park_Count = replace_na(Park_Count, 0)
  )

# Create integrated 250-meter grid polygons
integrated_cell_polygons <- lapply(
  seq_len(nrow(integrated_grid_summary)), function(i) {
    x <- integrated_grid_summary$grid_x[i]
    y <- integrated_grid_summary$grid_y[i]
    st_polygon(list(matrix(c(
      x, y,
      x + 250, y,
      x + 250, y + 250,
      x, y + 250,
      x, y
    ),
    ncol = 2,
    byrow = TRUE)))
  }
)

# Convert integrated grid cells into spatial data
integrated_grid <- st_sf(
  integrated_grid_summary,
  geometry = st_sfc(
    integrated_cell_polygons,
    crs = 26916
  )
) %>%
  st_transform(4326)

# PARK PROXIMITY ANALYSIS

# Identify the nearest park to each police record
nearest_park <- st_nearest_feature(
  crime_analysis,
  parks_analysis
)

# Calculate distance to the nearest park
park_distance <- st_distance(
  crime_analysis,
  parks_analysis[nearest_park, ],
  by_element = TRUE
)

# Create park proximity analysis dataset
park_proximity <- crime_analysis %>%
  mutate(
    Nearest_Park = parks_analysis$Park_Name[nearest_park],
    Park_Distance = as.numeric(park_distance)
  )

# Categorize police records by park proximity
park_proximity <- park_proximity %>%
  mutate(
    Park_Proximity = case_when(
      Park_Distance <= 250 ~ "Within 250 m",
      Park_Distance <= 500 ~ "250-500 m",
      Park_Distance <= 1000 ~ "500-1,000 m",
      Park_Distance > 1000 ~ "Beyond 1 km"
    )
  )

# Establish proximity category order
park_proximity$Park_Proximity <- factor(
  park_proximity$Park_Proximity,
  levels = c(
    "Within 250 m",
    "250-500 m",
    "500-1,000 m",
    "Beyond 1 km"
  )
)

###########
# LOAD UI #
###########
ui <- (dashboardPage(
  skin = "blue",
  # Dashboard Header
  dashboardHeader(
    title = "South Bend Crime Stoppers",
    titleWidth = 300
  ),
  # Dashboard Sidebar
  dashboardSidebar(
    width = 300,
    sidebarMenu(
      # Logo
      tags$div(
        style = "text-align: center; padding: 20px;",
        tags$img(
          src = "logo.png",
          width = "186px"
        )
      ),
      menuItem(
        "Home",
        tabName = "home",
        icon = icon("home")
      ),
      menuItem(
        "Crime Analysis",
        tabName = "crime",
        icon = icon("shield")
      ),
      menuItem(
        "Streetlight Analysis",
        tabName = "lights",
        icon = icon("lightbulb")
      ),
      menuItem(
        "Parks Analysis",
        tabName = "parks",
        icon = icon("tree")
      ),
      menuItem(
        "Spatial Analysis",
        tabName = "spatial",
        icon = icon("map")
      ),
      menuItem(
        "About the Project",
        tabName = "about",
        icon = icon("info-circle")
      )
    )
  ), # End dashboardSidebar
  
  # Dashboard Body
  dashboardBody(
    tabItems(
      # Home
      tabItem(
        tabName = "home",
        includeMarkdown("www/home.md")
      ),
      # Crime Analysis
      tabItem(
        tabName = "crime",
        h1("Crime Analysis"),
        p("Explore reported crime throughout South Bend."),
        # Crime filters
        fluidRow(
          box(
            title = "Crime Filters",
            width = 12,
            status = "primary",
            solidHeader = TRUE,
            fluidRow(
              column(
                width = 6,
                dateRangeInput(
                  inputId = "crimeDateFilter",
                  label = "Select Date Range",
                  start = crime_min_date,
                  end = crime_max_date,
                  min = crime_min_date,
                  max = crime_max_date
                )
              ),
              column(
                width = 6,
                sliderInput(
                  inputId = "crimeMinCount",
                  label = "Minimum Police Records per Map Cell",
                  min = 1,
                  max = 100,
                  value = 1
                )
              )
            )
          )
        ),
        # Summary statistics
        fluidRow(
          valueBoxOutput("crimeTotal", width = 6),
          valueBoxOutput("crimeCells", width = 6)
        ),
        # Interactive crime map
        fluidRow(
          box(
            title = "Interactive Crime Concentration Map",
            width = 12,
            status = "primary",
            solidHeader = TRUE,
            leafletOutput("crimeMap", height = 600)
          )
        ),
        # Crime trends and district comparison
        fluidRow(
          box(
            title = "Police Records Over Time",
            width = 6,
            status = "primary",
            solidHeader = TRUE,
            plotOutput("crimeMonthPlot", height = 350)
          ),
          box(
            title = "Police Records by Council District",
            width = 6,
            status = "primary",
            solidHeader = TRUE,
            plotOutput("crimeStreetPlot", height = 350)
          )
        ),
        # Crime records by day of week
        fluidRow(
          box(
            title = "Police Records by Day of Week",
            width = 12,
            status = "primary",
            solidHeader = TRUE,
            plotOutput("crimeDayPlot", height = 300)
          )
        )
      ), # End Crime Analysis
      
      # Streetlight Analysis
      tabItem(
        tabName = "lights",
        h1("Streetlight Infrastructure Analysis"),
        p("Explore the distribution, ownership, and recorded
     light output of streetlights throughout South Bend."),
        fluidRow(
          valueBoxOutput("lights_total", width = 3),
          valueBoxOutput("lights_density", width = 3),
          valueBoxOutput("lights_low", width = 3),
          valueBoxOutput("lights_unknown", width = 3)
        ),
        fluidRow(
          box(
            title = "Interactive Streetlight Brightness Map",
            width = 12,
            status = "primary",
            solidHeader = TRUE,
            leafletOutput("lights_brightness_map", height = 600)
          )
        ),
        fluidRow(
          box(
            title = "Streetlight Density Map",
            width = 12,
            status = "primary",
            solidHeader = TRUE,
            leafletOutput("lights_density_map", height = 600)
          )
        ),
        fluidRow(
          box(
            title = "Streetlight Brightness Distribution",
            width = 12,
            status = "primary",
            solidHeader = TRUE,
            plotOutput("lights_brightness_chart", height = 400)
          )
        )
      ),
      # Parks Analysis
      tabItem(
        tabName = "parks",
        h1("Parks and Recreation"),
        p("Explore public parks and recreational facilities."),
        # Summary statistics
        fluidRow(
          valueBoxOutput("totalParks"),
          valueBoxOutput("totalParkTypes"),
          valueBoxOutput("totalZipCodes")
        ),
        # Park types and ZIP codes
        fluidRow(
          box(
            title = "Park Classifications",
            width = 6,
            status = "success",
            solidHeader = TRUE,
            plotOutput("parkTypePlot")
          ),
          box(
            title = "Geographic Distribution",
            width = 6,
            status = "success",
            solidHeader = TRUE,
            plotOutput("parkZipPlot")
          )
        ),
        # Recreational features
        fluidRow(
          box(
            title = "Recreational Features",
            width = 12,
            status = "success",
            solidHeader = TRUE,
            plotOutput("parkFeaturePlot")
          )
        ),
        # Interactive map
        fluidRow(
          box(
            title = "Interactive Park Locations Map",
            width = 12,
            status = "success",
            solidHeader = TRUE,
            # Map filters
            fluidRow(
              # Park type filter
              column(
                width = 4,
                selectInput(
                  inputId = "parkTypeFilter",
                  label = "Select Park Type",
                  choices = c("All", sort(unique(parks$Park_Type))),
                  selected = "All"
                )
              ),
              # ZIP code filter
              column(
                width = 4,
                selectInput(
                  inputId = "parkZipFilter",
                  label = "Select ZIP Code",
                  choices = c("All", sort(unique(parks$Zip_Code))),
                  selected = "All"
                )
              ),
              # Recreational feature filter
              column(
                width = 4,
                selectInput(
                  inputId = "parkFeatureFilter",
                  label = "Recreational Feature",
                  choices = c("All", feature_choices),
                  selected = "All"
                )
              )
            ),# End map filters
            
            # Dynamic park count
            h4(textOutput("parkCount")),
            leafletOutput("parkMap", height = 600)
          )
        )
      ),
      # Spatial Analysis
      tabItem(
        tabName = "spatial",
        h1("Integrated Spatial Analysis"),
        p("Explore the spatial relationship between
    crime, streetlights, and parks."),
        # Spatial analysis filters
        fluidRow(
          box(
            title = "Spatial Analysis Filters",
            width = 12,
            status = "primary",
            solidHeader = TRUE,
            selectInput(
              inputId = "spatialDistrictFilter",
              label = "Select Council District",
              choices = c(
                "All Districts" = "All",
                "District 1" = "1",
                "District 2" = "2",
                "District 3" = "3",
                "District 4" = "4",
                "District 5" = "5",
                "District 6" = "6"
              ),
              selected = "All"
            )
          )
        ),
        # Integrated spatial summary statistics
        fluidRow(
          valueBoxOutput("spatialCrimeTotal", width = 4),
          valueBoxOutput("spatialLightsTotal", width = 4),
          valueBoxOutput("spatialParksTotal", width = 4)
        ),
        # Integrated spatial map
        fluidRow(
          box(
            title = "Integrated Crime Spatial Map",
            width = 12,
            status = "primary",
            solidHeader = TRUE,
            leafletOutput("integratedMap", height = 600)
          )
        ),
        # Streetlight coverage summary statistics
        h3("Streetlight Coverage Analysis"),
        p("Summary of police records located within
  grid cells containing no recorded streetlights."),
        fluidRow(
          valueBoxOutput(
            "spatialNoLightsCells",
            width = 4
          ),
          valueBoxOutput(
            "spatialNoLightsRecords",
            width = 4
          ),
          valueBoxOutput(
            "spatialNoLightsPercent",
            width = 4
          )
        ),
        # Integrated spatial grid analysis map
        fluidRow(
          box(
            title = "Integrated Spatial Grid Analysis",
            width = 12,
            status = "primary",
            solidHeader = TRUE,
            p("Explore concentrations of police records,
      streetlights, and park locations within
      250-meter grid cells."),
            leafletOutput("integratedGridMap", height = 600)
          )
        ),
        # Streetlight Coverage Supporting Chart
        fluidRow(
          box(
            title = "Streetlight Coverage Comparison",
            width = 12,
            status = "warning",
            solidHeader = TRUE,
            p("Comparison of police records within
      grid cells with and without recorded
      streetlights."),
            plotOutput(
              "spatialCoveragePlot",
              height = "300px"
            ),
            p("The absence of recorded streetlights
      does not necessarily indicate an
      absence of lighting.")
          )
        ),
        # Park Proximity Analysis
        fluidRow(
          box(
            title = "Park Proximity Analysis",
            width = 12,
            status = "success",
            solidHeader = TRUE,
            p("Distribution of police records based on
              straight-line distance to the nearest
              recorded park location."),
            plotOutput(
              "spatialParkProximityPlot",
              height = "350px"
            ),
            p("Proximity to a park does not establish
              a causal relationship between parks
              and crime.")
          )
        )
      ), # End Spatial Analysis
      
      # About
      tabItem(
        tabName = "about",
        h1("About the Project"),
        p(strong("University of Notre Dame")),
        p(strong("Master of Science in Data Science")),
        p(strong("Advanced Data Visualization")),
        includeMarkdown("www/AboutProject.md")
      )
    ) # End tabItems
  ) # End dashboardBody
)) # End dashboardPage

###############
# LOAD SERVER #
###############
server <- function(input, output, session) {
  # We will add our server functions here.
  
  ################################
  # CRIME ANALYSIS - JAKE
  ################################
  
  # Filter crime records by date
  filtered_crime <- reactive({
    req(input$crimeDateFilter)
    crime_records %>%
      filter(between(
        date,
        input$crimeDateFilter[1],
        input$crimeDateFilter[2]
      ))
  })
  
  # Count crime records within each grid cell
  crime_grid_counts <- reactive({
    filtered_crime() %>%
      count(grid_x, grid_y, name = "records")
  })
  
  # Total police records
  output$crimeTotal <- renderValueBox({
    valueBox(format(nrow(filtered_crime()), big.mark = ","),
             "Police Records",
             icon = icon("shield"),
             color = "blue")
  })
  
  # Total grid cells with police records
  output$crimeCells <- renderValueBox({
    valueBox(
      format(nrow(crime_grid_counts()), big.mark = ","),
      "Grid Cells with Police Records",
      icon = icon("map"),
      color = "blue"
    )
  })
  
  # Interactive crime map
  output$crimeMap <- renderLeaflet({
    # Filter grid cells by minimum record count
    map_data <- crime_grid_counts() %>%
      filter(records >= input$crimeMinCount)
    validate(need(nrow(map_data) > 0,
                  "No grid cells match the selected filters."))
    
    # Create 250-meter grid polygons
    cell_polygons <- lapply(seq_len(nrow(map_data)), function(i) {
      x <- map_data$grid_x[i]
      y <- map_data$grid_y[i]
      st_polygon(list(matrix(c(x, y,
                               x + 250, y,
                               x + 250, y + 250,
                               x, y + 250,
                               x, y),
                             ncol = 2,
                             byrow = TRUE)))})
    
    # Convert grid cells into spatial data
    crime_grid <- st_sf(map_data,
                        geometry = st_sfc(cell_polygons, crs = 26916)) %>%
      st_transform(4326)
    
    # Establish crime color palette
    crime_pal <- colorBin(palette = "Reds",
                          domain = NULL,
                          bins = c(0, 5, 10, 25, 50, 100, Inf),
                          right = FALSE)
    
    # Create interactive map
    leaflet() %>%
      addTiles() %>%
      setView(lng = -86.25, lat = 41.68, zoom = 12) %>%
      # Add crime grid
      addPolygons(data = crime_grid,
                  fillColor = ~crime_pal(records),
                  fillOpacity = 0.8,
                  color = "white",
                  weight = 0.5,
                  popup = ~paste("Police Records:", records),
                  group = "Crime Concentration",
                  highlightOptions = highlightOptions(weight = 2,color = "black") ) %>%
      # Add council district boundaries
      addPolygons(data = st_transform(crime_districts, 4326),
                  color = "navy",
                  weight = 2,
                  fill = FALSE,
                  group = "Council Districts",
                  options = pathOptions(interactive = FALSE)) %>%
      # Add council district labels
      addLabelOnlyMarkers(data = crime_districts %>%
                            st_point_on_surface() %>%
                            st_transform(4326),
                          label = ~paste("District", District),
                          group = "Council Districts",
                          labelOptions = labelOptions(noHide = TRUE,
                                                      direction = "center")) %>%
      # Add crime legend
      addLegend(pal = crime_pal,
                values = crime_grid$records,
                title = "Police Records per Cell",
                position = "bottomright",
                opacity = 1,
                group = "Crime Concentration") %>%
      # Add overlay contrl
      addLayersControl(overlayGroups = c("Crime Concentration", "Council Districts"),
                       options = layersControlOptions(collapsed = FALSE))
  }) # End crimeMap
  
  # Police records over time
  # Used AI to help me format as I was having trouble getting axis labels to render and implement seasonality.
  # used base R as it had a bit more luck in getting the labels correct
  output$crimeMonthPlot <- renderPlot({
    # Summarize records by month
    monthly_crime <- filtered_crime() %>%
      mutate(month = as.Date(format(date, "%Y-%m-01"))) %>%
      count(month) %>%
      complete(
        month = seq(
          as.Date(format(input$crimeDateFilter[1], "%Y-%m-01")),
          as.Date(format(input$crimeDateFilter[2], "%Y-%m-01")),
          by = "month"
        ),
        fill = list(n = 0)
      )
    
    # Establish empty plot
    plot(monthly_crime$month, monthly_crime$n,
         type = "n",
         ylim = c(0, max(1, monthly_crime$n)),
         xlab = "Month",
         ylab = "Police Records")
    
    # Highlight winter and summer
    for (year in unique(format(monthly_crime$month, "%Y"))) {
      rect(as.Date(paste0(year, "-01-01")), 0,
           as.Date(paste0(year, "-03-01")), par("usr")[4],
           col = "aliceblue", border = NA)
      rect(as.Date(paste0(year, "-06-01")), 0,
           as.Date(paste0(year, "-09-01")), par("usr")[4],
           col = "cornsilk", border = NA)
      rect(as.Date(paste0(year, "-12-01")), 0,
           as.Date(paste0(year, "-12-31")) + 1, par("usr")[4],
           col = "aliceblue", border = NA)
    }
    
    # Add monthly records
    lines(monthly_crime$month, monthly_crime$n,
          type = "o", col = "steelblue", pch = 16, lwd = 2)
    
    # Add seasonal legend
    legend("top",
           inset = c(0, -0.12),
           legend = c("Winter", "Summer"),
           fill = c("aliceblue", "cornsilk"),
           horiz = TRUE, bty = "n", xpd = NA)
  }, execOnResize = TRUE) # end crimeMonthPlot
  
  # Police records by council district
  output$crimeStreetPlot <- renderPlot({
    # Summarize records by district
    district_summary <- filtered_crime() %>%
      filter(!is.na(District)) %>%
      count(District) %>%
      mutate(District = paste("District", District))
    validate(need(nrow(district_summary) > 0,
                  "No district records match the selected dates."))
    ggplot(district_summary,
           aes(x = n, y = reorder(District, n))) +
      geom_col(fill = "steelblue") +
      geom_text(aes(label = n), hjust = -0.3) +
      scale_x_continuous(breaks = scales::breaks_pretty(n = 5),
                         labels = scales::label_comma(),
                         expand = expansion(mult = c(0, 0.15))) +
      labs(x = "Police Records",
           y = NULL) +
      theme_minimal() +
      theme(axis.text.x.bottom = element_text(color = "black"),
            axis.text.y.left = element_text(color = "black"))
  }) # End crimeStreetPlot
  
  # Police records by day of week
  output$crimeDayPlot <- renderPlot({
    # Summarize records by day of week
    daily_crime <- filtered_crime() %>%
      mutate(
        day = factor(
          format(date, "%u"),
          levels = as.character(1:7),
          labels = c("Monday", "Tuesday", "Wednesday",
                     "Thursday", "Friday", "Saturday", "Sunday"))) %>%
      count(day, .drop = FALSE)
    ggplot(daily_crime, aes(x = day, y = n)) +
      geom_col(fill = "steelblue") +
      geom_text(aes(label = n), vjust = -0.5) +
      scale_y_continuous(breaks = scales::breaks_pretty(n = 5),
                         labels = scales::label_comma(),
                         expand = expansion(mult = c(0, 0.15))) +
      labs(x = "Day of Week", y = "Police Records") +
      theme_minimal() +
      theme(axis.text.x.bottom = element_text(color = "black"),
            axis.text.y.left = element_text(color = "black"))
  }) # End crimeDayPlot
  
  ################################
  # STREETLIGHT ANALYSIS - JOHN
  ################################
  
  # Display total streetlights within South Bend
  output$lights_total <- renderValueBox({
    valueBox(
      format(nrow(city_streetlights), big.mark = ","),
      "Total Streetlights",
      icon = icon("lightbulb"),
      color = "green"
    )
  })
  
  # Display citywide streetlight density
  output$lights_density <- renderValueBox({
    valueBox(
      round(city_density_summary$Lights_Per_km2, 1),
      "Lights per km2",
      icon = icon("map"),
      color = "blue"
    )
  })
  
  # Display low-output streetlights
  output$lights_low <- renderValueBox({
    valueBox(
      format(city_light_summary$Low_Output, big.mark = ","),
      "Low Output",
      icon = icon("adjust"),
      color = "yellow"
    )
  })
  
  # Display streetlights with unknown output
  output$lights_unknown <- renderValueBox({
    valueBox(
      format(city_light_summary$Unknown_Output, big.mark = ","),
      "Unknown Output",
      icon = icon("question-circle"),
      color = "black"
    )
  })
  
  # Display the existing interactive brightness map
  output$lights_brightness_map <- renderLeaflet({
    brightness_map
  })
  
  # Display the existing city density map
  output$lights_density_map <- renderLeaflet({
    city_density_map
  })
  
  # Display brightness distribution within city boundaries
  output$lights_brightness_chart <- renderPlot({
    ggplot2::ggplot(
      sf::st_drop_geometry(city_streetlights),
      ggplot2::aes(
        x = Brightness_Group,
        fill = Brightness_Group
      )
    ) +
      ggplot2::geom_bar() +
      ggplot2::coord_flip() +
      ggplot2::scale_fill_manual(
        values = c(
          "Low Output" = "#A16207",
          "Moderate Output" = "#EAB308",
          "High Output" = "#2563EB",
          "Unknown" = "#808080"
        )
      ) +
      ggplot2::labs(
        x = NULL,
        y = "Number of Streetlights"
      ) +
      ggplot2::theme_minimal() +
      ggplot2::theme(legend.position = "none")
  })
  
  ############################
  # PARKS LOCATIONS AND FEATURES
  ############################
  
  # Total park locations
  output$totalParks <- renderValueBox({
    valueBox(
      nrow(parks),
      "Park Locations",
      icon = icon("tree"),
      color = "green"
    )
  })
  
  # Total park classifications
  output$totalParkTypes <- renderValueBox({
    valueBox(
      n_distinct(parks$Park_Type),
      "Park Types",
      icon = icon("list"),
      color = "green"
    )
  })
  
  # Total ZIP codes
  output$totalZipCodes <- renderValueBox({
    valueBox(
      n_distinct(parks$Zip_Code),
      "ZIP Codes",
      icon = icon("map-marker-alt"),
      color = "green"
    )
  })
  
  ################################
  # PARK LOCATIONS BY TYPE
  ################################
  output$parkTypePlot <- renderPlot({
    ggplot(park_type_summary,
           aes(x = reorder(Park_Type, n), y = n)) +
      geom_col(fill = "seagreen") +
      geom_text(aes(label = n), hjust = -0.3) +
      coord_flip() +
      labs(
        title = "Park Locations by Type",
        subtitle = "Distribution of recreational locations in South Bend",
        x = NULL,
        y = "Number of Locations",
        caption = "Source: South Bend Parks Locations and Features"
      ) +
      scale_y_continuous(
        limits = c(0, max(park_type_summary$n) * 1.2)
      ) +
      theme_minimal() +
      theme(
        plot.title = element_text(hjust = 0.5, face = "bold"),
        plot.subtitle = element_text(hjust = 0.5),
        plot.caption = element_text(hjust = 0.5),
        panel.grid.major.y = element_blank(),
        panel.grid.minor = element_blank()
      )
  }) # End parkTypePlot
  
  # Park Locations by ZIP Code
  output$parkZipPlot <- renderPlot({
    ggplot(park_zip_summary,
           aes(x = reorder(as.factor(Zip_Code), -n), y = n)) +
      geom_col(fill = "seagreen") +
      geom_text(aes(label = n), vjust = -0.5) +
      labs(
        title = "Park Locations by ZIP Code",
        subtitle = "Geographic distribution of parks in South Bend",
        x = "ZIP Code",
        y = "Number of Locations",
        caption = "Source: South Bend Parks Locations and Features"
      ) +
      scale_y_continuous(
        limits = c(0, max(park_zip_summary$n) * 1.2)
      ) +
      theme_minimal() +
      theme(
        plot.title = element_text(hjust = 0.5, face = "bold"),
        plot.subtitle = element_text(hjust = 0.5),
        plot.caption = element_text(hjust = 0.5),
        panel.grid.major.x = element_blank(),
        panel.grid.minor = element_blank()
      )
  }) # End parkZipPlot
  
  # Top 10 Most Common Recreational Features
  output$parkFeaturePlot <- renderPlot({
    ggplot(top_features,
           aes(x = reorder(Feature, Count), y = Count)) +
      geom_col(fill = "seagreen") +
      geom_text(aes(label = Count), hjust = -0.3) +
      coord_flip() +
      labs(
        title = "Most Common Recreational Features",
        subtitle = "Top 10 recorded park features in South Bend",
        x = NULL,
        y = "Number of Locations",
        caption = "Source: South Bend Parks Locations and Features"
      ) +
      scale_y_continuous(
        limits = c(0, max(top_features$Count) * 1.2)
      ) +
      theme_minimal() +
      theme(
        plot.title = element_text(hjust = 0.5, face = "bold"),
        plot.subtitle = element_text(hjust = 0.5),
        plot.caption = element_text(hjust = 0.5),
        panel.grid.major.y = element_blank(),
        panel.grid.minor = element_blank()
      )
  }) # End parkFeaturePlot
  
  # Interactive Park Locations Map
  
  # Filter parks by park type and Zip and features
  filtered_parks <- reactive({
    # Start with all park locations
    filtered <- parks.spatial
    
    # Filter by park type
    if (input$parkTypeFilter != "All") {
      filtered <- filtered %>%
        filter(Park_Type == input$parkTypeFilter)
    }
    
    # Filter by ZIP code
    if (input$parkZipFilter != "All") {
      filtered <- filtered %>%
        filter(Zip_Code == input$parkZipFilter)
    }
    
    # Filter by recreational feature
    if (input$parkFeatureFilter != "All") {
      filtered <- filtered %>%
        filter(.data[[input$parkFeatureFilter]] > 0)
    }
    
    # Return filtered spatial data
    filtered
  })
  
  # Dynamic count of filtered park locations
  output$parkCount <- renderText({
    paste(
      "Displaying",
      nrow(filtered_parks()),
      "of",
      nrow(parks),
      "park locations"
    )
  })
  
  output$parkMap <- renderLeaflet({
    validate(
      need(nrow(filtered_parks()) > 0,
           "No parks match the selected filters.")
    )
    leaflet() %>%
      addProviderTiles(providers$Esri.WorldImagery) %>%
      addCircleMarkers(
        data = filtered_parks(),
        popup = ~popup,
        color = ~park_pal(Park_Type),
        radius = 6,
        stroke = 1,
        weight = 1,
        opacity = 1,
        fillOpacity = 0.9
      ) %>%
      addLegend(
        pal = park_pal,
        values = parks.spatial$Park_Type,
        title = "Park Type",
        position = "bottomright",
        opacity = 1
      )
  }) # End parkMap
  
  #####################################
  # INTEGRATED SPATIAL ANALYSIS
  #####################################
  
  # Filter police records by council district
  spatial_filtered_crime <- reactive({
    req(input$spatialDistrictFilter)
    filtered <- crime_analysis
    if (input$spatialDistrictFilter != "All") {
      filtered <- filtered %>%
        filter(District == input$spatialDistrictFilter)
    }
    filtered
  })
  
  # Filter streetlights by council district
  spatial_filtered_lights <- reactive({
    req(input$spatialDistrictFilter)
    filtered <- lights_analysis
    if (input$spatialDistrictFilter != "All") {
      filtered <- filtered %>%
        filter(District == input$spatialDistrictFilter)
    }
    filtered
  })
  
  # Filter parks by council district
  spatial_filtered_parks <- reactive({
    req(input$spatialDistrictFilter)
    filtered <- parks_analysis
    if (input$spatialDistrictFilter != "All") {
      filtered <- filtered %>%
        filter(District == input$spatialDistrictFilter)
    }
    filtered
  })
  
  # Filter integrated grid cells by council district
  spatial_filtered_grid <- reactive({
    req(input$spatialDistrictFilter)
    filtered <- integrated_grid
    if (input$spatialDistrictFilter != "All") {
      selected_district <- crime_districts %>%
        filter(District == input$spatialDistrictFilter) %>%
        st_transform(4326)
      filtered <- filtered %>%
        st_filter(
          selected_district,
          .predicate = st_intersects
        )
    }
    filtered
  })
  
  # Identify grid cells with police records
  # but no recorded streetlights
  spatial_no_lights_grid <- reactive({
    spatial_filtered_grid() %>%
      filter(
        Crime_Count > 0,
        Streetlight_Count == 0
      )
  })
  
  # Filter park proximity by council district
  spatial_filtered_proximity <- reactive({
    req(input$spatialDistrictFilter)
    filtered <- park_proximity
    if (input$spatialDistrictFilter != "All") {
      filtered <- filtered %>%
        filter(District == input$spatialDistrictFilter)
    }
    filtered
  })
  
  # Summarize police records by park proximity
  spatial_proximity_summary <- reactive({
    spatial_filtered_proximity() %>%
      st_drop_geometry() %>%
      group_by(Park_Proximity, .drop = FALSE) %>%
      summarise(
        Records = n(),
        .groups = "drop"
      ) %>%
      mutate(
        Percentage = if (sum(Records) > 0) {
          round(Records / sum(Records) * 100, 2)
        } else {
          0
        }
      )
  })
  
  # Summarize police records by streetlight coverage
  spatial_coverage_summary <- reactive({
    spatial_filtered_grid() %>%
      st_drop_geometry() %>%
      mutate(
        Coverage = case_when(
          Streetlight_Count > 0 ~ "With Recorded Streetlights",
          Streetlight_Count == 0 ~ "Without Recorded Streetlights"
        )
      ) %>%
      group_by(Coverage) %>%
      summarise(
        Records = sum(Crime_Count),
        .groups = "drop"
      ) %>%
      mutate(
        Percentage = if (sum(Records) > 0) {
          round(Records / sum(Records) * 100, 2)
        } else {
          0
        }
      )
  })
  
  # Total police records within selected district
  output$spatialCrimeTotal <- renderValueBox({
    valueBox(
      format(
        nrow(spatial_filtered_crime()),
        big.mark = ","
      ),
      "Police Records",
      icon = icon("shield"),
      color = "blue"
    )
  })
  
  # Total streetlights within selected district
  output$spatialLightsTotal <- renderValueBox({
    valueBox(
      format(
        nrow(spatial_filtered_lights()),
        big.mark = ","
      ),
      "Streetlights",
      icon = icon("lightbulb"),
      color = "yellow"
    )
  })
  
  # Total park locations within selected district
  output$spatialParksTotal <- renderValueBox({
    valueBox(
      format(
        nrow(spatial_filtered_parks()),
        big.mark = ","
      ),
      "Park Locations",
      icon = icon("tree"),
      color = "green"
    )
  })
  
  # Total grid cells containing police records
  # but no recorded streetlights
  output$spatialNoLightsCells <- renderValueBox({
    valueBox(
      format(
        nrow(spatial_no_lights_grid()),
        big.mark = ","
      ),
      "Grid Cells Without Recorded Streetlights",
      icon = icon("th"),
      color = "yellow"
    )
  })
  
  # Total police records within grid cells
  # without recorded streetlights
  output$spatialNoLightsRecords <- renderValueBox({
    valueBox(
      format(
        sum(spatial_no_lights_grid()$Crime_Count),
        big.mark = ","
      ),
      "Police Records in These Cells",
      icon = icon("shield"),
      color = "yellow"
    )
  })
  
  # Percentage of police records within grid cells
  # without recorded streetlights
  output$spatialNoLightsPercent <- renderValueBox({
    total_records <- sum(
      spatial_filtered_grid()$Crime_Count
    )
    no_lights_records <- sum(
      spatial_no_lights_grid()$Crime_Count
    )
    percentage <- if (total_records > 0) {
      round(
        no_lights_records / total_records * 100,
        2
      )
    } else {
      0
    }
    valueBox(
      paste0(percentage, "%"),
      "Police Records in These Cells (%)",
      icon = icon("percent"),
      color = "yellow"
    )
  })
  
  # Integrated Crime Spatial Map
  output$integratedMap <- renderLeaflet({
    leaflet() %>%
      addProviderTiles(providers$Esri.WorldImagery) %>%
      # Crime locations
      addCircleMarkers(
        data = st_transform(spatial_filtered_crime(), 4326),
        color = "red",
        radius = 3,
        stroke = FALSE,
        fillOpacity = 0.5,
        group = "Crime Records"
      ) %>%
      # Streetlight locations by brightness
      addCircleMarkers(
        data = st_transform(spatial_filtered_lights(), 4326),
        color = ~light_pal(Brightness_Group),
        radius = 3,
        stroke = FALSE,
        fillOpacity = 0.8,
        popup = ~popup,
        group = "Streetlights"
      ) %>%
      # Park locations
      addCircleMarkers(
        data = st_transform(spatial_filtered_parks(), 4326),
        color = "limegreen",
        radius = 6,
        stroke = FALSE,
        fillOpacity = 0.9,
        popup = ~popup,
        group = "Parks"
      ) %>%
      # Council district boundaries
      addPolygons(
        data = st_transform(crime_districts, 4326),
        color = "white",
        weight = 2,
        fill = FALSE,
        group = "Council Districts",
        options = pathOptions(interactive = FALSE)
      ) %>%
      # Council district labels
      addLabelOnlyMarkers(
        data = crime_districts %>%
          st_point_on_surface() %>%
          st_transform(4326),
        label = ~paste("District", District),
        group = "Council Districts",
        labelOptions = labelOptions(
          noHide = TRUE,
          direction = "center"
        )
      ) %>%
      # Interactive layer controls
      addLayersControl(
        overlayGroups = c(
          "Crime Records",
          "Streetlights",
          "Parks",
          "Council Districts"
        ),
        options = layersControlOptions(
          collapsed = FALSE
        )
      ) %>%
      # Map legend
      addLegend(
        position = "bottomright",
        colors = c(
          "red",
          "#A16207",
          "#EAB308",
          "#2563EB",
          "#808080",
          "limegreen"
        ),
        labels = c(
          "Crime Records",
          "Low Output",
          "Moderate Output",
          "High Output",
          "Unknown Output",
          "Parks"
        ),
        title = "Spatial Data",
        opacity = 1
      )
  }) # End integratedMap
  
  # Integrated spatial grid analysis map
  output$integratedGridMap <- renderLeaflet({
    # Establish police record color palette
    integrated_grid_pal <- colorBin(
      palette = "Reds",
      domain = integrated_grid$Crime_Count,
      bins = c(0, 1, 5, 10, 25, 50, 100, Inf),
      right = FALSE
    )
    
    # Create interactive grid map
    leaflet() %>%
      addProviderTiles(providers$Esri.WorldImagery) %>%
      setView(
        lng = -86.25,
        lat = 41.68,
        zoom = 12
      ) %>%
      # Add integrated grid polygons
      addPolygons(
        data = spatial_filtered_grid(),
        fillColor = ~integrated_grid_pal(Crime_Count),
        fillOpacity = 0.8,
        color = "white",
        weight = 0.5,
        popup = ~paste0(
          "<b>Integrated Grid Information</b><br>",
          "Police Records: ", Crime_Count, "<br>",
          "Streetlights: ", Streetlight_Count, "<br>",
          "Low Output: ", Low_Output, "<br>",
          "Moderate Output: ", Moderate_Output, "<br>",
          "High Output: ", High_Output, "<br>",
          "Unknown Output: ", Unknown_Output, "<br>",
          "Park Locations: ", Park_Count
        ),
        group = "Police Record Concentration",
        highlightOptions = highlightOptions(
          weight = 2,
          color = "yellow"
        )
      ) %>%
      # Highlight police records without recorded streetlights
      addPolygons(
        data = spatial_no_lights_grid(),
        fillColor = "orange",
        fillOpacity = 0.8,
        color = "yellow",
        weight = 1,
        popup = ~paste0(
          "<b>No Recorded Streetlights</b><br>",
          "Police Records: ", Crime_Count, "<br>",
          "Streetlights: ", Streetlight_Count, "<br>",
          "Park Locations: ", Park_Count
        ),
        group = "Police Records Without Streetlights",
        highlightOptions = highlightOptions(
          weight = 3,
          color = "white"
        )
      ) %>%
      # Add council district boundaries
      addPolygons(
        data = st_transform(crime_districts, 4326),
        color = "white",
        weight = 2,
        fill = FALSE,
        group = "Council Districts",
        options = pathOptions(interactive = FALSE)
      ) %>%
      # Add council district labels
      addLabelOnlyMarkers(
        data = crime_districts %>%
          st_point_on_surface() %>%
          st_transform(4326),
        label = ~paste("District", District),
        group = "Council Districts",
        labelOptions = labelOptions(
          noHide = TRUE,
          direction = "center"
        )
      ) %>%
      # Add police record legend
      addLegend(
        pal = integrated_grid_pal,
        values = spatial_filtered_grid()$Crime_Count,
        title = "Police Records per Cell",
        position = "bottomright",
        opacity = 1,
        group = "Police Record Concentration"
      ) %>%
      # Add legend for grid cells without recorded streetlights
      addLegend(
        position = "bottomleft",
        colors = "orange",
        labels = "Police Records / No Recorded Streetlights",
        title = "Streetlight Coverage",
        opacity = 0.8,
        group = "Police Records Without Streetlights"
      ) %>%
      # Add overlay controls
      addLayersControl(
        overlayGroups = c(
          "Police Record Concentration",
          "Police Records Without Streetlights",
          "Council Districts"
        ),
        options = layersControlOptions(
          collapsed = FALSE
        )
      ) %>%
      # Hiding streetlight analysis layer by default
      hideGroup("Police Records Without Streetlights")
  }) # End integratedGridMap
  
  # Police records by park proximity
  output$spatialParkProximityPlot <- renderPlot({
    plot_data <- spatial_proximity_summary()
    ggplot(
      plot_data,
      aes(
        x = Park_Proximity,
        y = Records
      )
    ) +
      geom_col(fill = "seagreen") +
      geom_text(
        aes(
          label = paste0(
            format(Records, big.mark = ","),
            " (", Percentage, "%)"
          )
        ),
        hjust = -0.1
      ) +
      coord_flip() +
      scale_x_discrete(
        limits = rev(levels(park_proximity$Park_Proximity))
      ) +
      scale_y_continuous(
        limits = c(
          0,
          max(1, max(plot_data$Records)) * 1.35
        )
      ) +
      labs(
        title = "Police Records by Park Proximity",
        subtitle = "Distance to the nearest recorded park location",
        x = NULL,
        y = "Number of Police Records",
        caption = "Source: South Bend Police Data and Parks Locations and Features"
      ) +
      theme_minimal() +
      theme(
        plot.title = element_text(face = "bold"),
        panel.grid.major.y = element_blank(),
        panel.grid.minor = element_blank()
      )
  }) # End spatialParkProximityPlot
  
  # Police records by streetlight coverage
  output$spatialCoveragePlot <- renderPlot({
    plot_data <- spatial_coverage_summary()
    ggplot(
      plot_data,
      aes(
        x = Coverage,
        y = Records,
        fill = Coverage
      )
    ) +
      geom_col() +
      geom_text(
        aes(
          label = paste0(
            format(Records, big.mark = ","),
            " (", Percentage, "%)"
          )
        ),
        hjust = -0.1
      ) +
      coord_flip() +
      scale_fill_manual(
        values = c(
          "With Recorded Streetlights" = "steelblue",
          "Without Recorded Streetlights" = "orange"
        )
      ) +
      scale_y_continuous(
        limits = c(
          0,
          max(1, max(plot_data$Records)) * 1.35
        )
      ) +
      labs(
        title = "Police Records by Streetlight Coverage",
        subtitle = "Comparison within 250-meter grid cells",
        x = NULL,
        y = "Number of Police Records",
        caption = "Source: South Bend Police and Streetlight Data"
      ) +
      theme_minimal() +
      theme(
        plot.title = element_text(face = "bold"),
        legend.position = "none",
        panel.grid.major.y = element_blank(),
        panel.grid.minor = element_blank()
      )
  }) # End spatialCoveragePlot
} # End server

#######################
# RUN THE APPLICATION #
#######################
shinyApp(ui = ui, server = server)
