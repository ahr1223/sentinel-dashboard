# Load Required Libraries
library(shiny)
library(shinythemes)
library(bslib)      # Modern UI components
library(httr)       # API requests
library(jsonlite)   # JSON parsing
library(terra)      # Geospatial data handling
library(shinyjs)    # UI enhancements

# --- UI Setup with Modern Theme ---
ui <- page_sidebar(
  theme = bs_theme(version = 5, bootswatch = "flatly"), # Clean, professional look
  title = "Sentinel-2 Geo-Intelligence Dashboard",
  
  # Sidebar: User Controls
  sidebar = sidebar(
    title = "Analysis Controls",
    textInput("location", "Search Location:", value = "Rome, Italy", 
              placeholder = "e.g. Amazon Rainforest, Tokyo"),
    actionButton("run", "Analyze Remote Sensing Data", 
                 class = "btn-primary", icon = icon("satellite")),
    hr(),
    h5("System Status"),
    verbatimTextOutput("error_log", placeholder = TRUE),
    hr(),
    markdown("**Data Source:** Sentinel-2 L2A (Multispectral)")
  ),
  
  # Main Layout: Visualizations
  layout_column_wrap(
    width = 1/1, # Full width for main displays
    # Top Row: Primary Imagery
    navset_card_pill(
      nav_panel("True Color (RGB)", 
                card_body(plotOutput("rgb", height = "500px")),
                card_footer("Visual representation as seen by the human eye.")),
      nav_panel("NDVI Index", 
                card_body(plotOutput("ndvi_map", height = "500px")),
                card_footer("Normalized Difference Vegetation Index: Measures plant health.")),
      full_screen = TRUE
    ),
    
    # Bottom Row: Masking & Classification
    layout_column_wrap(
      width = 1/2,
      card(
        card_header("Vegetation Analysis (NDVI > 0.3)"),
        plotOutput("veg_map", height = "300px"),
        class = "border-success"
      ),
      card(
        card_header("Water Body Detection"),
        plotOutput("water_map", height = "300px"),
        class = "border-primary"
      )
    )
  )
)

# --- Server Logic with Deep Annotations ---
server <- function(input, output, session) {
  
  log_text <- reactiveVal("Ready for analysis...")
  
  # 1. GEOCODING ENGINE
  # Converts natural language (e.g., "Paris") into Lat/Lon Bounding Box
  get_coords <- function(place) {
    url <- paste0("https://nominatim.openstreetmap.org/search?q=", 
                  URLencode(place), "&format=json&limit=1")
    res <- GET(url, add_headers(`User-Agent` = "HackathonSentinelApp"))
    data <- fromJSON(content(res, "text"))
    
    if(length(data) == 0) return(NULL)
    
    lat <- as.numeric(data$lat); lon <- as.numeric(data$lon)
    # Define a ~6km x 4km study area
    return(c(lon - 0.03, lat - 0.02, lon + 0.03, lat + 0.02))
  }
  
  # 2. SENTINEL HUB INTEGRATION
  # Handles OAuth2.0 and Process API (L2A Data)
  get_sentinel_data <- function(bbox) {
    client_id <- "c7b763a6-dd3a-49ab-b02f-f16f25f15285"
    client_secret <- "7pzUYVmIgorIBRSM0PHXUgguhk8sTgnP"
    
    # Authenticate and get Bearer Token
    token_res <- POST("https://services.sentinel-hub.com/oauth/token",
                      body = list(grant_type="client_credentials", 
                                  client_id=client_id, 
                                  client_secret=client_secret, 
                                  audience="https://services.sentinel-hub.com"),
                      encode="form")
    
    if(status_code(token_res) != 200) stop("Authentication Failed")
    access_token <- fromJSON(content(token_res,"text"))$access_token
    
    # Sentinel Process API Request
    # We fetch B02, B03, B04 (Visible) and B08 (Near-Infrared)
    response <- POST(
      "https://services.sentinel-hub.com/api/v1/process",
      add_headers("Authorization" = paste("Bearer", access_token),
                  "Accept" = "image/png", "Content-Type" = "application/json"),
      body = list(
        input = list(
          bounds = list(bbox = bbox, properties = list(crs = "http://www.opengis.net/def/crs/EPSG/0/4326")),
          data = list(list(type = "sentinel-2-l2a", 
                           dataFilter = list(timeRange = list(from = "2024-06-01T00:00:00Z", to = "2024-09-30T23:59:59Z"),
                                             mosaickingOrder = "mostRecent")))
        ),
        output = list(width = 800, height = 800, 
                      responses = list(list(identifier = "default", format = list(type = "image/png")))),
        evalscript = "//VERSION=3
        function setup() {
          return {
            input: [{bands: ['B02', 'B03', 'B04', 'B08'], units: 'REFLECTANCE'}],
            output: { bands: 4 }
          };
        }
        function evaluatePixel(sample) {
          // B08 is Near-Infrared, used for NDVI calculation
          return [sample.B04 * 2.5, sample.B03 * 2.5, sample.B02 * 2.5, sample.B08];
        }"
      ), encode = "json"
    )
    
    if(status_code(response) != 200) stop(paste("API Error:", content(response, "text")))
    
    # Save raw bytes to temporary raster
    writeBin(content(response, "raw"), "temp_sentinel.png")
    img <- rast("temp_sentinel.png")
    ext(img) <- c(bbox[1], bbox[3], bbox[2], bbox[4])
    crs(img) <- "EPSG:4326"
    return(img)
  }
  
  # 3. PROCESSING & RENDERING
  observeEvent(input$run, {
    req(input$location)
    log_text("Geocoding location...")
    
    withProgress(message = 'Accessing Satellite Constellation...', value = 0, {
      
      bbox <- get_coords(input$location)
      if(is.null(bbox)) {
        showNotification("Location Error: Try a different name.", type = "error")
        return()
      }
      
      incProgress(0.4, detail = "Retrieving Spectral Bands...")
      
      tryCatch({
        img <- get_sentinel_data(bbox)
        log_text("Crunching spectral data...")
        
        # NDVI = (NIR - RED) / (NIR + RED)
        # Band Indexing: img[[1]]=Red, img[[2]]=Green, img[[3]]=Blue, img[[4]]=NIR
        ndvi <- (img[[4]] - img[[1]]) / (img[[4]] + img[[1]])
        
        # Render Visuals
        output$rgb <- renderPlot({
          plotRGB(img, r=1, g=2, b=3, stretch="lin", main=paste("Satellite Imagery:", input$location))
        })
        
        output$ndvi_map <- renderPlot({
          plot(ndvi, col=rev(terrain.colors(50)), main="Vegetation Health Index (NDVI)")
        })
        
        output$veg_map <- renderPlot({
          # Thresholding: Values > 0.3 typically represent active photosynthesis
          plot(ndvi > 0.3, col=c("#eeeeee", "#27ae60"), legend=FALSE, main="Forestry Extent")
        })
        
        output$water_map <- renderPlot({
          # Water absorbs almost all NIR (Band 8), making it easy to mask
          plot(img[[4]] < 0.05, col=c("#eeeeee", "#2980b9"), legend=FALSE, main="Surface Water Mask")
        })
        
        log_text(paste("Analysis Complete for", input$location))
        
      }, error = function(e) {
        log_text(paste("Failure:", e$message))
      })
    })
  })
  
  output$error_log <- renderText({ log_text() })
}

shinyApp(ui, server)
