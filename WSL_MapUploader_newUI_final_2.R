library(shiny)
library(leaflet)
library(httr)
library(xml2)
library(terra)

# Variables
r <- reactiveValues()
r$layer <- NULL
r$workspace <- NULL

# ----------------------------
# CONFIG ####
# ----------------------------
geoserver_url <- "http://localhost:8080/geoserver"
r$workspace <- "MapUploader_test"
username <- "admin"
password <- "geoserver"
target_crs <- "EPSG:3857"

options(shiny.maxRequestSize = 100 * 1024^2)



# ----------------------------
# UI ----
# ----------------------------
ui <- fluidPage(
  tags$head(
    tags$style(HTML("
      /* Fullscreen map */
      html, body, #map { height: 100%; margin: 0; padding: 0; }

      /* Top header (logo + title) centered */
      #header {
        position: absolute;
        top: 10px;
        left: 50%;
        transform: translateX(-50%);
        z-index: 1000;
        display: flex;
        align-items: center;
        background-color: rgba(0, 98, 104, 0.9); /* #006268 with transparency */
        padding: 5px 15px;
        border-radius: 8px;
        font-family: 'Franklin Gothic Book', sans-serif;
      }

      #header img {
        height: 50px;
        margin-right: 10px;
      }

      #header h1 {
        font-size: 2em;
        color: white;
        margin: 0;
      }

      /* Bottom upload container */
      #upload-container {
        position: absolute;
        bottom: 20px;
        left: 50%;
        transform: translateX(-50%);
        z-index: 1000;
        display: flex;
        align-items: center;
        background-color: rgba(255,255,255,0.95);
        padding: 8px 12px;
        border-radius: 8px;
      }

      /* Make the browse button taller and styled */
      #upload-container .shiny-file-input .btn-file {
        background-color: #006268 !important;
        color: white !important;
        font-size: 1.1em;
        font-weight: bold;
        padding: 10px 20px;
        border-radius: 5px;
        height: 42px; /* slightly taller than file name field */
      }

      /* Optional: spacing between file name text and button */
      #upload-container .shiny-file-input input[type='text'] {
        height: 42px;
      }

      #status {
        margin-left: 10px;
        font-size: 0.9em;
        color: #006268;
      }
    "))
  ),
  
  # Top header
  div(id = "header",
      img(src = "logo.png", alt = "Logo"), # Replace with your logo
      h1("Map Uploader")
  ),
  
  # Bottom upload button + file input
  div(id = "upload-container",
      # Dynamic map link above bottom button
      div(id = "map-link-container",
          uiOutput("map_link_ui"),
          style = "
        position:absolute; 
        bottom:120px; 
        left:50%; 
        transform:translateX(-50%);
        z-index:1000; 
        text-align:center;
    "
      ),
      fileInput(
        "geotiff", 
        NULL, 
        accept = c(".tif", ".tiff"), 
        buttonLabel = "Browse & Upload"
      ),
      textOutput("status")
  ),
  
  # Fullscreen map
  leafletOutput("map", height = "100vh")
)

# ----------------------------
# SERVER
# ----------------------------
server <- function(input, output, session) {
  
  output$map <- renderLeaflet({
    leaflet() %>%
      addProviderTiles("OpenStreetMap") %>%
      setView(lng = 0, lat = 0, zoom = 2)
  })
  
  # Trigger upload when file is selected
  observeEvent(input$geotiff, {
    
    req(input$geotiff)
    
    original_path <- input$geotiff$datapath
    r$layer <- tools::file_path_sans_ext(input$geotiff$name)
    
    output$status <- renderText("🔄 Reprojecting raster...")
    
    # Load raster
    raster <- rast(original_path)
    
    # Reproject to Web Mercator
    r_proj <- project(raster, target_crs, method = "bilinear")
    warped_path <- file.path(tempdir(), paste0(r$layer, "_3857.tif"))
    writeRaster(r_proj, warped_path, overwrite = TRUE)
    
    output$status <- renderText("⬆ Uploading to GeoServer...")
    
    # Upload to GeoServer
    store_url <- paste0(
      geoserver_url,
      "/rest/workspaces/", r$workspace,
      "/coveragestores/", r$layer,
      "/file.geotiff"
    )
    
    upload_response <- PUT(
      url = store_url,
      authenticate(username, password),
      body = upload_file(warped_path),
      query = list(configure = "all"),
      encode = "raw",
      add_headers("Content-type" = "image/tiff")
    )
    
    if (status_code(upload_response) >= 300) {
      output$status <- renderText("❌ Upload failed")
      return()
    }
    
    # Publish coverage
    coverage_url <- paste0(
      geoserver_url,
      "/rest/workspaces/", r$workspace,
      "/coveragestores/", r$layer,
      "/coverages/", r$layer
    )
    
    coverage_xml <- paste0(
      "<coverage>",
      "<name>", r$layer, "</name>",
      "<nativeName>", r$layer, "</nativeName>",
      "<enabled>true</enabled>",
      "<srs>EPSG:3857</srs>",
      "</coverage>"
    )
    
    PUT(
      url = coverage_url,
      authenticate(username, password),
      body = coverage_xml,
      add_headers("Content-type" = "text/xml")
    )
    
    # Stream tiles to leaflet
    twms_url <- paste0(geoserver_url, "/ows?")
    
    # Compute raster bounds (in lat/lon) for Leaflet
    # Leaflet expects coordinates in EPSG:4326, so we need to transform
    r_latlon <- project(r_proj, "EPSG:4326")  # Transform to lat/lon
    ext <- ext(r_latlon)  # Get xmin, xmax, ymin, ymax
   
    leafletProxy("map") %>%
      clearTiles() %>%
      addProviderTiles("OpenStreetMap") %>%
      addWMSTiles(
        baseUrl = twms_url,
        layers = paste0(r$workspace, ":", r$layer),
        options = WMSTileOptions(
          format = "image/png",
          transparent = TRUE,
          version = "1.1.1",
          srs = "EPSG:3857"
        ),
        attribution = "GeoServer TWMS"
      ) %>%
      fitBounds(
        lng1 = ext$xmin, lat1 = ext$ymin,
        lng2 = ext$xmax, lat2 = ext$ymax
      )

    output$status <- renderText("✅ Reprojected, published & tiled")
  })
  
  output$map_link_ui <- renderUI({
    req(input$geotiff)  # only show after a file is uploaded
    
    new_link <- paste0("http://shiny16.wsl.ch:3838/frueh/MapExplorer?workspace=",r$workspace,"&layer=", r$layer)
    
    tagList(
      div(
        style = "
        display:inline-block; 
        background-color: rgba(255,255,255,0.9);
        padding: 10px 20px;
        border-radius: 8px;
        font-weight:bold;
        text-align:center;
        max-width:95%; 
        white-space:nowrap; 
      ",
        "Link to the Map Viewer: ",
        tags$a(href = new_link, new_link, target="_blank")
      ),
      div(
        style = "
        margin-top:4px; 
        font-size:1em; 
        color:#555; 
        text-align:center;
      ",
        "Copy/Paste to share"
      )
    )
  })
}

shinyApp(ui, server)