library(shiny)
library(leaflet)
library(httr)
library(xml2)
library(terra)
library(shinyjs)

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
# AUTHENTICATION ####
# ----------------------------
LDAP_HOST          <- "ldaps://dcda1.wsl.ch"
LDAP_BASE_DN       <- "dc=wsl,dc=ch"
LDAP_BIND_TEMPLATE <- "%s@wsl.ch"
LDAP_GROUP_DN      <- "CN=Biodiversität u Naturschutzbiologie,OU=Hierarchy,OU=Groups,DC=wsl,DC=ch"

ldap_bind <- function(username, password) {

  if (!nchar(trimws(username)) || !nchar(password))
    return(list(ok = FALSE, error = "Please enter your username and password."))

  if (grepl("[;|&`$<>'\"\\\\]", username))
    return(list(ok = FALSE, error = "Username contains invalid characters."))

  bind_dn <- sprintf(LDAP_BIND_TEMPLATE, username)

  pwfile <- tempfile()
  on.exit(unlink(pwfile), add = TRUE)
  f <- file(pwfile, "wb")
  writeChar(password, f, eos = NULL)
  close(f)
  Sys.chmod(pwfile, "0600")

  # Step 1: Verify credentials
  auth_cmd <- sprintf(
    " -x -H '%s' -D '%s' -y '%s' -b '%s' -s base '(objectClass=*)' dn 2>&1",
    LDAP_HOST, bind_dn, pwfile, LDAP_BASE_DN
  )
  auth_output   <- system(auth_cmd, intern = TRUE)
  auth_exitcode <- attr(auth_output, "status")
  if (is.null(auth_exitcode)) auth_exitcode <- 0L

  if (auth_exitcode != 0L) {
    collapsed <- paste(auth_output, collapse = " ")
    msg <- if (grepl("49|Invalid credentials", collapsed)) {
      "Incorrect username or password."
    } else if (grepl("Can't contact|Connect error", collapsed)) {
      "Cannot reach the LDAP server. Contact IT."
    } else {
      "Authentication failed. Please try again."
    }
    return(list(ok = FALSE, error = msg))
  }

  # Step 2: Fetch user attributes
  info_cmd <- sprintf(
    " -x -H '%s' -D '%s' -y '%s' -b '%s' '(sAMAccountName=%s)' mail displayName department 2>&1",
    LDAP_HOST, bind_dn, pwfile, LDAP_BASE_DN, username
  )
  info_output <- system(info_cmd, intern = TRUE)

  parse_ldap <- function(lines) {
    pairs <- grep("^[a-zA-Z]+: ", lines, value = TRUE)
    result <- list()
    for (p in pairs) {
      parts <- strsplit(p, ": ", fixed = TRUE)[[1]]
      if (length(parts) >= 2) result[[parts[1]]] <- paste(parts[-1], collapse = ": ")
    }
    result
  }

  user_info  <- parse_ldap(info_output)
  user_email <- user_info[["mail"]]

  if (is.null(user_email) || !nchar(user_email))
    return(list(ok = FALSE, error = "Could not retrieve your email address from the directory."))

  # Step 3: Check group membership recursively
  group_cmd <- sprintf(
    " -x -H '%s' -D '%s' -y '%s' -b '%s' '(&(objectClass=user)(memberOf:1.2.840.113556.1.4.1941:=%s))' mail 2>&1",
    LDAP_HOST, bind_dn, pwfile, LDAP_BASE_DN, LDAP_GROUP_DN
  )
  group_output <- system(group_cmd, intern = TRUE)
  group_emails <- gsub("^mail: ", "", grep("^mail: ", group_output, value = TRUE))

  if (!user_email %in% group_emails)
    return(list(ok = FALSE, error = "Your account is not authorised to access this application."))

  list(
    ok          = TRUE,
    error       = NULL,
    username    = username,
    email       = user_email,
    displayname = user_info[["displayName"]],
    department  = user_info[["department"]]
  )
}



# ----------------------------
# UI ----
# ----------------------------
ui <- fluidPage(
  useShinyjs(),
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

  # AUTHENTICATION ####
  auth <- reactiveValues(logged_in = FALSE, username = NULL)

  showModal(modalDialog(
    title = "Sign in",
    textInput("inp_user", "Username"),
    passwordInput("inp_pass", "Password"),
    uiOutput("login_error"),
    footer = tagList(
      actionButton("do_login", "Sign in", class = "btn-primary")
    ),
    easyClose = FALSE
  ))

  observeEvent(input$do_login, {
    result <- ldap_bind(
      username = trimws(input$inp_user),
      password = input$inp_pass
    )
    if (result$ok) {
      auth$logged_in <- TRUE
      auth$username  <- trimws(input$inp_user)
      removeModal()
    } else {
      output$login_error <- renderUI(
        div(style = "color:red; margin-top:8px;", result$error)
      )
    }
  })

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