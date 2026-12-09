######################## #
### GPKG            ####
######################## #
# gpkg UI
exploreUI <- function(id, opt) {
  ns <- NS(id)
  fluidPage(
    selectInput(ns("versionSel"), "Select model version:", choices = c("Version 4" ="v4", "Version 5" = "v5"), selected = "v5"),
    radioButtons(ns("sppDisplay"), "Display species names using: ",
                 choices = c("Species Code" = "speciesCode",
                             "Common Name" = "commonName",
                             "Scientific Name" = "scientificName"),
                 selected = "commonName", inline = TRUE),
    selectizeInput(ns("sppSelect"), "Select a species:",
                  choices = NULL,  multiple = TRUE,
                  options = list(placeholder = "Start typing to search...",
                                 maxItems = 12,
                                 maxOptions = 999, closeOnSelect = FALSE)),
   div(style = "color: white !important; margin: 15px; margin-top: 10px; font-size:13px;font-weight: bold", "  --  Or  --"),
   selectInput(ns("sppGroup"), label = div(style = "font-size:13px;margin-top: -10px;", "Select a group of species:"), choices = c("Please select", spp.grp), selected = "Please select"),
   radioButtons(ns("extentType"), label = div(style = "color: white !important; margin-top: 20px; font-size:13px;", "Select the model extent:"),
                choices = c("BCR" = "bcr", "Upload my study area" = "upload"),
                selected = "bcr", inline = TRUE),
   # "Browse..." button in grey (the sidebar text is white)
   tags$style(HTML(".aoi-upload .btn-file { color: grey !important; }")),
   conditionalPanel(
     condition = "input.extentType == 'upload'", ns = ns, class = "aoi-upload",
     fileInput(ns("aoiFile"), label = div(style = "font-size:13px;", "Upload a study area (polygon):"),
               multiple = TRUE,
               accept = c(".gpkg", ".geojson", ".json", ".kml", ".zip", ".shp", ".shx", ".dbf", ".prj", ".cpg")),
     div(style = "color: white !important; font-size:11px; margin-top: -15px; margin-bottom: 10px;",
         "GeoPackage, GeoJSON, KML, a zipped shapefile, or all the files of a shapefile (.shp, .shx, .dbf, .prj) selected together.")
   ),
   # BCR boxes are only shown when the extent is a BCR selection
   conditionalPanel(
     condition = "input.extentType == 'bcr'", ns = ns,
     uiOutput(ns("bcrCheckboxes"))
   ),
   uiOutput(ns("yrSelect")),
   actionButton(ns("getLayerNM"), "Visualize model(s)", icon = icon(name = "fas fa-crow", lib = "font-awesome"), style="width:250px"),
  )
}

bandUI  <- function(id) {
  ns <- NS(id)
  div(style = "margin-top: 40px;", hidden(selectInput(ns("band"), label = "Select band for visualization:", 
              choices = c("mean", "standard deviation", "detection distance"), 
              selected = "mean"
  )))
}

dwdUI <- function(id) {
  ns <- NS(id)
  tagList(
    useShinyjs(),
    tags$style(type="text/css", "#downloadData {background-color:white;color: black}"),
    # downloadButton() is a link (<a>): browsers ignore "disabled" on links, so the click
    # still went through and, with no model checked, saved Shiny's error page as an .html file
    tags$style(type="text/css", sprintf(
      "#%1$s[disabled], #%1$s.disabled {pointer-events: none; opacity: 0.5; cursor: not-allowed;}",
      ns("dwdNMoutput"))),
    div(style = "margin-top: 40px;",
        hidden(shinyjs::disabled(downloadButton(ns("dwdNMoutput"), "Download selected model(s)"))),
    )
  )
}

sppUI  <- function(id) {
  ns <- NS(id)
  uiOutput(ns("speciesboxes"))
}

# GPKG server module
exploreSERVER <- function(input, output, session, spp_list, layers, myMapProxy, reactiveVals, mapReady) {
  
  ns <- session$ns

  # Access reactive values from the list
  subunit_names <- reactiveVals$subunit_names
  mapCache <- reactiveVals$mapCache
  sppListCache <- reactiveVals$sppListCache
  sppSelectCache <- reactiveVals$sppSelectCache
  bcrCache <- reactiveVals$bcrCache
  
  observeEvent(input$versionSel,{
    bcr_map <- if (input$versionSel == "v5") bcrv5.map else bcrv4.map
    layers$bcr_reactive(bcr_map)

    # Extract unique values from the bcr_subunit column
    subnames <- unique(bcr_map$bcr)

    reactiveVals$subunit_names(subnames)
    
    output$bcrCheckboxes <- renderUI({
      req(subunit_names(), input$sppSelect, input$versionSel)
      
      if(input$sppDisplay != "speciesCode"){
        sppSelect <- spp_list %>%
          filter(!!sym(input$sppDisplay) %in% input$sppSelect) %>%
          pull(speciesCode)
      }else{
        sppSelect <- input$sppSelect
      }
      
      # BCRs available for this species
      # In v4 all BCRs are available for all species; birdlist only holds v5 BCRs
      valid_bcr <- if (input$versionSel == "v4") subunit_names() else
        birdlist$bcr[apply(birdlist[, sppSelect, drop = FALSE], 1, all)]
      
      checkbox_list <- lapply(subunit_names(), function(name) {

        cb <- checkboxInput(
          inputId = ns(name),
          label = name,
          value = name %in% bcrCache()
        )

        # Disable if species/BCR combination is FALSE
        if (!name %in% valid_bcr) {
          cb <- shinyjs::disabled(cb)
          cb <- shiny::tagAppendAttributes(cb, class = "disabled-bcr")
        }
        cb
      })
      
      div(
        class = "checkbox-grid",
        do.call(tagList, checkbox_list)
      )
    })
    if(input$versionSel == "v5"){
      output$yrSelect <- renderUI({
        selectizeInput(ns("modYr"), label = div(style = "font-size:13px;margin-top: -10px;", "Select the year"),
                       choices = model.year,  multiple = TRUE,selected = "2020")
      })
    }else{
      output$yrSelect <- renderUI({
        NULL  # This will remove the selectInput if versionSel is "v4"
      })
    }
  }, ignoreInit = FALSE)

  observeEvent(list(layers$bcr_reactive(), mapReady()),{
    req(layers$bcr_reactive(), mapReady())
    req(input$getLayerNM[1]==0)
    bcr_map <- layers$bcr_reactive()
    if(input$versionSel == "v5"){
      ncat <- 33
      bcr_map <- bcr_map[!bcr_map$bcr %in% c("Alaska", "Lower48", "Canada"), ]
    } else{
     ncat <- 16
    } 
    custom_palette <- RColorBrewer::brewer.pal(12, "Set3")  # Generate 12 colors from the Set3 palette
    custom_palette <- rep(custom_palette, length.out = ncat)  # Repeat the palette to get 25 colors
    pal <- colorFactor(palette = custom_palette, domain = bcr_map$bcr)
    pop = ~paste("BCR:", bcr)
    
    myMapProxy %>%
      clearGroup("BCR") %>%
      fitBounds(lng1 = -141.0, lat1 = 42, lng2 = -52.0, lat2 = 70) %>%
      addPolygons(data=bcr_map, color='black', fillColor = pal(bcr_map$bcr), fillOpacity = 0.8, weight=2, layerId = bcr_map$bcr, popup = pop, group="BCR", options = leafletOptions(pane = "ground")) %>%
      addLegend(pal = pal, values = bcr_map$bcr, opacity = 1, title = "BCR Subunit", position = "bottomright", group = "BCR", layerId = "legend_custom") %>%
      addLayersControl(position = "topright",
                       overlayGroups = c("BCR"),
                       options = layersControlOptions(collapsed = FALSE))
  }) 
  
  selected_subunits <- reactive({
    req(subunit_names())  # Ensure subunit names exist
    
    subunit_names()[map_lgl(subunit_names(), ~ input[[.x]] %||% FALSE)]
  })
  
  # Uploaded study area, dissolved into one polygon in EPSG:3978 (NULL until a valid file is read)
  studyarea <- reactiveVal(NULL)

  observeEvent(input$aoiFile, {
    aoi <- tryCatch(.read_studyarea(input$aoiFile), error = function(e) {
      showModal(modalDialog(
        title = "The study area could not be read",
        conditionMessage(e),
        easyClose = TRUE,
        footer = modalButton("OK")))
      NULL
    })
    studyarea(aoi)
  })

  observeEvent(list(selected_subunits(), input$extentType, studyarea()),{
    req(input$getLayerNM[1] ==0)
    req(layers$bcr_reactive())

    myMapProxy %>% clearGroup("highlighted")

    # Uploaded study area: show it instead of the checked BCRs
    if (identical(input$extentType, "upload")) {
      req(studyarea())
      aoi <- terra::project(studyarea(), "EPSG:4326")
      bb <- terra::ext(aoi)
      myMapProxy %>%
        fitBounds(bb$xmin, bb$ymin, bb$xmax, bb$ymax) %>%
        addPolygons(data = st_as_sf(aoi), color = "red", weight = 3, fill = FALSE, group = "highlighted", options = leafletOptions(pane = "overlay"))
      return()
    }

    bcr_map <- layers$bcr_reactive()
    selected_units <- subset(bcr_map, bcr_map$bcr %in% selected_subunits())

    if (length(selected_units) == 0) {
      return(NULL)
    }
    
    bbox_vals <- terra::ext(bcr_map)
    map_bounds <- c(bbox_vals$xmin, bbox_vals$ymin, bbox_vals$xmax, bbox_vals$ymax)
    
    myMapProxy %>% 
      fitBounds(map_bounds[1], map_bounds[2], map_bounds[3], map_bounds[4]) %>%
      addPolygons(data = st_as_sf(selected_units), fillColor = "red", fillOpacity = 0.7, weight = 2, color = "black", group = "highlighted", options = leafletOptions(pane = "overlay"))
  })
  
  # Update the Leaflet map when bcr_reactive() changes
  observe({
    req(spp_list)
    req(input$sppDisplay)
    
    sppURL <- bam_spp_list(input$versionSel, input$sppDisplay)
    sppOnline <- spp_list %>%
      filter(.data[[input$sppDisplay]] %in% sppURL)
      
    species_choices <- switch(input$sppDisplay,
                              "speciesCode" = sppOnline$speciesCode,
                              "commonName" = sppOnline$commonName,
                              "scientificName" = sppOnline$scientificName)
    
    if(!is.null(sppListCache())){
      sppCache <- sppOnline %>%
        filter(speciesCode %in% sppListCache())
    }else{
      sppCache <- NULL
    }
    
    species_selected <- switch(input$sppDisplay,
                              "speciesCode" = sppCache$speciesCode,
                              "commonName" = sppCache$commonName,
                              "scientificName" = sppCache$scientificName)

    updateSelectizeInput(session, "sppSelect", choices = species_choices, selected = species_selected, server = TRUE)
  })

  observeEvent(input$sppGroup, {
    req(spp_list)
    req(input$sppGroup !="Please select")
    
    sppURL <- bam_spp_list(input$versionSel, input$sppDisplay)
    sppOnline <- spp_list %>%
      filter(.data[[input$sppDisplay]] %in% sppURL)
    
    spp_listsub <- sppOnline %>%
      filter(.data[[input$sppGroup]] ==1)
    species_choices <- switch(input$sppDisplay,
                              "speciesCode" = sppOnline$speciesCode,
                              "commonName" = sppOnline$commonName,
                              "scientificName" = sppOnline$scientificName)
    species_selected <- switch(input$sppDisplay,
                              "speciesCode" = spp_listsub$speciesCode,
                              "commonName" = spp_listsub$commonName,
                              "scientificName" = spp_listsub$scientificName)
    updateSelectizeInput(session, "sppSelect", choices = species_choices, selected  = species_selected, server = TRUE)
  })
  
  observeEvent(input$getLayerNM,{
    
    use_aoi <- identical(input$extentType, "upload")

    if(is.null(input$sppSelect) ||
       (use_aoi && is.null(studyarea())) ||
       (!use_aoi && length(selected_subunits()) == 0)){
        # show pop-up ...
        showModal(modalDialog(
          title = if (use_aoi) "You must select a species and upload a study area before proceeding."
                  else "You must select both a species and a data extent before proceeding.",
          easyClose = TRUE,
          footer = modalButton("OK")))
        return()
      }

    req(layers$bcr_reactive())

    # Extent of the run: the checked BCRs, or the BCRs the uploaded study area overlaps
    aoi <- if (use_aoi) studyarea() else NULL
    sel <- if (use_aoi) .studyarea_bcr(aoi, input$versionSel) else selected_subunits()

    if (length(sel) == 0) {
      showModal(modalDialog(
        title = "Study area outside the model extent",
        "The uploaded study area does not overlap any BCR of the selected model version.",
        easyClose = TRUE,
        footer = modalButton("OK")))
      return()
    }

    # Polygon the rasters are cropped and masked to (NULL: the raster is used as is)
    crop_vec <- aoi

    # test on BCR: in v5, a multi-BCR selection must fall within one mosaic
    region <- NULL
    if (input$versionSel == "v5") {
      bcr_groups <- list(Canada = c("Canada", can.bcr),
                         Alaska = c("Alaska", alaska.bcr),
                         Lower48 = c("Lower48", lower48.bcr))

      mosaic <- names(bcr_groups)[vapply(bcr_groups, function(g) all(sel %in% g), logical(1))]

      if (length(mosaic) == 0) {
        showModal(modalDialog(
          title = if (use_aoi) "Invalid study area" else "Invalid BCR selection",
          if (use_aoi) paste0("The study area overlaps BCRs from more than one region (", paste(sel, collapse = ", "),
                              "). It must fall within a single region (Canada, Alaska or Lower 48).")
          else "The selected BCRs must all belong to the same region (Canada, Alaska or Lower 48).",
          easyClose = TRUE,
          footer = modalButton("OK")))
        return()
      }

      region <- if (length(sel) == 1) sel else mosaic[1]
      # Several BCRs checked: crop the region mosaic to them
      if (!use_aoi && length(sel) > 1 && all(!sel %in% c("Canada", "Alaska", "Lower48"))) {
        crop_vec <- BCRNMv5[values(BCRNMv5)$bcr %in% sel]
      }
    }

    bcr_map <- layers$bcr_reactive() %>% st_as_sf()
    
    req(mapCache() != input$getLayerNM[1])

    reactiveVals$mapCache(input$getLayerNM[1])
    # show pop-up ...
    showModal(modalDialog(
      title = "Please wait",
      "Processing display",
      easyClose = TRUE,
      footer = NULL))
    
    spp_listsub <- spp_list %>%
      filter(!!sym(input$sppDisplay) %in% input$sppSelect) %>%
      pull(speciesCode)
    
    reactiveVals$sppListCache(spp_listsub)
    
    yearSelect <- if(input$versionSel == "v5") input$modYr else NULL
    
    # Test on what is available
    if(any(sel == "mosaic") || input$versionSel == "v4"){
      spp_listfinal <- spp_listsub
    }else{
      spp_listfinal <- .filter_species_by_bcr(birdlist, spp_listsub, sel)
    }

    # More than one BCR: the layer is cropped from the mosaic of their region
    # (Canada, Alaska or Lower48), which does not exist for every species
    no_mosaic <- character()
    if (input$versionSel == "v5" && length(sel) > 1) {
      has_mosaic <- vapply(spp_listfinal, function(sp) isTRUE(birdlist[birdlist$bcr == region, sp]), logical(1))
      no_mosaic <- spp_listfinal[!has_mosaic]
      spp_listfinal <- spp_listfinal[has_mosaic]
    }

    # Species with no map for the selected extent: reported once processing is done
    # (shown here, the message was replaced by "Please wait" and closed by removeModal())
    dropped <- setdiff(spp_listsub, c(spp_listfinal, no_mosaic))

    # One line per reason, names shown the way the user chose to display species
    display_names <- function(codes) {
      spp_list %>% filter(speciesCode %in% codes) %>% pull(!!sym(input$sppDisplay))
    }
    removed_msg <- tagList(
      if (length(dropped) > 0)
        p("No map is available for the selected extent for: ",
          paste(display_names(dropped), collapse = ", "), "."),
      if (length(no_mosaic) > 0)
        p("No ", region, " mosaic is available for: ", paste(display_names(no_mosaic), collapse = ", "),
          ". Select one BCR at a time to see their maps.")
    )

    spp_filtered <- spp_list %>%
      filter(speciesCode %in% spp_listfinal) %>%
      pull(!!sym(input$sppDisplay)) %>%
      gsub(" ", "_", .)
    
    url <- version.url$url[version.url$version == input$versionSel]
    sppMap <- list()
    for (i in seq_along(spp_listfinal)){
      spp <- spp_listfinal[i]
      spp_name <- spp_filtered[i]

      if (input$versionSel == "v4") {
        r <- .crop_to_extent(rast(paste0(url,"pred-", spp, "-CAN-Mean.tif")), crop_vec)
        rast_names <- paste(spp_name, input$versionSel, sep = "_")
        sppMap[[rast_names]] <- r
      } else if (input$versionSel == "v5") {
        for (yr in yearSelect){
          r <- rast(paste0(url,"/",spp,"/", region, "/", spp,"_", region, "_", yr, ".tif"))
          r <- .crop_to_extent(r, crop_vec)
          rast_names <- paste(spp_name, input$versionSel, yr, sep = "_")
          sppMap[[rast_names]] <- r
        }
      }
    }

    if (length(sppMap) == 0) {
      showModal(modalDialog(
        title = "No map available for download for the species / BCR selected",
        removed_msg,
        easyClose = TRUE,
        footer = modalButton("OK")))
      return()
    }
    
    # New run: forget the display versions of the previous one (a layer name such as
    # "Ovenbird_v5_2020" can come back with a different BCR selection)
    rm(list = ls(reactiveVals$displayCache), envir = reactiveVals$displayCache)

    # Store in rv
    reactiveVals$sppSelectCache(sppMap)
    sppMap_layer <- lapply(sppMap, function(x) x[[1]])
    reactiveVals$bcrCache(sel)
    reactiveVals$studyareaCache(aoi)

    reactiveVals$band("1")
    reactiveVals$sppOnMap(names(sppMap)[1])

    # Zoom to the study area when one was uploaded, otherwise to the BCRs
    aoi_4326 <- if (use_aoi) terra::project(aoi, "EPSG:4326") else NULL
    bbox_vals <- terra::ext(if (use_aoi) aoi_4326 else bcr_map)
    map_bounds <- c(bbox_vals$xmin, bbox_vals$ymin, bbox_vals$xmax, bbox_vals$ymax)

    myMapProxy %>%
      clearControls() %>%
      #clearGroup("BCR") %>%
      clearGroup("highlighted") %>%
      clearGroup("Study area") %>%
      removeControl("legend_custom") %>%
      fitBounds(map_bounds[1], map_bounds[2], map_bounds[3], map_bounds[4]) %>%
      .add_species_layers(., sppMap_layer, reactiveVals$displayCache, band = 1)  %>%
      addPolygons(data=bcr_map, color='black', fillColor = "white", fillOpacity = 0.05, weight=2, layerId = bcr_map$bcr, popup = ~bcr, group="BCR", options = leafletOptions(pane = "overlay"))

    if (use_aoi) {
      myMapProxy %>%
        addPolygons(data = st_as_sf(aoi_4326), color = "red", fill = FALSE, weight = 3, group = "Study area", options = leafletOptions(pane = "overlay"))
    }

    # The legend is drawn by the legend observer in server.R
    if (length(dropped) > 0 || length(no_mosaic) > 0) {
      # Replaces "Please wait"
      showModal(modalDialog(
        title = "Some species were removed from the download",
        removed_msg,
        easyClose = TRUE,
        footer = modalButton("OK")))
    } else {
      removeModal()
    }
    
    # Band selection only exists once a v5 run is displayed (v4 rasters have a single band)
    if(input$versionSel == "v5"){
      shinyjs::show("band")
    } else {
      shinyjs::hide("band")
    }
    
    # Checkbox ids match the layers of this run, so every box points to a raster in sppSelectCache
    reactiveVals$inserted_ids(names(sppMap))
    
    output$speciesboxes <- renderUI({
      req(reactiveVals$inserted_ids())
      
      checkbox_list <- lapply(reactiveVals$inserted_ids(), function(id) {
        checkboxInput(inputId = ns(id),
                      label = tags$span(class = "dynamic-checkbox-label", id),
                      value = FALSE)
      })
      
      tagList(checkbox_list)
    })
   
    # Add download button to UI
    shinyjs::show("dwdNMoutput")
    .toggle_download("dwdNMoutput", FALSE)

    reactiveVals$data_ready(TRUE)
    
  }, ignoreNULL = TRUE)
  
  # Update map when band is selected
  observeEvent(input$band, {
    req(reactiveVals$sppSelectCache())
    req(input$versionSel == "v5")
    
    # Determine which layer to extract based on input$band
    band_index <- switch(input$band,
                          "mean" = 1,
                          "standard deviation" = 2,
                         3)   
    # Extract the selected layer for each species map
    sppMap_layer <- lapply(reactiveVals$sppSelectCache(), function(x) x[[band_index]])
    
    # Update the map
    myMapProxy %>%
      clearImages() %>%
      clearControls() %>%
      clearGroup("Species Data") %>%  # Clear the previous band layer
      .add_species_layers(., sppMap_layer, reactiveVals$displayCache, band = band_index)  # Add the new selected band layer (reused if already shown)

    # Changing band triggers the legend observer in server.R
    reactiveVals$band(as.character(band_index))
  })
  
  observe({
    req(reactiveVals$sppSelectCache())
    
    spp_names <- names(reactiveVals$sppSelectCache())
    selected <- reactiveVals$sppSelectCache()[spp_names %in% names(input) & 
                                                purrr::map_lgl(spp_names, ~ input[[.x]] %||% FALSE)]
    # Enabled only when at least one model is checked
    .toggle_download("dwdNMoutput", length(selected) > 0)
  })
  
  ###########################################################
  ###########################################################
  # Download
  ###########################################################
  ###########################################################
  output$dwdNMoutput <- downloadHandler(
    filename = function() { "BAM_NM_output.zip" },
    content = function(file) {
      
      # Get selected species (checkboxes checked)
      spp_names <- names(reactiveVals$sppSelectCache())
      selected <- reactiveVals$sppSelectCache()[spp_names %in% names(input) &
                                                  purrr::map_lgl(spp_names, ~ input[[.x]] %||% FALSE)]
      
      # The button is disabled without a checked model; never build an empty zip
      if (length(selected) == 0) return(invisible(NULL))

      # ---- Proceed with download ----
      # Write to a folder of its own and zip from there with full paths (no setwd():
      # it changed the app's working directory for the rest of the session)
      out_dir <- tempfile("bam_nm_")
      dir.create(out_dir)
      on.exit(unlink(out_dir, recursive = TRUE), add = TRUE)

      tiff_files <- character()
      for (species_code in names(selected)) {
        tiff_name <- paste0(species_code, ".tif")
        writeRaster(selected[[species_code]], file.path(out_dir, tiff_name), overwrite = TRUE)
        tiff_files <- c(tiff_files, tiff_name)
      }

      # Zip straight into the file Shiny sends to the browser
      zip::zip(zipfile = file, files = tiff_files, root = out_dir)
    },
    contentType = "application/zip"
  )
}

# Enable or disable a downloadButton(). It is a link (<a>), so on top of shinyjs's
# "disabled" attribute it gets the "disabled" class, which the CSS in dwdUI() makes unclickable
.toggle_download <- function(id, enabled) {
  shinyjs::toggleState(id, condition = enabled)
  shinyjs::toggleClass(id, "disabled", condition = !enabled)
}

######################## #
### Study area helpers ####
######################## #

# Read the files of a fileInput() as one polygon in EPSG:3978 (the CRS of the model rasters).
# Accepts a GeoPackage, GeoJSON, KML, a zipped shapefile, or the files of a shapefile.
.read_studyarea <- function(files) {
  # fileInput() renames uploads (0.shp, 1.dbf, ...): restore the names so the
  # parts of a shapefile are found next to each other
  dir <- tempfile("studyarea_")
  dir.create(dir)
  file.copy(files$datapath, file.path(dir, files$name))

  for (z in files$name[tolower(tools::file_ext(files$name)) == "zip"]) {
    utils::unzip(file.path(dir, z), exdir = dir)
  }

  candidates <- list.files(dir, pattern = "\\.(shp|gpkg|geojson|json|kml)$",
                           recursive = TRUE, full.names = TRUE, ignore.case = TRUE)
  if (length(candidates) == 0) {
    stop("No spatial file found. Upload a .gpkg, .geojson, .kml, a zipped shapefile, ",
         "or all the files of a shapefile (.shp, .shx, .dbf, .prj) selected together.")
  }
  if (length(candidates) > 1) {
    stop("Several spatial files were uploaded (", paste(basename(candidates), collapse = ", "),
         "). Upload a single study area.")
  }

  if (tolower(tools::file_ext(candidates)) == "shp") {
    stem <- tools::file_path_sans_ext(candidates)
    missing_parts <- c("shx", "dbf", "prj")[!file.exists(paste0(stem, ".", c("shx", "dbf", "prj"))) &
                                            !file.exists(paste0(stem, ".", toupper(c("shx", "dbf", "prj"))))]
    if (length(missing_parts) > 0) {
      stop("The shapefile is incomplete: missing .", paste(missing_parts, collapse = ", ."),
           ". Select all its files together, or upload them as a .zip.")
    }
  }

  v <- terra::vect(candidates)

  if (nrow(v) == 0 || terra::geomtype(v) != "polygons") {
    stop("The study area must contain polygons.")
  }
  if (terra::crs(v) == "") {
    stop("The study area has no coordinate reference system.")
  }

  v <- terra::project(v, "EPSG:3978")
  terra::aggregate(terra::makeValid(v))
}

# BCR subunits (not the Canada / Alaska / Lower48 mosaics) that the study area overlaps
.studyarea_bcr <- function(aoi, version) {
  bcr_map <- if (version == "v5") bcrv5.map else bcrv4.map
  bcr_map <- bcr_map[!bcr_map$bcr %in% c("Canada", "Alaska", "Lower48"), ]
  hits <- terra::relate(bcr_map, terra::project(aoi, terra::crs(bcr_map)), relation = "intersects")
  unique(bcr_map$bcr[apply(hits, 1, any)])
}

# Crop and mask a raster to a polygon (returned unchanged when ext is NULL)
.crop_to_extent <- function(r, ext) {
  if (is.null(ext)) return(r)
  if (!terra::same.crs(r, ext)) ext <- terra::project(ext, terra::crs(r))
  terra::mask(terra::crop(r, ext), ext)
}
