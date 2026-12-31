#' create_aus UI Function
#'
#' @description A shiny Module.
#'
#' @param id,input,output,session Internal parameters for {shiny}.
#'
#' @noRd 
#'
#' @importFrom shiny NS tagList 
mod_create_pt_aus_ui <- function(id) {
  ns <- NS(id)
  
  shiny::tagList(
    htmltools::h2("4. Create Point Assessment Units"),
    shiny::fluidRow(
      shiny::column(
        width = 4,
        htmltools::strong("Purpose"),
        htmltools::p(
          "This optional step creates point assessment units (AUs) for
          monitoring locations left without an AU ID after Tab 3. If you do not need
          or want to create point AUS, select Skip to continue to Tab 5 with 
          your current ML to AU crosswalk."
        ),
        
        shiny::actionButton(
          inputId = ns("skip")
          , label =  "Skip Tab 4"
          , style = "color: #fff; background-color: #337ab7; border-color: #2e6da4"
        ),
        
        htmltools::br(), 
        htmltools::br(),
        
        htmltools::strong("Instructions"),
        htmltools::p("First, specify a desired prefix to apply to all newly created
        point AUs (Step 4a). Leave the prefix blank to use the monitoring location ID.
        Then, click the button in Step 4b to create new point AUs. Once the process 
        is completed, the user should review the editable summary table and 
        interactive map (see right). Edit relationships as necessary and save 
        using the 'Apply Decisions' button (Step 4c). Lastly, you can optionally 
        download progress made, including new AU geospatial layers, using the 
        'Download Session Data' button in the footer."),
        
        shiny::textInput(ns("auid_prefix"), "(a) AU ID prefix", value = ""),
        
        htmltools::strong("(b) Create Point AUs"),
        
        htmltools::br(), 
        
        shiny::actionButton(
          inputId = ns("create_aus")
          , label =  "Create AUs"
          , style = "color: #fff; background-color: #337ab7; border-color: #2e6da4"
        ),
        
        htmltools::br(), 
        htmltools::br(),
        
        htmltools::strong("(c) Apply Decisions"),
        
        htmltools::br(),
        
        shiny::actionButton(
          inputId = ns("apply_decisions")
          , label =  "Apply Decisions"
          , style = "color: #fff; background-color: #337ab7; border-color: #2e6da4"
        )
      ),
      shiny::column(
        width = 8,
        
        htmltools::h3("Process Summary"),
        htmltools::p("Below is a summary of the create new point AUs process
                     (blank until creation step is completed)."),
        shiny::textOutput(ns("create_summary")),
        
        htmltools::br(),
        
        htmltools::h3("Point AU Map"),
        htmltools::p("Map of sites with newly created point AUs. Click on the 
                     site pin to view the SiteID."),
        leaflet::leafletOutput(ns("au_map")),
        
        htmltools::br(),
        
        htmltools::h3("Point AU Review Table"),
        htmltools::p("Summary of newly created point AUs. Edit AU IDs as necessary."),
        rhandsontable::rHandsontableOutput(ns("au_review"))
      )
    )
  )
}
    
#' create_aus Server Functions
#'
#' @noRd 
mod_create_pt_aus_server <- function(id, tadat, on_skip = NULL) {
  shiny::moduleServer(id, function(input, output, session) {
    
    site_key <- "TADA.MonitoringLocationIdentifier"
    
    rv <- shiny::reactiveValues(proposal = NULL, summary = "")
    
    # Output summary text ####
    # gets updated later
    output$create_summary <- shiny::renderText(rv$summary)
    
    # Create Point AUs ####
    
    shiny::observeEvent(input$create_aus, {
      
      shiny::withProgress({ 
        # define number of increments
        n_inc <- 4
        
        # log to command line
        message("Begin to create point AUs...")
    
      df_AUMLRef <- shiny::req(tadat$df_AUMLRef)
      df_retained <- shiny::req(tadat$df_retained)
      rv$proposal <- NULL
      
      # increment progress bar, and update the detail text
      shiny::incProgress(amount = 1 / n_inc, detail = "Defining eligible sites...")
      Sys.sleep(0.25)
      
      # Use the current Tab 3 crosswalk to determine eligibility. A site
      # with any nonblank AU assignment is already assigned.
      eligible_sites <- df_AUMLRef |>
        dplyr::mutate(AU = dplyr::na_if(trimws(
          ATTAINS.AssessmentUnitIdentifier), "")) |>
        dplyr::group_by(TADA.MonitoringLocationIdentifier) |>
        dplyr::filter(all(is.na(AU))) |>
        dplyr::ungroup() |>
        dplyr::distinct(TADA.MonitoringLocationIdentifier)
      
      if (nrow(eligible_sites) == 0L) {
        rv$summary <- "No monitoring locations were left without an AU ID."
        return()
      }
      
      # Keep the sample rows for these sites so EPATADA has the datum,
      # coordinates, and sample information used in the map.
      point_input <- df_retained |>
        dplyr::ungroup() |>
        dplyr::semi_join(eligible_sites, by = site_key) |>
        dplyr::filter(
          dplyr::between(TADA.LongitudeMeasure, -180, 180),
          dplyr::between(TADA.LatitudeMeasure, -90, 90),
          !is.na(dplyr::na_if(
            trimws(HorizontalCoordinateReferenceSystemDatumName), ""))) |>
        dplyr::mutate(ATTAINS.AssessmentUnitIdentifier = NA_character_)
      
      if (nrow(point_input) == 0L) {
        rv$summary <- "No eligible locations had usable coordinates and a datum."
        return()
      }
      
      # specify user-supplied prefix
      prefix <- trimws(input$auid_prefix)
      if (!nzchar(prefix)) {
        prefix <- NULL
      }
      
      # increment progress bar, and update the detail text
      shiny::incProgress(amount = 1 / n_inc, detail = "Creating point AUs...")
      Sys.sleep(0.25)
      
      # create point AUs
      point_aus <- EPATADA::TADA_CreatePointAUs(point_input
                                                , auid_prefix = prefix
                                                , create_geo = TRUE
                                                , download_geo = FALSE
                                                , tada_df = TRUE)
      
      # increment progress bar, and update the detail text
      shiny::incProgress(amount = 1 / n_inc, detail = "AUs Created...")
      Sys.sleep(0.25)
      
      # Use EPATADA's crosswalk for the review table. Keep one row per
      # monitoring location while the map uses the full tada_df result.
      review <- point_aus$crosswalk |>
        dplyr::transmute(
          `Monitoring location` = ATTAINS.MonitoringLocationIdentifier,
          `Proposed AU ID` = ATTAINS.AssessmentUnitIdentifier,
          `Water type` = ATTAINS.WaterType) |>
        dplyr::distinct(`Monitoring location`, .keep_all = TRUE)
      
      # Carry forward existing Tab 3 notes. Combine distinct notes if a site
      # has more than one crosswalk row.
      site_notes <- df_AUMLRef |>
        dplyr::select(TADA.MonitoringLocationIdentifier, AU_Review_Notes) |>
        dplyr::filter(!is.na(AU_Review_Notes), nzchar(trimws(AU_Review_Notes))) |>
        dplyr::distinct() |>
        dplyr::group_by(TADA.MonitoringLocationIdentifier) |>
        dplyr::summarise(
          AU_Review_Notes = paste(AU_Review_Notes, collapse = "\n"),
          .groups = "drop")
      
      review <- review |>
        dplyr::left_join(site_notes,
          by = c("Monitoring location" = "TADA.MonitoringLocationIdentifier")) |>
        dplyr::mutate(AU_Review_Notes = dplyr::coalesce(AU_Review_Notes,
            "Created as new point AU."))
      
      # Save one coordinate pair per site for table-to-map selection.
      locations <- point_input |>
        dplyr::select(dplyr::all_of(site_key), TADA.LongitudeMeasure,
          TADA.LatitudeMeasure) |>
        dplyr::distinct(TADA.MonitoringLocationIdentifier, .keep_all = TRUE)
      
      # increment progress bar, and update the detail text
      shiny::incProgress(amount = 1 / n_inc, detail = "Generating AU map and table...")
      Sys.sleep(0.25)
      
      # EPATADA's geometry uses the proposed AU ID as its key. Attach the
      # site ID now so the geometry can still be matched after an AU ID edit.
      geometry <- point_aus$geometry |>
        dplyr::left_join(review |>
            dplyr::transmute(
              TADA.MonitoringLocationIdentifier = `Monitoring location`,
              ATTAINS.AssessmentUnitIdentifier = `Proposed AU ID`),
          by = "ATTAINS.AssessmentUnitIdentifier")
      
      rv$proposal <- list(
        review = review, # review table
        locations = locations, # point locations
        geometry = geometry, # geometry
        # create map
        map = EPATADA::TADA_ViewNewAUs(point_aus$tada_df))
      
      rv$summary <- sprintf(
        "Proposed point AUs for %d of %d eligible monitoring locations.",
        nrow(review), nrow(eligible_sites))
      }) # with progress
    })
    
    # Point AU Map ####
    
    output$au_map <- leaflet::renderLeaflet({
      proposal <- shiny::req(rv$proposal)
      proposal$map
    })
    
    # Review Table ####
    output$au_review <- rhandsontable::renderRHandsontable({
      proposal <- shiny::req(rv$proposal)
      
      rhandsontable::rhandsontable(
        proposal$review,
        rowHeaders = FALSE,
        readOnly = TRUE,
        contextMenu = FALSE,
        selectCallback = TRUE,
        columnSorting = FALSE) |>
        rhandsontable::hot_col(c("Proposed AU ID", "AU_Review_Notes"),
          readOnly = FALSE)
    })
    
    # observe event that handles clicking on the table to change map location
    shiny::observeEvent(input$au_review_select, {
      proposal <- shiny::req(rv$proposal)
      row <- input$au_review_select$select$r
      shiny::req(length(row) == 1L, row >= 1L, row <= nrow(proposal$review))
      
      site_id <- proposal$review[["Monitoring location"]][[row]]
      location <- proposal$locations |>
        dplyr::filter(.data[[site_key]] == site_id)
      
      leaflet::leafletProxy("au_map", session = session) |>
        leaflet::setView(
          lng = location$TADA.LongitudeMeasure,
          lat = location$TADA.LatitudeMeasure,
          zoom = 15
        )
    })
    
    # Apply Decisions ####
    
    shiny::observeEvent(input$apply_decisions, {
      proposal <- shiny::req(rv$proposal)
      
      # Read the table as reviewed, including any edits.
      review <- rhandsontable::hot_to_r(shiny::req(input$au_review))
      
      # Build one update row per site. Use the same AU fields for the
      # crosswalk and for every matching sample row in both data frames.
      assignments <- review |>
        dplyr::transmute(
          TADA.MonitoringLocationIdentifier = `Monitoring location`,
          ATTAINS.MonitoringLocationIdentifier = `Monitoring location`,
          ATTAINS.AssessmentUnitIdentifier = trimws(`Proposed AU ID`),
          ATTAINS.WaterType = `Water type`,
          TADA.AURefSource = "TADA_CreatePointAUs"
        )
      
      if (anyNA(dplyr::na_if(assignments$ATTAINS.AssessmentUnitIdentifier, ""))) {
        shiny::showNotification(
          "Enter an AU ID for each proposed point AU.",
          type = "warning"
        )
        return()
      }
      
      # Add the duplicate-ID check here.
      if (anyDuplicated(assignments$ATTAINS.AssessmentUnitIdentifier)) {
        shiny::showNotification(
          "Use a different AU ID for each proposed point AU.",
          type = "warning"
        )
        return()
      }
      
      # Add any missing AU columns using a zero-row version of assignments.
      # rows_update() updates matching sites in place and preserves all
      # other rows and columns, including the site-review removal fields.
      updated <- list()
      for (data_name in c("df_AUMLRef", "df_retained", "df_working")) {
        updated[[data_name]] <- dplyr::bind_rows(
          tadat[[data_name]],
          assignments[0, ]
        ) |>
          dplyr::rows_update(assignments, by = site_key)
      }
      
      # Save the notes from the reviewed table to the crosswalk.
      review_notes <- review |>
        dplyr::transmute(
          TADA.MonitoringLocationIdentifier = `Monitoring location`,
          AU_Review_Notes = dplyr::coalesce(AU_Review_Notes, ""))
      
      updated$df_AUMLRef <- dplyr::rows_update(updated$df_AUMLRef, review_notes,
        by = site_key)
      
      # Put the final AU IDs on the saved geometry. The displayed map stays
      # as it was when the user clicked Create AUs.
      point_geometry <- proposal$geometry |>
        dplyr::select(-ATTAINS.AssessmentUnitIdentifier) |>
        dplyr::inner_join(
          assignments |>
            dplyr::select(
              dplyr::all_of(site_key),
              ATTAINS.AssessmentUnitIdentifier
            ),
          by = site_key
        )
      
      # Save all files to tadat
      
      tadat$df_AUMLRef <- updated$df_AUMLRef
      tadat$df_retained <- updated$df_retained
      tadat$df_working <- updated$df_working
      tadat$point_au_geometry <- point_geometry
      
      shiny::showNotification("Point AU decisions applied.", type = "message")
    })
    
    # Skip to Tab 5 ####
    shiny::observeEvent(input$skip, {
      if (is.function(on_skip)) {
        on_skip()
      }
    })
  })
}