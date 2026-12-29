#' site_review UI Function
#'
#' @noRd

mod_site_review_ui <- function(id) {
  ns <- shiny::NS(id)
  
  shiny::tagList(
    htmltools::h2("2. Flag and Review Sites"),
    
    shiny::fluidRow(
      shiny::column(
        width = 3,
        
        htmltools::strong("Purpose"),
        
        htmltools::p(
          "Review monitoring locations identified by TADA as having potential
           coordinate issues or nearby sites."
        ),
        
        htmltools::strong("Instructions"),
        
        htmltools::p(
          "Specify the distance (in meters) wherein sites would be flagged as nearby (Step 2a).
          Then, run the site review process (Step 2b). If coordinate 
          issues or nearby sites are flagged, maps and a review table will appear. 
          Otherwise, pass notifications will appear. If necessary, review the maps 
          and update TADA.MonitoringLocationIdentifier, TADA.Remove
          , and/or TADA.RemovalReason in the editable Site Review Table. Lastly, 
          click the 'Apply Site Decisions' button (Step 2c) to save changes to working dataset."
        ),
        
        shiny::numericInput(ns("user_dist_buffer")
                            , "(a) User-Defined Distance Buffer"
                            , value = 100, min = 1),
        
        htmltools::strong("(b) Site Review"),
        
        htmltools::br(),
        
        shiny::actionButton(inputId = ns("run_site_review")
                            , label = "Run Site Review"
                            , style = "color: #fff; background-color: #337ab7; border-color: #2e6da4"),
        
        htmltools::br(),
        htmltools::br(),
        
        htmltools::strong("(c) Apply Decisions"),
        
        htmltools::br(),
        htmltools::br(),
        
        shiny::actionButton(inputId = ns("apply_decisions")
                            , label = "Apply Site Decisions"
                            , style = "color: #fff; background-color: #337ab7; border-color: #2e6da4")
      ),
      
      shiny::column(
        width = 9,
        
        htmltools::h3("Coordinate Review"),

        htmltools::p("The sites on this map were flagged (see legend) and
                     should be reviewed."),

        shiny::verbatimTextOutput(ns("coordinate_summary")),

        shiny::uiOutput(ns("flagged_map")),

        htmltools::hr(),

        htmltools::h3("Nearby Site Review"),

        htmltools::p("The sites on this map were flagged as nearby one another and
                     should be reviewed."),

        shiny::verbatimTextOutput(ns("nearby_summary")),

        shiny::uiOutput(ns("nearby_map")),
        
        htmltools::hr(),
        
        htmltools::h3("Site Review Table"),
        htmltools::p("The following sites are those that were flagged by one of 
        the two TADA functions. Please update the TADA.MonitoringLocationIdentifier,
        TADA.Remove (checkbox), and TADA.RemovalReason fields as necessary.
        Click 'Apply Site Decisions' to save your edits. Optionally, you can use
        the 'Download Session Data' below the tabs to export changes."),
        
        # DT::dataTableOutput(ns("review_table"))
        rhandsontable::rHandsontableOutput(ns("review_table")),
        htmltools::br(),
        htmltools::br()
      )
    )
  )
}


#' site_review Server Function
#'
#' @noRd

mod_site_review_server <- function(id, tadat) {
  shiny::moduleServer(id, function(input, output, session) {
    
    rv <- shiny::reactiveValues(
      original_data = NULL,
      working_data = NULL,
      selected_site = NULL)
    
    
    # Run TADA functions ####
    
    observeEvent(input$run_site_review, {
      req(tadat$df_working)
      
      val_user_dist_buffer <- as.numeric(input$user_dist_buffer)
      
      print(val_user_dist_buffer)
      
      rv$original_data <- tadat$df_working |>
        EPATADA::TADA_FlagCoordinates() |>
        EPATADA::TADA_FindNearbySites(catchment = FALSE
                                      , dist_buffer = val_user_dist_buffer) |> 
        dplyr::mutate(TADA.Remove = FALSE
               , TADA.RemovalReason = NA_character_)
      
      rv$working_data <- rv$original_data |>
        dplyr::select(
          TADA.MonitoringLocationIdentifier,
          MonitoringLocationIdentifier,
          LatitudeMeasure,
          LongitudeMeasure,
          OrganizationIdentifier,
          TADA.SuspectCoordinates.Flag,
          TADA.NearbySiteGroup,
          TADA.NearbySites.Flag,
          TADA.Remove,
          TADA.RemovalReason
        ) |>
        dplyr::distinct(MonitoringLocationIdentifier,.keep_all = TRUE) |> 
        dplyr::filter(TADA.SuspectCoordinates.Flag != "Pass"
                      | TADA.NearbySites.Flag != "No nearby sites detected using input buffer distance.")

      
      shiny::showNotification("Site review complete.", type = "message")
      
    })
    
    
    # Coordinate review summary ####
    
    output$coordinate_summary <- shiny::renderText({
      req(rv$original_data)
      
      site_status <- rv$original_data |>
        dplyr::group_by(MonitoringLocationIdentifier) |>
        dplyr::summarise(
          passed = all(dplyr::coalesce(TADA.SuspectCoordinates.Flag == "Pass", FALSE)),
          .groups = "drop"
        )
      
      paste(
        paste("Total monitoring locations:", nrow(site_status)),
        paste("Passed coordinate check:", sum(site_status$passed)),
        paste("Flagged for coordinate review:", sum(!site_status$passed)),
        sep = "\n"
      )
    })
    
    
    # Nearby site summary ####
    
    output$nearby_summary <- shiny::renderText({
      req(rv$original_data)
      
      sites <- rv$original_data
      
      grouped_sites <- sites |>
        dplyr::filter(
          !is.na(TADA.NearbySiteGroup),
          TADA.NearbySites.Flag !=
            "No nearby sites detected using input buffer distance."
        )
      
      n_total <- dplyr::n_distinct(sites$MonitoringLocationIdentifier)
      n_grouped <- dplyr::n_distinct(grouped_sites$MonitoringLocationIdentifier)
      n_groups <- dplyr::n_distinct(grouped_sites$TADA.NearbySiteGroup)
      n_independent <- n_total - n_grouped
      
      paste(
        paste("Total monitoring locations:", n_total),
        paste("Grouped locations:", n_grouped, "across", n_groups, "nearby-site groups"),
        paste("Independent locations:", n_independent),
        sep = "\n"
      )
    })
    
    
    # Coordinate map ####
    output$flagged_map <- shiny::renderUI({
      shiny::req(rv$original_data)
      
      flagged_sites <- rv$original_data |>
        dplyr::filter(TADA.SuspectCoordinates.Flag != "Pass")
      
      if (nrow(flagged_sites) == 0L) {
        return(htmltools::h4("No coordinate issues detected."))
      }
      
      coordinate_map <- EPATADA::TADA_FlaggedSitesMap(flagged_sites)
      selected_site_id <- rv$selected_site
      
      if (is.null(selected_site_id)) {
        return(coordinate_map)
      }
      
      selected <- flagged_sites |>
        dplyr::filter(
          MonitoringLocationIdentifier == selected_site_id,
          is.finite(TADA.LongitudeMeasure),
          is.finite(TADA.LatitudeMeasure)
        ) |>
        dplyr::slice_head(n = 1)
      
      if (nrow(selected) == 0L) {
        return(coordinate_map)
      }
      
      coordinate_map |>
        leaflet::setView(
          lng = selected$TADA.LongitudeMeasure,
          lat = selected$TADA.LatitudeMeasure,
          zoom = 15
        ) |>
        leaflet::addCircleMarkers(
          lng = selected$TADA.LongitudeMeasure,
          lat = selected$TADA.LatitudeMeasure,
          radius = 18,
          color = "#005FCC",
          weight = 3,
          fill = FALSE,
          options = leaflet::pathOptions(interactive = FALSE)
        )
    })
    
    # Nearby site map ####
    output$nearby_map <- shiny::renderUI({
      shiny::req(rv$original_data)
      
      nearby_sites <- rv$original_data |>
        dplyr::filter(!is.na(TADA.NearbySiteGroup))
      
      if (nrow(nearby_sites) == 0L) {
        return(htmltools::h4("No nearby sites detected."))
      }
      
      nearby_map <- EPATADA::TADA_NearbySitesMap(nearby_sites)
      selected_site_id <- rv$selected_site
      
      if (is.null(selected_site_id)) {
        return(nearby_map)
      }
      
      selected <- nearby_sites |>
        dplyr::filter(MonitoringLocationIdentifier == selected_site_id) |>
        dplyr::transmute(
          lng = as.numeric(LongitudeMeasure),
          lat = as.numeric(LatitudeMeasure)
        ) |>
        dplyr::filter(is.finite(lng), is.finite(lat)) |>
        dplyr::slice_head(n = 1)
      
      if (nrow(selected) == 0L) {
        return(nearby_map)
      }
      
      nearby_map |>
        leaflet::setView(lng = selected$lng, lat = selected$lat, zoom = 15) |>
        leaflet::addCircleMarkers(
          lng = selected$lng,
          lat = selected$lat,
          radius = 26,
          color = "#005FCC",
          weight = 3,
          fill = FALSE,
          options = leaflet::pathOptions(interactive = FALSE)
        )
    })
    
    # Review table ####
    output$review_table <- rhandsontable::renderRHandsontable({
      shiny::req(rv$working_data)
      
      rhandsontable::rhandsontable(
        rv$working_data,
        rowHeaders = FALSE,
        readOnly = TRUE,
        contextMenu = FALSE,
        selectCallback = TRUE # exposes the selected row through input$review_table_select
      ) |>
        rhandsontable::hot_col(
          c("TADA.MonitoringLocationIdentifier", "TADA.RemovalReason"),
          readOnly = FALSE
        ) |>
        rhandsontable::hot_col(
          "TADA.Remove",
          type = "checkbox",
          readOnly = FALSE
        )
    })
    
    # Store the original site ID when a table row is selected
    shiny::observeEvent(input$review_table_select, {
      review_data <- rv$working_data
      shiny::req(review_data)
      
      row_index <- input$review_table_select$select$r
      shiny::req(
        length(row_index) == 1L,
        row_index >= 1L,
        row_index <= nrow(review_data)
      )
      
      rv$selected_site <- review_data$MonitoringLocationIdentifier[[row_index]]
    })
    
    # Apply decisions ####
    
    observeEvent(input$apply_decisions, {
      req(rv$original_data, rv$working_data)
      
      decisions <- rv$working_data
      if (nrow(decisions) > 0L && !is.null(input$review_table)) {
        decisions <- rhandsontable::hot_to_r(input$review_table)
      }
      
      site_updates <- decisions |>
        dplyr::select(
          MonitoringLocationIdentifier,
          TADA.MonitoringLocationIdentifier,
          TADA.Remove,
          TADA.RemovalReason
        )
      
      full_data <- rv$original_data |>
        dplyr::rows_update(site_updates, by = "MonitoringLocationIdentifier")
      
      rv$working_data <- decisions
      rv$original_data <- full_data
      tadat$df_working <- full_data
      tadat$df_retained <- full_data |>
        dplyr::filter(!TADA.Remove)
      
      shiny::showNotification("Site review decisions applied.", type = "message")
    })
    
  })
  
}
