#' join_aus UI Function
#'
#' @description A shiny Module.
#'
#' @param id,input,output,session Internal parameters for {shiny}.
#'
#' @noRd
#'
#' @importFrom shiny NS tagList

mod_join_aus_ui <- function(id) {
  # set module session id
  ns <- shiny::NS(id)

  # start taglist
  shiny::tagList(
    # header
    htmltools::h2("3. Join Monitoring Locations to AUs"),

    # start fluidrow
    shiny::fluidRow(
      # use shinyjs
      shinyjs::useShinyjs(),

      # left column prompts
      shiny::column(
        width = 4,
        htmltools::strong("Purpose"),
        htmltools::p(
          "This tab joins monitoring locations (MLs) to assessment
        units (AUs) via ATTAINS. Optionally, the user can provide a crosswalk table.
          Data can be reviewed via an editable table and an interactive map."
        ),
        htmltools::strong("Instructions"),
        htmltools::p(
          "Optionally begin by uploading a ML to AU crosswalk table (Step 3a).
          Select one or more organizations (from ATTAINS) to match MLs to AUs 
          (Step 3b). Note, there is an option to select ALL organizations from ATTAINS.
          Click on the button below to join MLs to AUs (Step 3c). 
          Once the process is completed, the user should review the editable 
          summary tables and interactive map (see right). Edit relationships as necessary
          and save using the 'Apply Decisions' button (Step 3d)."
        ),
        htmltools::strong("(a) Optional: Upload ML to AU Crosswalk"),
        htmltools::p("This is an optional step. If uploaded, required fields 
        within the file include: MonitoringLocationIdentifier, AssessmentUnitIdentifier
                     , and WaterType."),
        
        htmltools::p(paste0("Maximum upload size: "
                            , round(getOption("shiny.maxRequestSize") / 1024^2)
                            ," MB.")),
        
        shiny::fileInput(
          inputId = ns("input_file"),
          label = "Choose ML to AU Crosswalk Table",
          accept = c(".csv", ".tsv", ".txt", ".xlsx", ".xls"),
          width = "100%"),
        
        
        htmltools::strong("(b) Select Organizations"),
        
        htmltools::br(),
        
        shiny::selectizeInput(
          inputId = ns("org_selector"),
          label = "Choose ATTAINS organizations",
          choices = NULL,
          multiple = TRUE,
          width = "90%",
          options = list(placeholder = "Choose one or more organizations")
        ),
        
        htmltools::br(),
        htmltools::br(),
        
        htmltools::strong("(c) Join MLs to AUs"),
        
        htmltools::br(),
        
        shiny::actionButton(
          inputId = ns("join_calc"),
          label = "Join AUs",
          style = "color: #fff; background-color: #337ab7; border-color: #2e6da4"
        ),
        
        htmltools::br(),
        htmltools::br(),
        
        htmltools::strong("(d) Apply Decisions"),
        
        htmltools::br(),
        
        shiny::actionButton(inputId = ns("apply_decisions")
                            , label = "Apply Decisions"
                            , style = "color: #fff; background-color: #337ab7; border-color: #2e6da4")
      ), # END ~ column

      # right column map and table
      shiny::column(
        width = 8,
        htmltools::h3("Join summary"),
        htmltools::p(
          "Below is a numerical summary of the join process
                     (blank until join is completed)."
        ),
        shiny::verbatimTextOutput(
          outputId = ns("join_summary"),
          placeholder = TRUE
        ),
        htmltools::h3("Site Map"),
        htmltools::p(
          "Map of sites in join organized by join results.
                     Click on the site pin to view the SiteID."
        ),
        htmltools::br(),
        shiny::uiOutput(outputId = ns("join_map"), width = "90%"),
        
        htmltools::hr(),
        
        htmltools::h3("ML to AU Review Table"),
        htmltools::p(
          "Summary of ML to AU join. Edit AU IDs as necessary."
        ),
        
        htmltools::br(),
        
        rhandsontable::rHandsontableOutput(ns("MLtoAU_Join_Table"))
      ) # END ~ column
    ) # END ~ shiny::fluidRow
  ) # END ~ tagList
} # END ~ function

#' join_aus Server Functions
#'
#' @noRd
mod_join_aus_server <- function(id, tadat) {
  shiny::moduleServer(id, function(input, output, session) {
    # get module session id
    ns <- session$ns
    
    # 1. Read input file ####
    read_input_file <- function(file_path) {
      
      file_ext <- tolower(tools::file_ext(file_path))
      
      if (file_ext == "csv") {
        df <- readr::read_csv(file_path, show_col_types = FALSE)
        
      } else if (file_ext %in% c("tsv", "txt")) {
        df <- readr::read_tsv(file_path, show_col_types = FALSE)
        
      } else if (file_ext %in% c("xlsx", "xls")) {
        df <- readxl::read_excel(file_path, guess_max = 100000)
        
      } else {
        stop("Unsupported file type.")
      }
      
      as.data.frame(df)
    } # END ~ read_input_file <- function(file_path)
    
    required_cols <- c(
      "MonitoringLocationIdentifier",
      "AssessmentUnitIdentifier",
      "WaterType"
    )
    
    ## Read in data ####
    shiny::observeEvent(input$input_file, {
      upload <- input$input_file
      tadat$df_xwalk_input <- NULL
      
      df <- read_input_file(upload$datapath)
      missing_cols <- setdiff(required_cols, names(df))
      
      if (length(missing_cols) > 0) {
        shiny::showNotification(
          paste("Missing required columns:", paste(missing_cols, collapse = ", ")),
          type = "error",
          duration = NULL
        )
        return(invisible(NULL))
      }
      
      tadat$df_xwalk_input <- df
      
      summary <- sprintf(
        "Loaded %s (%s rows, %s columns).",
        upload$name, nrow(df), ncol(df)
      )
      
      message(summary)
      shiny::showNotification(summary, type = "message", duration = 5)
    }, ignoreNULL = TRUE)

    # 2. Select ATTAINS Organizations ####
    shiny::observe({
      shiny::req(tadat$df_ATTAINS_orgs)
      
      org_choices <- tadat$df_ATTAINS_orgs |>
        dplyr::distinct(name, code) |>
        dplyr::arrange(name) |>
        tibble::deframe()
      
      shiny::updateSelectizeInput(
        session,
        inputId = "org_selector",
        choices = c("All organizations" = "all", org_choices),
        server = TRUE
      )
    })
    
    # 3. Join AU Button ####
    # create reactive values
    join_review_data <- shiny::reactiveVal(NULL)
    selected_site <- shiny::reactiveVal(NULL)
    
    shiny::observeEvent(input$join_calc, {
      # define organization and get code
      selected_orgs <- shiny::req(input$org_selector)
      
      myOrg <- if ("all" %in% selected_orgs) {
        "all"
      } else {
        selected_orgs
      }
      
      shiny::withProgress({
        # define number of increments
        n_inc <- 4

        # log to command line
        message("Begin joining monitoring locations to AUs...")
        message(paste0("Current system time: ", Sys.time()))
        
        # define data
        df_ml_data <- tadat$df_retained
        
        # qc check for empty data
        shiny::req(NROW(df_ml_data) > 0L)
        
        # qc ensure input format matches TADA expectations
        # otherwise coerce; use new internal TADA function for conversion
        df_ml_data <- df_ml_data |>
          EPATADA::TADA_CorrectColType()
        
        ## a. Create ML/AU crosswalk ####
        # log to command line
        message("Create ML/AU crosswalk...")
        
        # increment progress bar, and update the detail text
        shiny::incProgress(amount = 1 / n_inc, detail = "Joining MLs to AUs...")
        Sys.sleep(0.25)
        
        # Run TADA_CreateAUMLCrosswalk
        AUMLRef_list <- EPATADA::TADA_CreateAUMLCrosswalk(
          df_ml_data,
          au_ref = tadat$df_xwalk_input,
          org_id = myOrg,
          batch_upload = FALSE)
        
        # Pull out crosswalk
        df_AUMLRef <- AUMLRef_list$ATTAINS_crosswalk
        
        # increment progress bar, and update the detail text
        shiny::incProgress(amount = 1 / n_inc, detail = "Join completed.")
        Sys.sleep(0.25)

        # b. QC Checks ####

        # log to command line
        message("Run QC checks...")

        # add extra fields to ML to AU ref
        df_AUMLRef_v2 <- df_AUMLRef |>
          dplyr::mutate(
            Needs_Review = dplyr::case_when(
              (TADA.AURefSource == "TADA_CreateATTAINSAUMLCrosswalk" |
                TADA.AURefSource == "User-supplied Ref") ~ "Yes",
              TRUE ~ "No"
            )
          )

        # check all sites are there
        df_ml_data_miss_sites <- df_ml_data |>
          dplyr::filter(
            !(TADA.MonitoringLocationIdentifier %in%
              df_AUMLRef$TADA.MonitoringLocationIdentifier)
          ) |>
          dplyr::select(TADA.MonitoringLocationIdentifier) |>
          dplyr::distinct() |>
          dplyr::mutate(
            ATTAINS.AssessmentUnitIdentifier = NA_character_,
            ATTAINS.WaterType = NA_character_,
            TADA.AURefSource = "No AU source found",
            ATTAINS.OrganizationIdentifier = NA_character_,
            OrganizationIdentifier = NA_character_,
            Needs_Review = "Yes"
          )

        df_AUMLRef_v3 <- dplyr::bind_rows(df_AUMLRef_v2, df_ml_data_miss_sites)

        # increment progress bar, and update the detail text
        shiny::incProgress(
          amount = 1 / n_inc,
          detail = "Completed QC checks..."
        )
        Sys.sleep(0.25)

        # c. Display Summary ####
        # log to command line
        message("Summary information...")

        # render summary
        output$join_summary <- shiny::renderText({
          # if file was selected
          if (is.null(df_AUMLRef_v3)) {
            # print
            "Results have not been joined."
          } else {
            #
            # count regional crosswalk matched sites
            num_cross_match <- dplyr::n_distinct(
              df_AUMLRef_v3$TADA.MonitoringLocationIdentifier[
                df_AUMLRef_v3$TADA.AURefSource %in% "User-supplied Ref"],
              na.rm = TRUE)

            # count attains sites
            num_attains_match <- length(unique(
              df_AUMLRef_v3$TADA.MonitoringLocationIdentifier[
              df_AUMLRef_v3$TADA.AURefSource == "ATTAINS Crosswalk"]))

            # count geospatial sites
            num_geospatial <- length(unique(
              df_AUMLRef_v3$TADA.MonitoringLocationIdentifier[
              df_AUMLRef_v3$TADA.AURefSource ==
                "TADA_CreateATTAINSAUMLCrosswalk"]))

            # total sites
            num_total <- length(unique(
              df_AUMLRef_v3$TADA.MonitoringLocationIdentifier
            ))

            # print
            paste0(
              "There are ",
              num_total,
              " unique monitoring locations.\n",
              "User-supplied crosswalk matched: ",
              num_cross_match,
              " sites\n",
              "ATTAINS matched: ",
              num_attains_match,
              " sites\n",
              "TADA geospatial matched: ",
              num_geospatial,
              " sites\n"
            )
          }
        })

        join_review_data(
          df_AUMLRef_v3 |>
            dplyr::ungroup() |>
            dplyr::mutate(
              AU_Review_Notes = "",
              Review_Row = paste(input$join_calc, dplyr::row_number(), sep = "-")
            )
        )
        selected_site(NULL)

        # increment progress bar, and update the detail text
        shiny::incProgress(amount = 1 / n_inc, detail = "Show results...")
        Sys.sleep(0.25)

        # d. Display Data Map ####
        # log to command line
        message("Display data map...")

        # show map
        # output$join_map <- shiny::renderUI(EPATADA::TADA_ViewATTAINS(
        #   AUMLRef_list
        # ))
        
        base_join_map <- shiny::reactive({
          EPATADA::TADA_ViewATTAINS(AUMLRef_list)
        })
        
        output$join_map <- shiny::renderUI({
          join_map <- base_join_map()
          site_id <- selected_site()
          
          if (is.null(site_id)) {
            return(join_map)
          }
          
          selected <- df_ml_data |>
            dplyr::filter(
              TADA.MonitoringLocationIdentifier == site_id,
              is.finite(TADA.LongitudeMeasure),
              is.finite(TADA.LatitudeMeasure)
            ) |>
            dplyr::slice_head(n = 1)
          
          if (nrow(selected) == 0L) {
            return(join_map)
          }
          
          join_map |>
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
      }) # with progress
    }) # observe event
    
    ## Review table ####
    output$MLtoAU_Join_Table <- rhandsontable::renderRHandsontable({
      review_data <- shiny::req(join_review_data()) |>
        dplyr::rename(
          Site = TADA.MonitoringLocationIdentifier,
          AU = ATTAINS.AssessmentUnitIdentifier,
          ATTAINS_Type = ATTAINS.WaterType,
          AU_Source = TADA.AURefSource) |> 
        dplyr::relocate(AU_Review_Notes, .after = AU)
      
      rhandsontable::rhandsontable(
        review_data,
        rowHeaders = FALSE,
        readOnly = TRUE,
        contextMenu = FALSE,
        selectCallback = TRUE,
        columnSorting = TRUE
      ) |>
        rhandsontable::hot_cols(
          renderer = "
      function(instance, td, row, col, prop, value, cellProperties) {
        customRenderer.apply(this, arguments);

        var headers = instance.getColHeader();
        var source = instance.getDataAtCell(row, headers.indexOf('AU_Source'));
        var needsReview = instance.getDataAtCell(row, headers.indexOf('Needs_Review'));

        td.style.backgroundColor = '';

        if (source === 'No AU source found') {
          td.style.backgroundColor = '#F4B6B6';
        } else if (source === 'TADA_CreateATTAINSAUMLCrosswalk') {
          td.style.backgroundColor = '#FFF2B3';
        } else if (needsReview === 'No') {
          td.style.backgroundColor = '#A6CEE3';
        }

        return td;
      }
    "
        ) |>
        rhandsontable::hot_col(c("AU", "AU_Review_Notes"), readOnly = FALSE)
    })
    
    shiny::observeEvent(input$MLtoAU_Join_Table_select, {
      review_data <- shiny::req(join_review_data())
      row_index <- input$MLtoAU_Join_Table_select$select$rAll
      
      shiny::req(
        length(row_index) == 1L,
        row_index >= 1L,
        row_index <= nrow(review_data)
      )
      
      selected_site(review_data$TADA.MonitoringLocationIdentifier[[row_index]])
    })
    
    
    # 4. Apply decisions ####
    shiny::observeEvent(input$apply_decisions, {
      crosswalk <- shiny::req(join_review_data())
      table_input <- input$MLtoAU_Join_Table
      
      if (!is.null(table_input)) {
        edits <- rhandsontable::hot_to_r(table_input) |>
          dplyr::transmute(
            Review_Row = as.character(Review_Row),
            ATTAINS.AssessmentUnitIdentifier = as.character(AU),
            AU_Review_Notes = dplyr::coalesce(as.character(AU_Review_Notes), "")
          )
        
        shiny::req(all(edits$Review_Row %in% crosswalk$Review_Row))
        crosswalk <- dplyr::rows_update(crosswalk, edits, by = "Review_Row")
      }
      
      tadat$df_AUMLRef <- crosswalk |>
        dplyr::select(-Review_Row)
      
      shiny::showNotification("ML-to-AU decisions applied.", type = "message")
    })
    
  }) # module server
} # server
