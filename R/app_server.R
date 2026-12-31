#' The application server-side
#'
#' @param input,output,session Internal parameters for {shiny}.
#'     DO NOT REMOVE.
#' @import shiny
#' @noRd

# set options
# below increases the max data upload size from the shiny default of 5mb per file to 30mb for file
options(shiny.maxRequestSize = 400 * 1024^2)
withr::local_options(list(warn = 2))

# server
app_server <- function(input, output, session) {
  # Your application server logic

  # create list object to hold reactive values passed between modules
  tadat <- shiny::reactiveValues()

  tadat$df_ATTAINS_orgs <- get_df_ATTAINS_orgs()

  # modules
  mod_load_file_server("load_file", tadat)
  mod_site_review_server("site_review", tadat)
  mod_join_aus_server("join_aus", tadat)
  mod_create_pt_aus_server("create_point_aus", tadat)
  # mod_download_result_server("download_result_1", tadat)

  # disable other tabs upon start
  shinyjs::disable(selector = '.nav li a[data-value="Join"]')

  # save session info to tadat
  job_id <- paste0("ts", format(Sys.time(), "%Y%m%d%H%M%S"))
  tadat$default_outfile <- paste0("tada_jointoau_output_", job_id)
  tadat$job_id <- job_id

  output$download_tadat <- shiny::downloadHandler(
    filename = function() paste0(tadat$default_outfile, ".rds"),
    content = function(file) {
      session_data <- shiny::reactiveValuesToList(tadat, all.names = TRUE)
      saveRDS(session_data, file)
    },
    contentType = "application/octet-stream"
  )
}
