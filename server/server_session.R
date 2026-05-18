#__________________________________________________________________________________________________________
# SESSION SERVER — save and load the full workspace (data + gallery) to/from .rds
#__________________________________________________________________________________________________________

output$session_download <- downloadHandler(
  filename = function() paste0("datawizard_session_", format(Sys.time(), "%Y%m%d_%H%M%S"), ".rds"),
  content  = function(file) {
    saveRDS(list(
      format_version = "1.1",
      saved_at       = Sys.time(),
      data           = isolate(rv$db_sent_df),
      data_name      = isolate(rv$db_sent_name),
      gallery        = isolate(rv$gallery),
      analyses       = isolate(rv$analyses)
    ), file)
  }
)

perform_session_load <- function(path) {
  tryCatch({
    sess <- readRDS(path)
    if (is.null(sess$format_version))
      return(showNotification("Unrecognized session file.", type = "error", duration = 5))

    loaded_anything <- FALSE

    if (!is.null(sess$data)) {
      rv$db_sent_df   <- sess$data
      rv$db_sent_name <- sess$data_name %||% "Loaded Data"
      updatePickerInput(session, "main_column_select",
                        choices  = colnames(sess$data),
                        selected = colnames(sess$data))
      showNotification(
        paste0("Data restored: ", nrow(sess$data), " rows × ", ncol(sess$data), " columns."),
        type = "message", duration = 5
      )
      loaded_anything <- TRUE
    }

    gal <- sess$gallery
    if (length(gal) > 0) {
      rv$gallery           <- Filter(function(e) !is.null(e$id) && !is.null(e$type), gal)
      rv$gallery_active_id <- NULL
      showNotification(paste0(length(rv$gallery), " gallery plot(s) restored."),
                       type = "message", duration = 5)
      loaded_anything <- TRUE
    }

    ana <- sess$analyses %||% list()
    if (length(ana) > 0) {
      rv$analyses             <- Filter(function(e) !is.null(e$id) && !is.null(e$type), ana)
      rv$pipeline_run_counter <- 0L
      showNotification(paste0(length(rv$analyses), " pipeline step(s) restored."),
                       type = "message", duration = 5)
      loaded_anything <- TRUE
    }

    if (loaded_anything)
      updateTabItems(session, "main_tabs", selected = "TAB_GRAPHING")

  }, error = function(e) {
    showNotification(paste("Load failed:", conditionMessage(e)), type = "error", duration = 8)
  })
}

observeEvent(input$session_load_file, {
  req(input$session_load_file)
  if (!is.null(isolate(rv$db_sent_df))) {
    showModal(modalDialog(
      title  = "Replace current session?",
      p("Loading this session file will replace your current dataset and gallery."),
      footer = tagList(
        modalButton("Cancel"),
        actionButton("session_load_confirm", "Yes, Load Session", class = "btn btn-primary")
      )
    ))
    rv$pending_session_path <- input$session_load_file$datapath
  } else {
    perform_session_load(input$session_load_file$datapath)
  }
})

observeEvent(input$session_load_confirm, {
  removeModal()
  req(rv$pending_session_path)
  perform_session_load(rv$pending_session_path)
  rv$pending_session_path <- NULL
})
