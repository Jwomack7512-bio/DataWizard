sample_data <- reactiveVal(NULL)

observeEvent(input$home_load_sample, {
  df <- switch(input$home_sample_dataset,
    "iris"        = iris,
    "mtcars"      = mtcars,
    "diamonds"    = as.data.frame(ggplot2::diamonds),
    "airquality"  = airquality,
    "ChickWeight" = as.data.frame(ChickWeight),
    iris)
  sample_data(df)
  updatePickerInput(session, "main_column_select",
                    choices  = colnames(df),
                    selected = colnames(df))
  updateTabItems(session, "main_tabs", "TAB_DATAVIEW")
})

observeEvent(input$HOME_to_create_database, {
  #updateTabItems(session, "main_tabs", "TAB_CreateDatabase")
  #js$activateTab("TAB_CreateDatabase")
  js$selectMenuItem(0)
  js$selectMenuSubItem(0)
})

observeEvent(input$HOME_to_load_database, {
  #updateTabItems(session, "main_tabs", "TAB_LoadDatabase")
  js$selectMenuItem(0)
  js$selectMenuSubItem(1)
})

observeEvent(input$Home_to_load_datatable, {
  updateTabItems(session, "main_tabs", "TAB_DATAVIEW")
  js$activateTab("TAB_DATAVIEW")
  updateAwesomeRadio(session = session
                     ,"db_or_dt"
                     ,selected = "Load Data Table")
})

observeEvent(input$turnOnNightMode, {
  if (input$turnOnNightMode) {
    session$sendCustomMessage("change_skin", paste0("skin-", "midnight"))
  }
  else {
    session$sendCustomMessage("change_skin", paste0("skin-", "blue"))
  }
})