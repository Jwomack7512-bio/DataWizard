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