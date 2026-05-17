#__________________________________________________________________________________________________________
# SUBTAB: LINE PLOT
# LINEPLOT000
#__________________________________________________________________________________________________________

# Update column choices and auto-select when data/columns change
observeEvent(input$main_column_select, {
  df  <- isolate(df_to_use())
  num <- if (!is.null(df)) names(df)[sapply(df, is.numeric)] else character(0)
  updateSelectInput(session, "lineplot_xvar",
                    choices  = input$main_column_select,
                    selected = if (length(num) >= 1) num[1] else "")
  updatePickerInput(session, "lineplot_yvar",
                    choices  = input$main_column_select,
                    selected = if (length(num) >= 2) num[2] else NULL)
})

# Auto-label axes
observeEvent(input$lineplot_xvar, {
  updateTextInput(session, "line_xlabel", label = "X Label", value = input$lineplot_xvar)
})
observeEvent(input$lineplot_yvar, {
  updateTextInput(session, "line_ylabel", label = "Y Label", value = "Values")
})

# Dynamic per-variable color and linetype pickers
output$line_color_options_popdown <- renderUI({
  lev    <- sort(unique(gsub(" ", "_", gatherLinePlotData()$Variable)))
  cols   <- gg_fill_hue(length(lev))
  numlev <- seq(length(lev))
  lapply(seq_along(lev), function(i) {
    colourInput(paste0("cols_line", numlev[i]), paste0("Line color: ", lev[i]), value = cols[i])
  })
})

output$line_type_options_popdown <- renderUI({
  lev    <- sort(unique(gsub(" ", "_", gatherLinePlotData()$Variable)))
  numlev <- seq(length(lev))
  lapply(seq_along(lev), function(i) {
    selectInput(paste0("line_type", numlev[i]), paste0("Line type: ", lev[i]),
                choices = c("solid","dashed","dotted","longdash","dotdash"))
  })
})

# Reshape data for multi-line plotting
gatherLinePlotData <- function() {
  req(input$lineplot_yvar)
  gather(select(df_to_use(), input$lineplot_xvar, input$lineplot_yvar),
         Variable, Value, -one_of(input$lineplot_xvar))
}

# Line plot toolbar panel toggle
all_line_panels <- c("lp_panel_variables", "lp_panel_axis", "lp_panel_style")

open_line_panel <- function(panel_id) {
  if (identical(rv$active_line_panel, panel_id)) {
    shinyjs::hide(panel_id)
    rv$active_line_panel <- NULL
  } else {
    for (p in all_line_panels) shinyjs::hide(p)
    shinyjs::show(panel_id)
    rv$active_line_panel <- panel_id
  }
}

observeEvent(input$lp_tb_variables, open_line_panel("lp_panel_variables"), ignoreInit = TRUE)
observeEvent(input$lp_tb_axis,      open_line_panel("lp_panel_axis"),      ignoreInit = TRUE)
observeEvent(input$lp_tb_style,     open_line_panel("lp_panel_style"),     ignoreInit = TRUE)

# Publication style helper
line_pub_layers <- function() {
  style <- if (is.null(input$line_pub_style) || nchar(input$line_pub_style) == 0)
    "default" else input$line_pub_style
  base <- switch(style,
    "default" = theme_gray(), "minimal" = theme_minimal(),
    "classic" = theme_classic(), "pubr" = ggpubr::theme_pubr(),
    theme_bw()
  )
  scales <- switch(style,
    "nature"  = list(scale_color_npg(),    scale_fill_npg()),
    "nejm"    = list(scale_color_nejm(),   scale_fill_nejm()),
    "jama"    = list(scale_color_jama(),   scale_fill_jama()),
    "lancet"  = list(scale_color_lancet(), scale_fill_lancet()),
    "jco"     = list(scale_color_jco(),    scale_fill_jco()),
    "apa"     = list(scale_color_grey(),   scale_fill_grey()),
    NULL
  )
  c(list(base), scales)
}

plotLineplotInput <- function() {
  req(!is.null(input$lineplot_yvar), length(input$lineplot_yvar) > 0)

  selectedData <- gatherLinePlotData()
  numlev       <- seq(length(unique(selectedData$Variable)))

  cols_line <- eval(parse(text = paste0("c(", paste0("input$cols_line", numlev, collapse = ", "), ")")))
  type_line <- eval(parse(text = paste0("c(", paste0("input$line_type", numlev, collapse = ", "), ")")))

  g_line <- ggplot(selectedData, aes(x = selectedData[, 1], y = Value, color = Variable)) +
    geom_line(aes(linetype = Variable), size = input$line_size_options) +
    scale_color_manual(name = input$line_legend_title, values = cols_line) +
    scale_linetype_manual(name = input$line_legend_title, values = type_line)

  if (input$line_show_dots) g_line <- g_line + geom_point()

  if (isTRUE(input$line_axis_confirm)) {
    g_line <- g_line +
      scale_x_continuous(limits = c(input$line_xaxis_min, input$line_xaxis_max),
                         breaks = seq(input$line_xaxis_min, input$line_xaxis_max, input$line_xstep)) +
      scale_y_continuous(limits = c(input$line_yaxis_min, input$line_yaxis_max),
                         breaks = seq(input$line_yaxis_min, input$line_yaxis_max, input$line_ystep))
  }

  # Labels + publication theme
  g_line <- g_line +
    labs(title = input$line_title, x = input$line_xlabel, y = input$line_ylabel)

  g_line <- apply_pub_layers(g_line, line_pub_layers())

  if (isTRUE(input$line_panel_colorPicker_checkbox)) {
    g_line <- g_line +
      theme(panel.background = element_rect(fill = input$line_panel_colorPicker))
  }

  g_line <- g_line +
    theme(plot.title      = element_text(hjust = input$line_title_location,
                                         size  = input$line_title_text_size),
          legend.position = input$line_legend_position,
          axis.title.x    = element_text(hjust = input$line_xtitle_location,
                                         size  = input$line_x_axis_title_size),
          axis.title.y    = element_text(hjust = input$line_ytitle_location,
                                         size  = input$line_y_axis_title_size),
          axis.text.x     = element_text(size  = input$line_x_axis_text_size),
          axis.text.y     = element_text(size  = input$line_y_axis_text_size))

  if (isTRUE(input$line_log_x)) g_line <- g_line + scale_x_log10()
  if (isTRUE(input$line_log_y)) g_line <- g_line + scale_y_log10()

  g_line
}

output$LinePlot <- renderPlot({
  tryCatch(
    { plotLineplotInput() },
    error = function(e) {
      message("LinePlot error: ", conditionMessage(e))
      ggplot() + theme_void() +
        annotate("text", x = 0.5, y = 0.5, label = conditionMessage(e),
                 color = "grey50", size = 4, hjust = 0.5)
    }
  )
})

output$downloadLine <- downloadHandler(
  filename = function() {
    paste0(input$line_download_title, input$line_download_radiobuttons)
  },
  content = function(file) {
    ggsave(file, plotLineplotInput())
  }
)
