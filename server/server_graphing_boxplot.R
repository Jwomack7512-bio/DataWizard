#__________________________________________________________________________________________________________
# SUBTAB: BOXPLOT
# BOXPLOT000
#__________________________________________________________________________________________________________

# Update column choices and auto-select when data/columns change
observeEvent(input$main_column_select, {
  df   <- isolate(df_to_use())
  num  <- if (!is.null(df)) names(df)[sapply(df, is.numeric)]                       else character(0)
  fac  <- if (!is.null(df)) names(df)[!sapply(df, is.numeric)]                      else character(0)
  updateSelectInput(session, "boxplot_single_var",
                    choices  = c("", input$main_column_select),
                    selected = if (length(num) >= 1) num[1] else "")
  updateSelectInput(session, "boxplot_var",
                    choices  = c("", input$main_column_select),
                    selected = if (length(num) >= 1) num[1] else "")
  updateSelectInput(session, "boxplot_factor_var",
                    choices  = c("", input$main_column_select),
                    selected = if (length(fac) >= 1) fac[1] else "")
  updatePickerInput(session, "boxplot_strata_choices", choices = input$main_column_select)
})

# Auto-label axes
observeEvent(input$boxplot_single_var, {
  updateTextInput(session, "boxplot_ylabel", value = input$boxplot_single_var)
})
observeEvent(input$boxplot_var, {
  updateTextInput(session, "boxplot_ylabel", label = "Y Label", value = input$boxplot_var)
})
observeEvent(input$boxplot_factor_var, {
  updateTextInput(session, "boxplot_xlabel", label = "X Label",
                  value = ifelse(input$boxplot_single_or_group == "group", input$boxplot_factor_var, ""))
})
observeEvent(input$boxplot_single_or_group, {
  updateTextInput(session, "boxplot_xlabel", label = "X Label",
                  value = ifelse(input$boxplot_single_or_group == "group", input$boxplot_factor_var, ""))
})

# Dynamic per-group color pickers
output$boxplot_strata_color_options_popdown <- renderUI({
  lev  <- sort(unique(gsub(" ", "_", df_to_use()[[input$boxplot_factor_var]])))
  cols <- gg_fill_hue(length(lev))
  lapply(seq_along(lev), function(i) {
    colourInput(paste0("cols_boxplot", i), paste0("Outline: ", lev[i]), value = "black")
  })
})

output$boxplot_strata_fill_options_popdown <- renderUI({
  lev  <- sort(unique(gsub(" ", "_", df_to_use()[[input$boxplot_factor_var]])))
  cols <- gg_fill_hue(length(lev))
  lapply(seq_along(lev), function(i) {
    colourInput(paste0("cols_boxplot_fill", i), paste0("Fill: ", lev[i]), value = cols[i])
  })
})

# Boxplot toolbar panel toggle
all_boxplot_panels <- c("bp_panel_variables", "bp_panel_axis", "bp_panel_style", "bp_panel_addons")

open_boxplot_panel <- function(panel_id) {
  if (identical(rv$active_boxplot_panel, panel_id)) {
    shinyjs::hide(panel_id)
    rv$active_boxplot_panel <- NULL
  } else {
    for (p in all_boxplot_panels) shinyjs::hide(p)
    shinyjs::show(panel_id)
    rv$active_boxplot_panel <- panel_id
  }
}

observeEvent(input$bp_tb_variables, open_boxplot_panel("bp_panel_variables"), ignoreInit = TRUE)
observeEvent(input$bp_tb_axis,      open_boxplot_panel("bp_panel_axis"),      ignoreInit = TRUE)
observeEvent(input$bp_tb_style,     open_boxplot_panel("bp_panel_style"),     ignoreInit = TRUE)
observeEvent(input$bp_tb_addons,    open_boxplot_panel("bp_panel_addons"),    ignoreInit = TRUE)

# Publication style helper
boxplot_pub_layers <- function() {
  style <- if (is.null(input$boxplot_pub_style) || nchar(input$boxplot_pub_style) == 0)
    "default" else input$boxplot_pub_style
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

plotBoxplotInput <- function() {
  if (input$boxplot_single_or_group == "single") {
    req(nchar(trimws(input$boxplot_single_var)) > 0)
    col_to_plot <- df_to_use()[[input$boxplot_single_var]]
    if (isTRUE(input$boxplot_convert_to_numeric)) col_to_plot <- as.numeric(col_to_plot)
    g_boxplot <- ggplot(df_to_use(), aes(x = "", y = col_to_plot)) +
      geom_boxplot(notch  = isTRUE(input$boxplot_notched),
                   color  = input$box_single_color_outline,
                   fill   = input$box_single_color_fill,
                   alpha  = input$boxplot_strata_alpha,
                   width  = input$boxplot_width)

  } else if (input$boxplot_single_or_group == "group") {
    req(nchar(trimws(input$boxplot_var)) > 0, nchar(trimws(input$boxplot_factor_var)) > 0)

    lev  <- sort(unique(gsub(" ", "_", df_to_use()[[input$boxplot_factor_var]])))
    numlev <- seq(length(lev))
    cols_boxplot_raw      <- lapply(numlev, function(i) input[[paste0("cols_boxplot",      i)]])
    cols_boxplot_fill_raw <- lapply(numlev, function(i) input[[paste0("cols_boxplot_fill", i)]])
    cols_boxplot      <- if (any(vapply(cols_boxplot_raw,      is.null, logical(1)))) rep("black",           length(lev)) else unlist(cols_boxplot_raw)
    cols_boxplot_fill <- if (any(vapply(cols_boxplot_fill_raw, is.null, logical(1)))) gg_fill_hue(length(lev))              else unique(unlist(cols_boxplot_fill_raw))

    g_boxplot <- ggplot(df_to_use(),
                        aes(x     = df_to_use()[[input$boxplot_factor_var]],
                            y     = df_to_use()[[input$boxplot_var]],
                            color = df_to_use()[[input$boxplot_factor_var]],
                            fill  = df_to_use()[[input$boxplot_factor_var]])) +
      geom_boxplot(notch    = isTRUE(input$boxplot_notched),
                   aes(group = df_to_use()[[input$boxplot_factor_var]]),
                   alpha    = input$boxplot_strata_alpha,
                   varwidth = isTRUE(input$boxplot_multi_varwidth),
                   width    = input$boxplot_width) +
      scale_color_manual(name = input$boxplot_legend_title, values = cols_boxplot) +
      scale_fill_manual(name  = input$boxplot_legend_title, values = cols_boxplot_fill)
  }

  # Overlays
  if (isTRUE(input$boxplot_plot_flip))
    g_boxplot <- g_boxplot + coord_flip()

  if (isTRUE(input$boxplot_plot_mean_points))
    g_boxplot <- g_boxplot + stat_summary(fun = mean, geom = "point", shape = 23, size = 4)

  if (isTRUE(input$boxplot_plot_dotplot))
    g_boxplot <- g_boxplot +
      geom_dotplot(binaxis = "y", stackdir = "center", dotsize = input$boxplot_plot_dotplot_size)

  if (isTRUE(input$boxplot_plot_jitterplot))
    g_boxplot <- g_boxplot + geom_jitter(shape = 16, position = position_jitter(0.2))

  if (isTRUE(input$boxplot_show_significance) && input$boxplot_single_or_group == "group")
    g_boxplot <- g_boxplot +
      stat_compare_means(method = input$boxplot_sig_test, label = input$boxplot_sig_label)

  # Labels + publication theme
  g_boxplot <- g_boxplot +
    labs(title = input$boxplot_title, x = input$boxplot_xlabel, y = input$boxplot_ylabel)

  g_boxplot <- apply_pub_layers(g_boxplot, boxplot_pub_layers())

  if (isTRUE(input$boxplot_panel_colorPicker_checkbox))
    g_boxplot <- g_boxplot +
      theme(panel.background = element_rect(fill = input$boxplot_panel_colorPicker))

  g_boxplot <- g_boxplot +
    theme(plot.title      = element_text(hjust = input$boxplot_title_location,
                                         size  = input$boxplot_title_text_size),
          legend.position = input$boxplot_legend_position,
          axis.title.x    = element_text(hjust = input$boxplot_xtitle_location,
                                         size  = input$boxplot_x_axis_title_size),
          axis.title.y    = element_text(hjust = input$boxplot_ytitle_location,
                                         size  = input$boxplot_y_axis_title_size),
          axis.text.x     = element_text(size  = input$boxplot_x_axis_text_size),
          axis.text.y     = element_text(size  = input$boxplot_y_axis_text_size))

  if (isTRUE(input$boxplot_axis_confirm))
    g_boxplot <- g_boxplot +
      coord_cartesian(ylim = c(input$boxplot_yaxis_min, input$boxplot_yaxis_max))

  if (isTRUE(input$boxplot_log_x)) g_boxplot <- g_boxplot + scale_x_log10()
  if (isTRUE(input$boxplot_log_y)) g_boxplot <- g_boxplot + scale_y_log10()

  g_boxplot
}

output$BoxPlot <- renderPlot({
  tryCatch(
    { plotBoxplotInput() },
    error = function(e) {
      message("BoxPlot error: ", conditionMessage(e))
      ggplot() + theme_void() +
        annotate("text", x = 0.5, y = 0.5, label = conditionMessage(e),
                 color = "grey50", size = 4, hjust = 0.5)
    }
  )
})

output$boxplot_five_number_summary <- renderPrint({
  if (input$boxplot_single_or_group == "single") {
    df_to_use() %>% summarise(mean(df_to_use()[[input$boxplot_single_var]]))
  } else if (input$boxplot_single_or_group == "group") {
    df_to_use() %>%
      group_by_(input$boxplot_factor_var) %>%
      summarise(n      = n(),
                min    = fivenum(eval(as.symbol(input$boxplot_var)))[1],
                Q1     = fivenum(eval(as.symbol(input$boxplot_var)))[2],
                median = fivenum(eval(as.symbol(input$boxplot_var)))[3],
                Q3     = fivenum(eval(as.symbol(input$boxplot_var)))[4],
                max    = fivenum(eval(as.symbol(input$boxplot_var)))[5])
  }
})

output$downloadBoxplot <- downloadHandler(
  filename = function() {
    paste0(input$boxplot_download_title, input$boxplot_download_radiobuttons)
  },
  content = function(file) {
    ggsave(file, plotBoxplotInput())
  }
)
