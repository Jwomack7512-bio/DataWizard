#__________________________________________________________________________________________________________
# SUBTAB: BARPLOT
# BARPLOT000
#__________________________________________________________________________________________________________

# Update column choices and auto-select when data/columns change
observeEvent(input$main_column_select, {
  df  <- isolate(df_to_use())
  num <- if (!is.null(df)) names(df)[sapply(df, is.numeric)]  else character(0)
  fac <- if (!is.null(df)) names(df)[!sapply(df, is.numeric)] else character(0)

  updateSelectInput(session, "barplot_single_var",
                    choices  = c("", input$main_column_select),
                    selected = if (length(num) >= 1) num[1] else "")
  updateSelectInput(session, "barplot_count_var",
                    choices  = c("", input$main_column_select),
                    selected = if (length(fac) >= 1) fac[1] else "")
  updateSelectInput(session, "barplot_var",
                    choices  = c("", input$main_column_select),
                    selected = if (length(num) >= 1) num[1] else "")
  updateSelectInput(session, "barplot_factor_var",
                    choices  = c("", input$main_column_select),
                    selected = if (length(fac) >= 1) fac[1] else "")
  updateSelectInput(session, "barplot_factor_fill",
                    choices  = c("", input$main_column_select),
                    selected = if (length(fac) >= 2) fac[2] else if (length(fac) >= 1) fac[1] else "")
  updateSelectInput(session, "barplot_multi_facet_options",
                    choices  = c("", input$main_column_select))
})

# Auto-label axes
observeEvent(input$barplot_factor_var, {
  updateTextInput(session, "barplot_xlabel", label = "X Label", value = input$barplot_factor_var)
})
observeEvent(input$barplot_var, {
  updateTextInput(session, "barplot_ylabel", label = "Y Label", value = input$barplot_var)
})
observeEvent(input$barplot_count_var, {
  updateTextInput(session, "barplot_xlabel", label = "X Label", value = input$barplot_count_var)
  updateTextInput(session, "barplot_ylabel", label = "Y Label", value = "Count")
})

# Dynamic per-group color pickers (keyed on barplot_factor_fill for Multi Group)
output$barplot_strata_color_options_popdown <- renderUI({
  lev  <- sort(unique(gsub(" ", "_", df_to_use()[[input$barplot_factor_fill]])))
  cols <- gg_fill_hue(length(lev))
  lapply(seq_along(lev), function(i) {
    colourInput(paste0("cols_barplot", i), paste0("Outline: ", lev[i]), value = "black")
  })
})

output$barplot_strata_fill_options_popdown <- renderUI({
  lev  <- sort(unique(gsub(" ", "_", df_to_use()[[input$barplot_factor_fill]])))
  cols <- gg_fill_hue(length(lev))
  lapply(seq_along(lev), function(i) {
    colourInput(paste0("cols_barplot_fill", i), paste0("Fill: ", lev[i]), value = cols[i])
  })
})

# Bar chart toolbar panel toggle
all_bar_panels <- c("bar_panel_variables", "bar_panel_axis", "bar_panel_style", "bar_panel_addons")

open_bar_panel <- function(panel_id) {
  if (identical(rv$active_bar_panel, panel_id)) {
    shinyjs::hide(panel_id)
    rv$active_bar_panel <- NULL
  } else {
    for (p in all_bar_panels) shinyjs::hide(p)
    shinyjs::show(panel_id)
    rv$active_bar_panel <- panel_id
  }
}

observeEvent(input$bar_tb_variables, open_bar_panel("bar_panel_variables"), ignoreInit = TRUE)
observeEvent(input$bar_tb_axis,      open_bar_panel("bar_panel_axis"),      ignoreInit = TRUE)
observeEvent(input$bar_tb_style,     open_bar_panel("bar_panel_style"),     ignoreInit = TRUE)
observeEvent(input$bar_tb_addons,    open_bar_panel("bar_panel_addons"),    ignoreInit = TRUE)

# Publication style helper
bar_pub_layers <- function() {
  style <- if (is.null(input$barplot_pub_style) || nchar(input$barplot_pub_style) == 0)
    "default" else input$barplot_pub_style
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

plotBarplotInput <- function() {
  if (input$barplot_single_or_group == "Multi Group") {
    req(nchar(trimws(input$barplot_var)) > 0,
        nchar(trimws(input$barplot_factor_var)) > 0,
        nchar(trimws(input$barplot_factor_fill)) > 0)

    numlev <- seq(length(unique(df_to_use()[[input$barplot_factor_fill]])))
    cols_barplot_raw      <- lapply(numlev, function(i) input[[paste0("cols_barplot",      i)]])
    cols_barplot_fill_raw <- lapply(numlev, function(i) input[[paste0("cols_barplot_fill", i)]])
    cols_barplot      <- if (any(vapply(cols_barplot_raw,      is.null, logical(1)))) rep("black",        length(numlev)) else unlist(cols_barplot_raw)
    cols_barplot_fill <- if (any(vapply(cols_barplot_fill_raw, is.null, logical(1)))) gg_fill_hue(length(numlev))         else unique(unlist(cols_barplot_fill_raw))

    barplot_pos <- switch(input$barplot_stacked_or_dodge,
      "Side-by-Side" = "dodge",
      "Stacked"      = "stack",
      "% Stacked"    = "fill",
      "dodge"
    )

    g_barplot <- ggplot(df_to_use(),
                        aes(x    = df_to_use()[[input$barplot_factor_var]],
                            y    = df_to_use()[[input$barplot_var]],
                            fill = df_to_use()[[input$barplot_factor_fill]])) +
      geom_bar(stat = "identity", width = input$barplot_bar_width, position = barplot_pos) +
      scale_color_manual(name = input$barplot_legend_title, values = cols_barplot) +
      scale_fill_manual(name  = input$barplot_legend_title, values = cols_barplot_fill)

    if (isTRUE(input$barplot_multi_show_values_inside) && input$barplot_stacked_or_dodge == "Side-by-Side")
      g_barplot <- g_barplot +
        geom_text(aes(label = round(df_to_use()[[input$barplot_var]])),
                  vjust = 1.6, color = "white",
                  position = position_dodge(0.9), size = 3.5)

    if (isTRUE(input$barplot_multi_facet))
      g_barplot <- g_barplot + facet_wrap(~df_to_use()[[input$barplot_multi_facet_options]])

  } else if (input$barplot_single_or_group == "Single Group") {
    req(nchar(trimws(input$barplot_var)) > 0, nchar(trimws(input$barplot_factor_var)) > 0)

    g_barplot <- ggplot(df_to_use(),
                        aes(x = df_to_use()[[input$barplot_factor_var]],
                            y = df_to_use()[[input$barplot_var]])) +
      geom_bar(stat  = "identity",
               width = input$barplot_bar_width,
               color = input$bar_single_color_outline,
               fill  = input$bar_single_color_fill)

    if (isTRUE(input$barplot_show_labels))
      g_barplot <- g_barplot +
        geom_text(aes(label = round(df_to_use()[[input$barplot_var]], 2)),
                  vjust = -0.3, size = 3.5)
    else if (isTRUE(input$barplot_show_labels_inside))
      g_barplot <- g_barplot +
        geom_text(aes(label = round(df_to_use()[[input$barplot_var]], 2)),
                  vjust = 1.6, color = "white", size = 3.5)

  } else if (input$barplot_single_or_group == "Count") {
    req(nchar(trimws(input$barplot_count_var)) > 0)

    g_barplot <- ggplot(df_to_use(),
                        aes(df_to_use()[[input$barplot_count_var]])) +
      geom_bar(width = input$barplot_bar_width,
               color = input$bar_count_color_outline,
               fill  = input$bar_count_color_fill)
  }

  # Error bars (Single Group and Multi Group only)
  if (isTRUE(input$barplot_error_bars) && input$barplot_single_or_group != "Count") {
    err_fun <- switch(input$barplot_error_type,
                      "SD"     = mean_sdl,
                      "SEM"    = mean_se,
                      "95% CI" = mean_cl_normal)
    if (input$barplot_single_or_group == "Single Group") {
      g_barplot <- g_barplot +
        stat_summary(fun.data = err_fun, geom = "errorbar", width = input$barplot_errorbar_width)
    } else if (input$barplot_single_or_group == "Multi Group" &&
               input$barplot_stacked_or_dodge == "Side-by-Side") {
      g_barplot <- g_barplot +
        stat_summary(fun.data = err_fun, geom = "errorbar",
                     width = input$barplot_errorbar_width,
                     position = position_dodge(input$barplot_bar_width))
    }
  }

  # Significance brackets
  if (isTRUE(input$barplot_show_significance) && input$barplot_single_or_group != "Count")
    g_barplot <- g_barplot +
      stat_compare_means(method = input$barplot_sig_test, label = input$barplot_sig_label)

  if (isTRUE(input$barplot_plot_flip))
    g_barplot <- g_barplot + coord_flip()

  # Labels + publication theme
  g_barplot <- g_barplot +
    labs(title = input$barplot_title, x = input$barplot_xlabel, y = input$barplot_ylabel)

  g_barplot <- apply_pub_layers(g_barplot, bar_pub_layers())

  if (isTRUE(input$barplot_panel_colorPicker_checkbox))
    g_barplot <- g_barplot +
      theme(panel.background = element_rect(fill = input$barplot_panel_colorPicker))

  g_barplot <- g_barplot +
    theme(plot.title      = element_text(hjust = input$barplot_title_location,
                                         size  = input$barplot_title_text_size),
          legend.position = input$barplot_legend_position,
          axis.title.x    = element_text(hjust = input$barplot_xtitle_location,
                                         size  = input$barplot_x_axis_title_size),
          axis.title.y    = element_text(hjust = input$barplot_ytitle_location,
                                         size  = input$barplot_y_axis_title_size),
          axis.text.x     = element_text(size  = input$barplot_x_axis_text_size),
          axis.text.y     = element_text(size  = input$barplot_y_axis_text_size))

  if (isTRUE(input$barplot_axis_confirm))
    g_barplot <- g_barplot +
      coord_cartesian(ylim = c(input$barplot_yaxis_min, input$barplot_yaxis_max))

  if (isTRUE(input$barplot_log_x)) g_barplot <- g_barplot + scale_x_log10()
  if (isTRUE(input$barplot_log_y)) g_barplot <- g_barplot + scale_y_log10()

  g_barplot
}

output$BarPlot <- renderPlot({
  tryCatch(
    { plotBarplotInput() },
    error = function(e) {
      message("BarPlot error: ", conditionMessage(e))
      ggplot() + theme_void() +
        annotate("text", x = 0.5, y = 0.5, label = conditionMessage(e),
                 color = "grey50", size = 4, hjust = 0.5)
    }
  )
})

output$downloadBarplot <- downloadHandler(
  filename = function() {
    paste0(input$barplot_download_title, input$barplot_download_radiobuttons)
  },
  content = function(file) {
    ggsave(file, plotBarplotInput())
  }
)
