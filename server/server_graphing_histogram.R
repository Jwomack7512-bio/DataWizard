#__________________________________________________________________________________________________________
# SUBTAB: HISTOGRAM
# HISTO000
#__________________________________________________________________________________________________________

# Update column choices and auto-select first numeric when data/columns change
observeEvent(input$main_column_select, {
  df  <- isolate(df_to_use())
  num <- if (!is.null(df)) names(df)[sapply(df, is.numeric)] else character(0)
  updateSelectInput(session, "histogram_var",
                    choices  = c("", input$main_column_select),
                    selected = if (length(num) >= 1) num[1] else "")
  updatePickerInput(session, "histogram_strata_choices", choices = input$main_column_select)
})

# Auto-label X axis when variable changes
observeEvent(input$histogram_var, {
  updateTextInput(session, "histogram_xlabel", label = "X Label", value = input$histogram_var)
  if (nchar(trimws(input$histogram_var)) > 0 && is.numeric(df_to_use()[[input$histogram_var]])) {
    breaks <- pretty(range(df_to_use()[[input$histogram_var]]),
                     n = nclass.FD(df_to_use()[[input$histogram_var]]), min.n = .2)
    bwidth <- breaks[2] - breaks[1]
    updateTextInput(session, "histogram_binwidth", value = bwidth)
  }
})

# Auto-label Y axis when density toggle changes
observeEvent(input$histogram_add_density_plot, {
  updateTextInput(session, "histogram_ylabel", label = "Y Label",
                  value = ifelse(input$histogram_add_density_plot, "Density", "Count"))
})

# Dynamic per-group color pickers
output$histogram_strata_color_options_popdown <- renderUI({
  req(input$histogram_strata_on)
  lev  <- sort(unique(gsub(" ", "_", df_to_use()[[input$histogram_strata_choices]])))
  cols <- gg_fill_hue(length(lev))
  lapply(seq_along(lev), function(i) {
    colourInput(paste0("cols_line_hist", i), paste0("Line: ", lev[i]), value = cols[i])
  })
})

output$histogram_strata_fill_options_popdown <- renderUI({
  req(input$histogram_strata_on)
  lev  <- sort(unique(gsub(" ", "_", df_to_use()[[input$histogram_strata_choices]])))
  cols <- gg_fill_hue(length(lev))
  lapply(seq_along(lev), function(i) {
    colourInput(paste0("cols_fill_hist", i), paste0("Fill: ", lev[i]), value = cols[i])
  })
})

# Histogram toolbar panel toggle
all_histogram_panels <- c("hist_panel_variables", "hist_panel_axis", "hist_panel_style",
                           "hist_panel_groups", "hist_panel_addons")

open_histogram_panel <- function(panel_id) {
  if (identical(rv$active_histogram_panel, panel_id)) {
    shinyjs::hide(panel_id)
    rv$active_histogram_panel <- NULL
  } else {
    for (p in all_histogram_panels) shinyjs::hide(p)
    shinyjs::show(panel_id)
    rv$active_histogram_panel <- panel_id
  }
}

observeEvent(input$hist_tb_variables, open_histogram_panel("hist_panel_variables"), ignoreInit = TRUE)
observeEvent(input$hist_tb_axis,      open_histogram_panel("hist_panel_axis"),      ignoreInit = TRUE)
observeEvent(input$hist_tb_style,     open_histogram_panel("hist_panel_style"),     ignoreInit = TRUE)
observeEvent(input$hist_tb_groups,    open_histogram_panel("hist_panel_groups"),    ignoreInit = TRUE)
observeEvent(input$hist_tb_addons,    open_histogram_panel("hist_panel_addons"),    ignoreInit = TRUE)

# Publication style helper
histogram_pub_layers <- function() {
  style <- if (is.null(input$histogram_pub_style) || nchar(input$histogram_pub_style) == 0)
    "default" else input$histogram_pub_style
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

plotHistogramInput <- function() {
  req(nchar(trimws(input$histogram_var)) > 0)

  use_binwidth <- input$histogram_bin_choice == "Numerical Width of Bins"

  if (!input$histogram_strata_on) {
    # ── Single histogram ──────────────────────────────────────────────────
    base_aes <- aes(x = df_to_use()[[input$histogram_var]])
    if (input$histogram_add_density_plot) base_aes <- modifyList(base_aes, aes(y = ..density..))

    if (use_binwidth) {
      g_histogram <- ggplot(df_to_use(), aes(x = df_to_use()[[input$histogram_var]])) +
        geom_histogram(binwidth = as.numeric(input$histogram_binwidth),
                       color    = input$histogram_color,
                       fill     = input$histogram_fill,
                       linetype = input$histogram_linetype,
                       aes(y = if (input$histogram_add_density_plot) ..density.. else ..count..))
    } else {
      g_histogram <- ggplot(df_to_use(), aes(x = df_to_use()[[input$histogram_var]])) +
        geom_histogram(bins     = input$histogram_bins,
                       color    = input$histogram_color,
                       fill     = input$histogram_fill,
                       linetype = input$histogram_linetype,
                       aes(y = if (input$histogram_add_density_plot) ..density.. else ..count..))
    }

    if (input$histogram_add_density_plot) {
      g_histogram <- g_histogram +
        geom_density(alpha = input$histogram_density_plot_alpha,
                     fill  = input$histogram_density_plot_color)
    }

    if (input$histogram_mean_line) {
      g_histogram <- g_histogram +
        geom_vline(aes(xintercept = mean(df_to_use()[[input$histogram_var]])),
                   color = "blue", linetype = "dashed", size = 1)
    }

  } else {
    # ── Stratified histogram ─────────────────────────────────────────────
    numlev        <- seq(length(unique(df_to_use()[[input$histogram_strata_choices]])))
    cols_line_hist <- unique(eval(parse(text = paste0("c(", paste0("input$cols_line_hist", numlev, collapse = ", "), ")"))))
    cols_fill_hist <- unique(eval(parse(text = paste0("c(", paste0("input$cols_fill_hist", numlev, collapse = ", "), ")"))))

    strata_aes_y <- if (input$histogram_add_density_plot) aes(y = ..density..) else aes()

    if (use_binwidth) {
      g_histogram <- ggplot(df_to_use(),
                            aes(x = df_to_use()[[input$histogram_var]],
                                color = df_to_use()[[input$histogram_strata_choices]],
                                fill  = df_to_use()[[input$histogram_strata_choices]])) +
        geom_histogram(binwidth = as.numeric(input$histogram_binwidth),
                       linetype = input$histogram_linetype,
                       alpha    = input$histogram_strate_alpha,
                       position = input$histogram_strata_overlap_position,
                       strata_aes_y)
    } else {
      g_histogram <- ggplot(df_to_use(),
                            aes(x = df_to_use()[[input$histogram_var]],
                                color = df_to_use()[[input$histogram_strata_choices]],
                                fill  = df_to_use()[[input$histogram_strata_choices]])) +
        geom_histogram(bins     = input$histogram_bins,
                       linetype = input$histogram_linetype,
                       alpha    = input$histogram_strate_alpha,
                       position = input$histogram_strata_overlap_position,
                       strata_aes_y)
    }

    g_histogram <- g_histogram +
      scale_color_manual(name = input$histogram_legend_title, values = cols_line_hist) +
      scale_fill_manual(name  = input$histogram_legend_title, values = cols_fill_hist)

    if (input$histogram_add_density_plot) {
      g_histogram <- g_histogram + geom_density(alpha = .2, fill = "#FF6666")
    }
  }

  # ── Labels ───────────────────────────────────────────────────────────────
  g_histogram <- g_histogram +
    labs(title = input$histogram_title,
         x     = input$histogram_xlabel,
         y     = input$histogram_ylabel)

  # ── Publication theme ─────────────────────────────────────────────────────
  g_histogram <- apply_pub_layers(g_histogram, histogram_pub_layers())

  # ── Final theme customisation ─────────────────────────────────────────────
  if (isTRUE(input$histogram_panel_colorPicker_checkbox)) {
    g_histogram <- g_histogram +
      theme(panel.background = element_rect(fill = input$histogram_panel_colorPicker))
  }

  g_histogram <- g_histogram +
    theme(plot.title   = element_text(hjust = input$histogram_title_location,
                                      size  = input$histogram_title_text_size),
          legend.position = input$histogram_legend_position,
          axis.title.x = element_text(hjust = input$histogram_xtitle_location,
                                      size  = input$histogram_x_axis_title_size),
          axis.title.y = element_text(hjust = input$histogram_ytitle_location,
                                      size  = input$histogram_y_axis_title_size),
          axis.text.x  = element_text(size  = input$histogram_x_axis_text_size),
          axis.text.y  = element_text(size  = input$histogram_y_axis_text_size))

  # ── Axis limits / log scale ───────────────────────────────────────────────
  if (isTRUE(input$histogram_axis_confirm)) {
    g_histogram <- g_histogram +
      coord_cartesian(ylim = c(input$histogram_yaxis_min, input$histogram_yaxis_max))
  }

  if (isTRUE(input$histogram_log_x)) g_histogram <- g_histogram + scale_x_log10()
  if (isTRUE(input$histogram_log_y)) g_histogram <- g_histogram + scale_y_log10()

  g_histogram
}

output$HistogramPlot <- renderPlot({
  tryCatch(
    { plotHistogramInput() },
    error = function(e) {
      message("HistogramPlot error: ", conditionMessage(e))
      ggplot() + theme_void() +
        annotate("text", x = 0.5, y = 0.5, label = conditionMessage(e),
                 color = "grey50", size = 4, hjust = 0.5)
    }
  )
})

get_hist <- function(p) {
  d <- ggplot_build(p)$data[[1]]
  data.frame(bin_center = d$x, bin_edge_1 = d$xmin, bin_edge_2 = d$xmax, count = d$y)
}

output$histogram_results_table <- renderTable({
  get_hist(plotHistogramInput())
})

output$downloadHistogram <- downloadHandler(
  filename = function() {
    paste0(input$histogram_download_title, input$histogram_download_radiobuttons)
  },
  content = function(file) {
    ggsave(file, plotHistogramInput())
  }
)
