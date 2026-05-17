#__________________________________________________________________________________________________________
# SUBTAB: VIOLIN PLOT
# VIOLIN000
#__________________________________________________________________________________________________________

# Update column choices and auto-select when data/columns change
observeEvent(input$main_column_select, {
  df  <- isolate(df_to_use())
  num <- if (!is.null(df)) names(df)[sapply(df, is.numeric)]  else character(0)
  fac <- if (!is.null(df)) names(df)[!sapply(df, is.numeric)] else character(0)
  updateSelectInput(session, "violin_single_var",
                    choices  = c("", input$main_column_select),
                    selected = if (length(num) >= 1) num[1] else "")
  updateSelectInput(session, "violin_var",
                    choices  = c("", input$main_column_select),
                    selected = if (length(num) >= 1) num[1] else "")
  updateSelectInput(session, "violin_factor_var",
                    choices  = c("", input$main_column_select),
                    selected = if (length(fac) >= 1) fac[1] else "")
})

# Auto-label Y axis
observeEvent(input$violin_var, {
  updateTextInput(session, "violin_ylabel", label = "Y Label", value = input$violin_var)
})

# Dynamic per-group color pickers
output$violin_strata_color_options_popdown <- renderUI({
  lev  <- sort(unique(gsub(" ", "_", df_to_use()[[input$violin_factor_var]])))
  cols <- gg_fill_hue(length(lev))
  lapply(seq_along(lev), function(i) {
    colourInput(paste0("cols_violin", i), paste0("Outline: ", lev[i]), value = "black")
  })
})

output$violin_strata_fill_options_popdown <- renderUI({
  lev  <- sort(unique(gsub(" ", "_", df_to_use()[[input$violin_factor_var]])))
  cols <- gg_fill_hue(length(lev))
  lapply(seq_along(lev), function(i) {
    colourInput(paste0("cols_violin_fill", i), paste0("Fill: ", lev[i]), value = cols[i])
  })
})

# Violin toolbar panel toggle
all_violin_panels <- c("vp_panel_variables", "vp_panel_axis", "vp_panel_style", "vp_panel_addons")

open_violin_panel <- function(panel_id) {
  if (identical(rv$active_violin_panel, panel_id)) {
    shinyjs::hide(panel_id)
    rv$active_violin_panel <- NULL
  } else {
    for (p in all_violin_panels) shinyjs::hide(p)
    shinyjs::show(panel_id)
    rv$active_violin_panel <- panel_id
  }
}

observeEvent(input$vp_tb_variables, open_violin_panel("vp_panel_variables"), ignoreInit = TRUE)
observeEvent(input$vp_tb_axis,      open_violin_panel("vp_panel_axis"),      ignoreInit = TRUE)
observeEvent(input$vp_tb_style,     open_violin_panel("vp_panel_style"),     ignoreInit = TRUE)
observeEvent(input$vp_tb_addons,    open_violin_panel("vp_panel_addons"),    ignoreInit = TRUE)

# Publication style helper
violin_pub_layers <- function() {
  style <- if (is.null(input$violin_pub_style) || nchar(input$violin_pub_style) == 0)
    "default" else input$violin_pub_style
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

plotViolinInput <- function() {
  if (input$violinplot_single_or_group == "single") {
    req(nchar(trimws(input$violin_single_var)) > 0)
    g_violin <- ggplot(df_to_use(), aes(x = "", y = df_to_use()[[input$violin_single_var]])) +
      geom_violin(trim  = isTRUE(input$violin_plot_trim),
                  color = input$violin_single_color_outline,
                  fill  = input$violin_single_color_fill,
                  alpha = input$violin_strata_alpha,
                  width = input$violin_width)

  } else if (input$violinplot_single_or_group == "group") {
    req(nchar(trimws(input$violin_var)) > 0, nchar(trimws(input$violin_factor_var)) > 0)

    lev  <- sort(unique(gsub(" ", "_", df_to_use()[[input$violin_factor_var]])))
    numlev <- seq(length(lev))
    cols_violin_raw      <- lapply(numlev, function(i) input[[paste0("cols_violin",      i)]])
    cols_violin_fill_raw <- lapply(numlev, function(i) input[[paste0("cols_violin_fill", i)]])
    cols_violin      <- if (any(vapply(cols_violin_raw,      is.null, logical(1)))) rep("black",           length(lev)) else unlist(cols_violin_raw)
    cols_violin_fill <- if (any(vapply(cols_violin_fill_raw, is.null, logical(1)))) gg_fill_hue(length(lev))              else unique(unlist(cols_violin_fill_raw))

    g_violin <- ggplot(df_to_use(),
                       aes(x     = df_to_use()[[input$violin_factor_var]],
                           y     = df_to_use()[[input$violin_var]],
                           color = df_to_use()[[input$violin_factor_var]],
                           fill  = df_to_use()[[input$violin_factor_var]])) +
      geom_violin(trim  = isTRUE(input$violin_plot_trim),
                  alpha = input$violin_strata_alpha,
                  width = input$violin_width) +
      scale_color_manual(name = input$violinplot_legend_title, values = cols_violin) +
      scale_fill_manual(name  = input$violinplot_legend_title, values = cols_violin_fill)
  }

  # Overlays
  if (isTRUE(input$violin_plot_mean_points))
    g_violin <- g_violin + stat_summary(fun = mean, geom = "point", shape = 23, size = 2)

  if (isTRUE(input$violin_plot_median_points))
    g_violin <- g_violin + stat_summary(fun = median, geom = "point", shape = 24, size = 2)

  if (isTRUE(input$violin_plot_boxplot))
    g_violin <- g_violin + geom_boxplot(width = 0.1)

  if (isTRUE(input$violin_plot_mean_bar))
    g_violin <- g_violin + stat_summary(fun.data = mean_sdl, mult = 1,
                                        geom = "pointrange", color = "red")

  if (isTRUE(input$violin_plot_dotplot))
    g_violin <- g_violin +
      geom_dotplot(binaxis = "y", stackdir = "center", dotsize = input$violin_plot_dotplot_size)

  if (isTRUE(input$violin_plot_jitterplot))
    g_violin <- g_violin + geom_jitter(shape = 16, position = position_jitter(0.2))

  if (isTRUE(input$violin_plot_flip))
    g_violin <- g_violin + coord_flip()

  if (isTRUE(input$violin_show_significance) && input$violinplot_single_or_group == "group")
    g_violin <- g_violin +
      stat_compare_means(method = input$violin_sig_test, label = input$violin_sig_label)

  # Labels + publication theme
  g_violin <- g_violin +
    labs(title = input$violin_title, x = input$violin_xlabel, y = input$violin_ylabel)

  g_violin <- apply_pub_layers(g_violin, violin_pub_layers())

  if (isTRUE(input$violin_panel_colorPicker_checkbox))
    g_violin <- g_violin +
      theme(panel.background = element_rect(fill = input$violin_panel_colorPicker))

  g_violin <- g_violin +
    theme(plot.title      = element_text(hjust = input$violin_title_location,
                                         size  = input$violin_title_text_size),
          legend.position = input$violin_legend_position,
          axis.title.x    = element_text(hjust = input$violin_xtitle_location,
                                         size  = input$violin_x_axis_title_size),
          axis.title.y    = element_text(hjust = input$violin_ytitle_location,
                                         size  = input$violin_y_axis_title_size),
          axis.text.x     = element_text(size  = input$violin_x_axis_text_size),
          axis.text.y     = element_text(size  = input$violin_y_axis_text_size))

  if (isTRUE(input$violin_axis_confirm))
    g_violin <- g_violin +
      coord_cartesian(ylim = c(input$violin_yaxis_min, input$violin_yaxis_max))

  if (isTRUE(input$violin_log_x)) g_violin <- g_violin + scale_x_log10()
  if (isTRUE(input$violin_log_y)) g_violin <- g_violin + scale_y_log10()

  g_violin
}

output$ViolinPlot <- renderPlot({
  tryCatch(
    { plotViolinInput() },
    error = function(e) {
      message("ViolinPlot error: ", conditionMessage(e))
      ggplot() + theme_void() +
        annotate("text", x = 0.5, y = 0.5, label = conditionMessage(e),
                 color = "grey50", size = 4, hjust = 0.5)
    }
  )
})

output$downloadViolin <- downloadHandler(
  filename = function() {
    paste0(input$violin_download_title, input$violin_download_radiobuttons)
  },
  content = function(file) {
    ggsave(file, plotViolinInput())
  }
)
