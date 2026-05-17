#__________________________________________________________________________________________________________

#SUBTAB: SCATTERPLOT
#SCATTER000

#__________________________________________________________________________________________________________
gg_fill_hue <- function(n) {
  hues = seq(15, 375, length = n + 1)
  hcl(h = hues, l = 65, c = 100)[1:n]
}

# Updates choices AND auto-selects first two numeric columns when data/columns change
observeEvent(input$main_column_select, {
  df  <- isolate(df_to_use())
  num <- if (!is.null(df)) names(df)[sapply(df, is.numeric)] else character(0)
  updateSelectInput(session, "scatter_xcol",
                    choices  = c("", input$main_column_select),
                    selected = if (length(num) >= 1) num[1] else "")
  updateSelectInput(session, "scatter_ycol",
                    choices  = c("", input$main_column_select),
                    selected = if (length(num) >= 2) num[2] else "")
  updatePickerInput(session, "scatter_strata_choices", choices = input$main_column_select)
})

# Auto-label axes when column selection changes
observeEvent(input$scatter_xcol, {
  updateTextInput(session, "scatter_xlabel", label = "X Label", value = input$scatter_xcol)
})
observeEvent(input$scatter_ycol, {
  updateTextInput(session, "scatter_ylabel", label = "Y Label", value = input$scatter_ycol)
})

# Scatter toolbar panel toggle logic
all_scatter_panels <- c("sc_panel_variables", "sc_panel_axis", "sc_panel_style",
                        "sc_panel_groups", "sc_panel_regression", "sc_panel_cluster")

open_scatter_panel <- function(panel_id) {
  if (identical(rv$active_scatter_panel, panel_id)) {
    shinyjs::hide(panel_id)
    rv$active_scatter_panel <- NULL
  } else {
    for (p in all_scatter_panels) shinyjs::hide(p)
    shinyjs::show(panel_id)
    rv$active_scatter_panel <- panel_id
  }
}

observeEvent(input$sc_tb_variables,  open_scatter_panel("sc_panel_variables"),  ignoreInit = TRUE)
observeEvent(input$sc_tb_axis,       open_scatter_panel("sc_panel_axis"),        ignoreInit = TRUE)
observeEvent(input$sc_tb_style,      open_scatter_panel("sc_panel_style"),       ignoreInit = TRUE)
observeEvent(input$sc_tb_groups,     open_scatter_panel("sc_panel_groups"),      ignoreInit = TRUE)
observeEvent(input$sc_tb_regression, open_scatter_panel("sc_panel_regression"),  ignoreInit = TRUE)
observeEvent(input$sc_tb_cluster,    open_scatter_panel("sc_panel_cluster"),     ignoreInit = TRUE)

# Dynamic per-group color/shape/size pickers
output$scatter_strata_color_options_popdown <- renderUI({
  req(input$scatter_strata_on)
  lev    <- sort(unique(gsub(" ", "_", df_to_use()[[input$scatter_strata_choices]])))
  cols   <- gg_fill_hue(length(lev))
  lapply(seq_along(lev), function(i) {
    colourInput(paste0("col", i), paste0("Color: ", lev[i]), value = cols[i])
  })
})

output$scatter_strata_dot_options_popdown <- renderUI({
  req(input$scatter_strata_on)
  lev <- sort(unique(gsub(" ", "_", df_to_use()[[input$scatter_strata_choices]])))
  lapply(seq_along(lev), function(i) {
    pickerInput(paste0("dottype", i), paste0("Shape: ", lev[i]),
                choices = as.character(0:18), selected = "16",
                width = "150px", options = list(size = 5))
  })
})

output$scatter_strata_dotsize_options_popdown <- renderUI({
  req(input$scatter_strata_on)
  lev <- sort(unique(gsub(" ", "_", df_to_use()[[input$scatter_strata_choices]])))
  lapply(seq_along(lev), function(i) {
    pickerInput(paste0("dotsize", i), paste0("Size: ", lev[i]),
                choices = as.character(1:10), selected = "3",
                width = "150px", options = list(size = 5))
  })
})

# Dot key image for shape reference
output$scatter_dot_key <- renderImage({
  list(src = normalizePath(file.path("./www/images/dot_key.JPG")))
}, deleteFile = FALSE)

# Publication style helper — returns a list of ggplot layers (theme + optional scales)
scatter_pub_layers <- function() {
  style <- if (is.null(input$scatter_pub_style) || nchar(input$scatter_pub_style) == 0)
    "default" else input$scatter_pub_style
  base <- switch(style,
    "default" = theme_gray(),
    "minimal" = theme_minimal(),
    "classic" = theme_classic(),
    "pubr"    = ggpubr::theme_pubr(),
    theme_bw()   # covers nature/nejm/jama/lancet/jco/apa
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

apply_pub_layers <- function(p, layers) {
  for (l in layers) p <- p + l
  p
}

plotScatterInput <- function() {
  req(nchar(trimws(input$scatter_xcol)) > 0, nchar(trimws(input$scatter_ycol)) > 0)

  selectedData <- df_to_use()[, c(input$scatter_xcol, input$scatter_ycol), drop = FALSE]

  # K-means clustering mode
  if (input$scatter_cluster_switch) {
    clusters <- kmeans(selectedData, input$scatter_cluster_slider)

    if (input$scatter_cluster_show_cluster_symbol) {
      g_scatter <- ggplot() +
        geom_point(data = selectedData,
                   size  = input$scatter_dot_size,
                   shape = as.numeric(input$scatter_dot_shape),
                   mapping = aes(x = selectedData[[input$scatter_xcol]],
                                 y = selectedData[[input$scatter_ycol]],
                                 colour = as.character(clusters$cluster))) +
        geom_point(mapping = aes_string(x = clusters$centers[, input$scatter_xcol],
                                        y = clusters$centers[, input$scatter_ycol]),
                   color = "red",
                   size  = input$scatter_cluster_symbol_size,
                   shape = as.numeric(input$scatter_cluster_symbol_type)) +
        labs(col = "Cluster")
    } else {
      g_scatter <- ggplot() +
        geom_point(data = selectedData,
                   size  = input$scatter_dot_size,
                   shape = as.numeric(input$scatter_dot_shape),
                   mapping = aes(x = selectedData[[input$scatter_xcol]],
                                 y = selectedData[[input$scatter_ycol]],
                                 colour = as.character(clusters$cluster))) +
        labs(col = "Cluster")
    }

  } else if (input$scatter_regression_checkbox && input$scatter_strata_on) {
    numlev   <- seq(length(unique(df_to_use()[[input$scatter_strata_choices]])))
    dot_cols <- unique(eval(parse(text = paste0("c(", paste0("input$col",     numlev, collapse=", "), ")"))))
    dot_style <- as.numeric(eval(parse(text = paste0("c(", paste0("input$dottype", numlev, collapse=", "), ")"))))
    dot_size  <- as.numeric(eval(parse(text = paste0("c(", paste0("input$dotsize",  numlev, collapse=", "), ")"))))

    CI_interval     <- isTRUE(input$scatter_regression_CI_interval_checkbox_strata)
    fullrange_option <- isTRUE(input$scatter_regression_strata_fullrange)

    g_scatter <- ggplot(df_to_use(),
                        aes(x = df_to_use()[[input$scatter_xcol]],
                            y = df_to_use()[[input$scatter_ycol]],
                            color = df_to_use()[[input$scatter_strata_choices]],
                            shape = df_to_use()[[input$scatter_strata_choices]])) +
      geom_point(aes(color = df_to_use()[[input$scatter_strata_choices]],
                     shape = df_to_use()[[input$scatter_strata_choices]],
                     size  = df_to_use()[[input$scatter_strata_choices]])) +
      scale_color_manual(name = input$scatter_legend_title, values = dot_cols) +
      scale_shape_manual(name = input$scatter_legend_title, values = dot_style) +
      scale_size_manual(name  = input$scatter_legend_title, values = dot_size) +
      labs(col = input$scatter_strata_choices) +
      geom_smooth(method = lm, se = CI_interval, fullrange = fullrange_option,
                  show.legend = FALSE,
                  aes(fill = df_to_use()[[input$scatter_strata_choices]]))

  } else if (input$scatter_strata_on) {
    numlev   <- seq(length(unique(df_to_use()[[input$scatter_strata_choices]])))
    dot_cols <- unique(eval(parse(text = paste0("c(", paste0("input$col",     numlev, collapse=", "), ")"))))
    dot_style <- as.numeric(eval(parse(text = paste0("c(", paste0("input$dottype", numlev, collapse=", "), ")"))))
    dot_size  <- as.numeric(eval(parse(text = paste0("c(", paste0("input$dotsize",  numlev, collapse=", "), ")"))))

    g_scatter <- ggplot(df_to_use(),
                        aes(x = df_to_use()[[input$scatter_xcol]],
                            y = df_to_use()[[input$scatter_ycol]])) +
      geom_point(aes(color = df_to_use()[[input$scatter_strata_choices]],
                     shape = df_to_use()[[input$scatter_strata_choices]],
                     size  = df_to_use()[[input$scatter_strata_choices]])) +
      scale_color_manual(name = input$scatter_legend_title, values = dot_cols) +
      scale_shape_manual(name = input$scatter_legend_title, values = dot_style) +
      scale_size_manual(name  = input$scatter_legend_title, values = dot_size) +
      labs(col = input$scatter_strata_choices)

    # APA mode: force shape differentiation on groups
    if (!is.null(input$scatter_pub_style) && input$scatter_pub_style == "apa") {
      lev    <- sort(unique(as.character(df_to_use()[[input$scatter_strata_choices]])))
      shapes <- c(16, 17, 15, 3, 7, 8)[seq_along(lev)]
      g_scatter <- g_scatter + scale_shape_manual(values = shapes)
    }

  } else if (input$scatter_regression_checkbox) {
    CI_interval <- isTRUE(input$scatter_regression_CI_interval_checkbox)
    formula     <- df_to_use()[[input$scatter_ycol]] ~ df_to_use()[[input$scatter_xcol]]

    g_scatter <- ggplot(df_to_use(),
                        aes(x = df_to_use()[[input$scatter_xcol]],
                            y = df_to_use()[[input$scatter_ycol]])) +
      geom_point(size  = input$scatter_dot_size,
                 color = input$scatter_dot_color,
                 shape = as.numeric(input$scatter_dot_shape))

    if (input$scatter_regression_LoessMethod) {
      g_scatter <- g_scatter +
        geom_smooth(se       = CI_interval,
                    linetype = input$scatter_regression_lineType,
                    color    = input$scatter_regression_lineColor,
                    size     = input$scatter_regression_linesize)
    } else {
      g_scatter <- g_scatter +
        geom_smooth(method   = "lm",
                    se       = CI_interval,
                    linetype = input$scatter_regression_lineType,
                    color    = input$scatter_regression_lineColor,
                    size     = input$scatter_regression_linesize)
    }

    if (input$scatter_regression_equationDisplay) {
      if (input$scatter_regression_customPosition_choice == "Relative") {
        reg_x <- input$scatter_regression_relative_x
        reg_y <- input$scatter_regression_relative_y
      } else {
        reg_x <- as.numeric(input$scatter_regression_numerical_x)
        reg_y <- as.numeric(input$scatter_regression_numerical_y)
      }
      reg_size <- switch(input$scatter_regression_equation_size,
                         "Small" = 5, "Large" = 10, 7.5)

      g_scatter <- g_scatter +
        stat_regline_equation(
          aes(label = paste0("atop(", ..eq.label.., ",", ..rr.label.., ")")),
          formula      = formula,
          size         = reg_size,
          label.y.npc  = reg_y,
          label.x.npc  = reg_x
        )
    }

  } else {
    g_scatter <- ggplot(df_to_use(),
                        aes(x = df_to_use()[[input$scatter_xcol]],
                            y = df_to_use()[[input$scatter_ycol]])) +
      geom_point(size  = input$scatter_dot_size,
                 color = input$scatter_dot_color,
                 shape = as.numeric(input$scatter_dot_shape))
  }

  # Custom background
  if (isTRUE(input$scatter_panel_colorPicker_checkbox)) {
    g_scatter <- g_scatter +
      theme(panel.background = element_rect(fill = input$scatter_panel_colorPicker))
  }

  # Custom axis limits
  if (isTRUE(input$scatter_axis_confirm)) {
    g_scatter <- g_scatter +
      scale_x_continuous(limits = c(input$scatter_xaxis_min, input$scatter_xaxis_max),
                         breaks = seq(input$scatter_xaxis_min, input$scatter_xaxis_max, input$scatter_xstep)) +
      scale_y_continuous(limits = c(input$scatter_yaxis_min, input$scatter_yaxis_max),
                         breaks = seq(input$scatter_yaxis_min, input$scatter_yaxis_max, input$scatter_ystep))
  }

  # Labels, publication theme, typography
  g_scatter <- g_scatter +
    labs(title = input$scatter_title,
         x     = input$scatter_xlabel,
         y     = input$scatter_ylabel)

  g_scatter <- apply_pub_layers(g_scatter, scatter_pub_layers())

  g_scatter <- g_scatter +
    theme(plot.title   = element_text(hjust = input$scatter_title_location,
                                      size  = input$scatter_title_text_size),
          legend.position = input$scatter_legend_position,
          axis.title.x = element_text(hjust = input$scatter_xtitle_location,
                                      size  = input$scatter_x_axis_title_size),
          axis.title.y = element_text(hjust = input$scatter_ytitle_location,
                                      size  = input$scatter_y_axis_title_size),
          axis.text.x  = element_text(size  = input$scatter_x_axis_text_size),
          axis.text.y  = element_text(size  = input$scatter_y_axis_text_size))

  if (isTRUE(input$scatter_log_x)) g_scatter <- g_scatter + scale_x_log10()
  if (isTRUE(input$scatter_log_y)) g_scatter <- g_scatter + scale_y_log10()

  g_scatter
}

output$ScatterPlot <- renderPlot({
  tryCatch(
    { plotScatterInput() },
    error = function(e) {
      message("ScatterPlot error: ", conditionMessage(e))
      ggplot() + theme_void() +
        annotate("text", x = 0.5, y = 0.5, label = conditionMessage(e),
                 color = "grey50", size = 4, hjust = 0.5)
    }
  )
})

output$downloadScatter <- downloadHandler(
  filename = function() {
    paste0(input$scatter_download_title, input$scatter_download_radiobuttons)
  },
  content = function(file) {
    ggsave(file, plotScatterInput())
  }
)
