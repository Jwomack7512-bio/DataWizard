#__________________________________________________________________________________________________________
# GALLERY SERVER — save / view / restore plots from any plot type
#__________________________________________________________________________________________________________

`%||%` <- function(a, b) if (!is.null(a)) a else b

# ── Shared pub-style builder (pure, no input$* access) ───────────────────────
build_pub_layers_from_style <- function(style) {
  style <- style %||% "default"
  base <- switch(style,
    "default" = theme_gray(),
    "minimal" = theme_minimal(),
    "classic" = theme_classic(),
    "pubr"    = ggpubr::theme_pubr(),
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

blank_gallery_plot <- function(msg = "No plot data") {
  ggplot() + theme_void() +
    annotate("text", x = 0.5, y = 0.5, label = msg,
             color = "grey50", size = 5, hjust = 0.5)
}

apply_theme_typography <- function(g, s, prefix) {
  g + theme(
    plot.title   = element_text(hjust = s[[paste0(prefix, "_title_location")]]  %||% 0.5,
                                size  = s[[paste0(prefix, "_title_text_size")]] %||% 22),
    legend.position = s[[paste0(prefix, "_legend_position")]] %||% "right",
    axis.title.x = element_text(hjust = s[[paste0(prefix, "_xtitle_location")]]      %||% 0.5,
                                size  = s[[paste0(prefix, "_x_axis_title_size")]] %||% 12),
    axis.title.y = element_text(hjust = s[[paste0(prefix, "_ytitle_location")]]      %||% 0.5,
                                size  = s[[paste0(prefix, "_y_axis_title_size")]] %||% 12),
    axis.text.x  = element_text(size  = s[[paste0(prefix, "_x_axis_text_size")]] %||% 10),
    axis.text.y  = element_text(size  = s[[paste0(prefix, "_y_axis_text_size")]] %||% 10)
  )
}

# ─────────────────────────────────────────────────────────────────────────────
# Settings capture functions  (reactive — reads from input$*)
# ─────────────────────────────────────────────────────────────────────────────

capture_scatter_settings <- function() {
  ids <- c("scatter_xcol", "scatter_ycol", "scatter_pub_style",
           "scatter_dot_size", "scatter_dot_shape", "scatter_dot_color",
           "scatter_title", "scatter_xlabel", "scatter_ylabel",
           "scatter_axis_confirm", "scatter_xaxis_min", "scatter_xaxis_max",
           "scatter_xstep", "scatter_yaxis_min", "scatter_yaxis_max", "scatter_ystep",
           "scatter_log_x", "scatter_log_y",
           "scatter_title_text_size", "scatter_x_axis_title_size", "scatter_y_axis_title_size",
           "scatter_x_axis_text_size", "scatter_y_axis_text_size",
           "scatter_title_location", "scatter_xtitle_location", "scatter_ytitle_location",
           "scatter_legend_position", "scatter_legend_title",
           "scatter_strata_on", "scatter_strata_choices",
           "scatter_regression_checkbox", "scatter_regression_LoessMethod",
           "scatter_regression_CI_interval_checkbox",
           "scatter_regression_CI_interval_checkbox_strata",
           "scatter_regression_lineType", "scatter_regression_lineColor",
           "scatter_regression_linesize", "scatter_regression_strata_fullrange",
           "scatter_panel_colorPicker_checkbox", "scatter_panel_colorPicker")
  s <- setNames(lapply(ids, function(id) input[[id]]), ids)
  if (isTRUE(input$scatter_strata_on) &&
      nchar(trimws(input$scatter_strata_choices %||% "")) > 0) {
    df <- isolate(df_to_use())
    if (!is.null(df) && (input$scatter_strata_choices %in% names(df))) {
      n         <- length(unique(df[[input$scatter_strata_choices]]))
      cols_raw  <- lapply(seq_len(n), function(i) input[[paste0("col",     i)]])
      types_raw <- lapply(seq_len(n), function(i) input[[paste0("dottype", i)]])
      sizes_raw <- lapply(seq_len(n), function(i) input[[paste0("dotsize",  i)]])
      s$dynamic_strata <- list(
        cols     = if (any(vapply(cols_raw,  is.null, logical(1)))) as.list(gg_fill_hue(n)) else cols_raw,
        dottypes = if (any(vapply(types_raw, is.null, logical(1)))) as.list(rep("16", n))   else types_raw,
        dotsizes = if (any(vapply(sizes_raw, is.null, logical(1)))) as.list(rep("3",  n))   else sizes_raw
      )
    }
  }
  s
}

capture_boxplot_settings <- function() {
  ids <- c("boxplot_single_or_group", "boxplot_single_var", "boxplot_var", "boxplot_factor_var",
           "boxplot_width", "boxplot_strata_alpha", "boxplot_convert_to_numeric",
           "boxplot_notched", "boxplot_plot_flip", "boxplot_plot_mean_points",
           "boxplot_plot_dotplot", "boxplot_plot_dotplot_size", "boxplot_plot_jitterplot",
           "boxplot_multi_varwidth",
           "boxplot_show_significance", "boxplot_sig_test", "boxplot_sig_label",
           "box_single_color_fill", "box_single_color_outline",
           "boxplot_pub_style", "boxplot_legend_position", "boxplot_legend_title",
           "boxplot_panel_colorPicker_checkbox", "boxplot_panel_colorPicker",
           "boxplot_title", "boxplot_xlabel", "boxplot_ylabel",
           "boxplot_title_text_size", "boxplot_x_axis_title_size", "boxplot_y_axis_title_size",
           "boxplot_x_axis_text_size", "boxplot_y_axis_text_size",
           "boxplot_title_location", "boxplot_xtitle_location", "boxplot_ytitle_location",
           "boxplot_yaxis_min", "boxplot_yaxis_max", "boxplot_axis_confirm",
           "boxplot_log_x", "boxplot_log_y")
  s <- setNames(lapply(ids, function(id) input[[id]]), ids)
  if (identical(input$boxplot_single_or_group, "group") &&
      nchar(trimws(input$boxplot_factor_var %||% "")) > 0) {
    df <- isolate(df_to_use())
    if (!is.null(df) && (input$boxplot_factor_var %in% names(df))) {
      lev <- sort(unique(gsub(" ", "_", df[[input$boxplot_factor_var]])))
      n   <- length(lev)
      cr  <- lapply(seq_len(n), function(i) input[[paste0("cols_boxplot",      i)]])
      cfr <- lapply(seq_len(n), function(i) input[[paste0("cols_boxplot_fill", i)]])
      s$dynamic_cols      <- if (any(vapply(cr,  is.null, logical(1)))) rep("black",       n) else unlist(cr)
      s$dynamic_cols_fill <- if (any(vapply(cfr, is.null, logical(1)))) gg_fill_hue(n)        else unlist(cfr)
    }
  }
  s
}

capture_violin_settings <- function() {
  ids <- c("violinplot_single_or_group", "violin_single_var", "violin_var", "violin_factor_var",
           "violin_width", "violin_strata_alpha",
           "violin_plot_trim", "violin_plot_flip", "violin_plot_mean_points",
           "violin_plot_median_points", "violin_plot_boxplot", "violin_plot_mean_bar",
           "violin_plot_dotplot", "violin_plot_dotplot_size", "violin_plot_jitterplot",
           "violin_show_significance", "violin_sig_test", "violin_sig_label",
           "violin_single_color_fill", "violin_single_color_outline",
           "violin_pub_style", "violin_legend_position", "violinplot_legend_title",
           "violin_panel_colorPicker_checkbox", "violin_panel_colorPicker",
           "violin_title", "violin_xlabel", "violin_ylabel",
           "violin_title_text_size", "violin_x_axis_title_size", "violin_y_axis_title_size",
           "violin_x_axis_text_size", "violin_y_axis_text_size",
           "violin_title_location", "violin_xtitle_location", "violin_ytitle_location",
           "violin_yaxis_min", "violin_yaxis_max", "violin_axis_confirm",
           "violin_log_x", "violin_log_y")
  s <- setNames(lapply(ids, function(id) input[[id]]), ids)
  if (identical(input$violinplot_single_or_group, "group") &&
      nchar(trimws(input$violin_factor_var %||% "")) > 0) {
    df <- isolate(df_to_use())
    if (!is.null(df) && (input$violin_factor_var %in% names(df))) {
      lev <- sort(unique(gsub(" ", "_", df[[input$violin_factor_var]])))
      n   <- length(lev)
      cr  <- lapply(seq_len(n), function(i) input[[paste0("cols_violin",      i)]])
      cfr <- lapply(seq_len(n), function(i) input[[paste0("cols_violin_fill", i)]])
      s$dynamic_cols      <- if (any(vapply(cr,  is.null, logical(1)))) rep("black",       n) else unlist(cr)
      s$dynamic_cols_fill <- if (any(vapply(cfr, is.null, logical(1)))) gg_fill_hue(n)        else unlist(cfr)
    }
  }
  s
}

capture_histogram_settings <- function() {
  ids <- c("histogram_var", "histogram_bins", "histogram_binwidth", "histogram_bin_choice",
           "histogram_color", "histogram_fill", "histogram_linetype",
           "histogram_strata_on", "histogram_strata_choices",
           "histogram_strate_alpha", "histogram_strata_overlap_position",
           "histogram_add_density_plot", "histogram_density_plot_alpha",
           "histogram_density_plot_color", "histogram_mean_line",
           "histogram_pub_style", "histogram_legend_position", "histogram_legend_title",
           "histogram_panel_colorPicker_checkbox", "histogram_panel_colorPicker",
           "histogram_title", "histogram_xlabel", "histogram_ylabel",
           "histogram_title_text_size", "histogram_x_axis_title_size", "histogram_y_axis_title_size",
           "histogram_x_axis_text_size", "histogram_y_axis_text_size",
           "histogram_title_location", "histogram_xtitle_location", "histogram_ytitle_location",
           "histogram_yaxis_min", "histogram_yaxis_max", "histogram_axis_confirm",
           "histogram_log_x", "histogram_log_y")
  s <- setNames(lapply(ids, function(id) input[[id]]), ids)
  if (isTRUE(input$histogram_strata_on) &&
      nchar(trimws(input$histogram_strata_choices %||% "")) > 0) {
    df <- isolate(df_to_use())
    if (!is.null(df) && (input$histogram_strata_choices %in% names(df))) {
      lev <- sort(unique(gsub(" ", "_", df[[input$histogram_strata_choices]])))
      n   <- length(lev)
      clr <- lapply(seq_len(n), function(i) input[[paste0("cols_line_hist", i)]])
      cfr <- lapply(seq_len(n), function(i) input[[paste0("cols_fill_hist", i)]])
      s$dynamic_line_cols <- if (any(vapply(clr, is.null, logical(1)))) gg_fill_hue(n) else unlist(clr)
      s$dynamic_fill_cols <- if (any(vapply(cfr, is.null, logical(1)))) gg_fill_hue(n) else unlist(cfr)
    }
  }
  s
}

capture_lineplot_settings <- function() {
  ids <- c("lineplot_xvar", "lineplot_yvar",
           "line_axis_confirm", "line_title", "line_xlabel", "line_ylabel",
           "line_xaxis_min", "line_xaxis_max", "line_xstep",
           "line_yaxis_min", "line_yaxis_max", "line_ystep",
           "line_log_x", "line_log_y", "line_size_options", "line_show_dots",
           "line_pub_style", "line_panel_colorPicker_checkbox", "line_panel_colorPicker",
           "line_legend_position", "line_legend_title",
           "line_title_text_size", "line_x_axis_title_size", "line_y_axis_title_size",
           "line_x_axis_text_size", "line_y_axis_text_size",
           "line_title_location", "line_xtitle_location", "line_ytitle_location")
  s <- setNames(lapply(ids, function(id) input[[id]]), ids)
  if (!is.null(input$lineplot_yvar) && length(input$lineplot_yvar) > 0) {
    df <- isolate(df_to_use())
    if (!is.null(df)) {
      tryCatch({
        gd  <- gather(select(df, input$lineplot_xvar, input$lineplot_yvar),
                      Variable, Value, -one_of(input$lineplot_xvar))
        lev <- sort(unique(gsub(" ", "_", gd$Variable)))
        n   <- length(lev)
        cr  <- lapply(seq_len(n), function(i) input[[paste0("cols_line",  i)]])
        tr  <- lapply(seq_len(n), function(i) input[[paste0("line_type",  i)]])
        s$dynamic_cols  <- if (any(vapply(cr, is.null, logical(1)))) gg_fill_hue(n)   else unlist(cr)
        s$dynamic_types <- if (any(vapply(tr, is.null, logical(1)))) rep("solid", n)  else unlist(tr)
      }, error = function(e) NULL)
    }
  }
  s
}

capture_barplot_settings <- function() {
  ids <- c("barplot_single_or_group", "barplot_count_var", "barplot_var", "barplot_factor_var",
           "barplot_factor_fill",
           "barplot_plot_flip", "barplot_bar_width",
           "barplot_show_labels", "barplot_show_labels_inside",
           "barplot_stacked_or_dodge", "barplot_multi_show_values_inside",
           "barplot_multi_facet", "barplot_multi_facet_options",
           "barplot_error_bars", "barplot_error_type", "barplot_errorbar_width",
           "barplot_show_significance", "barplot_sig_test", "barplot_sig_label",
           "bar_count_color_fill", "bar_count_color_outline",
           "bar_single_color_fill", "bar_single_color_outline",
           "barplot_pub_style", "barplot_legend_position", "barplot_legend_title",
           "barplot_panel_colorPicker_checkbox", "barplot_panel_colorPicker",
           "barplot_title", "barplot_xlabel", "barplot_ylabel",
           "barplot_title_text_size", "barplot_x_axis_title_size", "barplot_y_axis_title_size",
           "barplot_x_axis_text_size", "barplot_y_axis_text_size",
           "barplot_title_location", "barplot_xtitle_location", "barplot_ytitle_location",
           "barplot_yaxis_min", "barplot_yaxis_max", "barplot_axis_confirm",
           "barplot_log_x", "barplot_log_y")
  s <- setNames(lapply(ids, function(id) input[[id]]), ids)
  if (identical(input$barplot_single_or_group, "Multi Group") &&
      nchar(trimws(input$barplot_factor_fill %||% "")) > 0) {
    df <- isolate(df_to_use())
    if (!is.null(df) && (input$barplot_factor_fill %in% names(df))) {
      lev <- sort(unique(gsub(" ", "_", df[[input$barplot_factor_fill]])))
      n   <- length(lev)
      cr  <- lapply(seq_len(n), function(i) input[[paste0("cols_barplot",      i)]])
      cfr <- lapply(seq_len(n), function(i) input[[paste0("cols_barplot_fill", i)]])
      s$dynamic_cols      <- if (any(vapply(cr,  is.null, logical(1)))) rep("black",  n) else unlist(cr)
      s$dynamic_cols_fill <- if (any(vapply(cfr, is.null, logical(1)))) gg_fill_hue(n)   else unlist(cfr)
    }
  }
  s
}

# ─────────────────────────────────────────────────────────────────────────────
# Build plot functions  (pure — reads from s list, NOT from input$*)
# ─────────────────────────────────────────────────────────────────────────────

build_scatter_plot_from_settings <- function(s, df) {
  if (is.null(df)) return(blank_gallery_plot("No data loaded"))
  xcol <- s$scatter_xcol %||% ""; ycol <- s$scatter_ycol %||% ""
  if (nchar(xcol) == 0 || nchar(ycol) == 0) return(blank_gallery_plot("Variables not set"))
  if (!all(c(xcol, ycol) %in% names(df)))   return(blank_gallery_plot("Column not found in data"))

  strata_on <- isTRUE(s$scatter_strata_on) &&
    nchar(trimws(s$scatter_strata_choices %||% "")) > 0 &&
    (s$scatter_strata_choices %in% names(df))

  if (strata_on) {
    dyn       <- s$dynamic_strata
    n         <- length(unique(df[[s$scatter_strata_choices]]))
    dot_cols  <- if (!is.null(dyn$cols))     unlist(dyn$cols)              else gg_fill_hue(n)
    dot_style <- if (!is.null(dyn$dottypes)) as.numeric(unlist(dyn$dottypes)) else rep(16, n)
    dot_size  <- if (!is.null(dyn$dotsizes)) as.numeric(unlist(dyn$dotsizes)) else rep(3,  n)
    g <- ggplot(df, aes(x = df[[xcol]], y = df[[ycol]],
                        color = df[[s$scatter_strata_choices]],
                        shape = df[[s$scatter_strata_choices]])) +
      geom_point(aes(color = df[[s$scatter_strata_choices]],
                     shape = df[[s$scatter_strata_choices]],
                     size  = df[[s$scatter_strata_choices]])) +
      scale_color_manual(name = s$scatter_legend_title %||% "", values = dot_cols) +
      scale_shape_manual(name = s$scatter_legend_title %||% "", values = dot_style) +
      scale_size_manual(name  = s$scatter_legend_title %||% "", values = dot_size)
    if (isTRUE(s$scatter_regression_checkbox))
      g <- g + geom_smooth(method = lm,
                            se          = isTRUE(s$scatter_regression_CI_interval_checkbox_strata),
                            fullrange   = isTRUE(s$scatter_regression_strata_fullrange),
                            show.legend = FALSE,
                            aes(fill = df[[s$scatter_strata_choices]]))
  } else if (isTRUE(s$scatter_regression_checkbox)) {
    sm_method <- if (isTRUE(s$scatter_regression_LoessMethod)) NULL else "lm"
    g <- ggplot(df, aes(x = df[[xcol]], y = df[[ycol]])) +
      geom_point(size  = s$scatter_dot_size  %||% 3,
                 color = s$scatter_dot_color %||% "black",
                 shape = as.numeric(s$scatter_dot_shape %||% 16)) +
      geom_smooth(method   = sm_method,
                  se       = isTRUE(s$scatter_regression_CI_interval_checkbox),
                  linetype = s$scatter_regression_lineType  %||% "solid",
                  color    = s$scatter_regression_lineColor %||% "blue",
                  size     = s$scatter_regression_linesize  %||% 1)
  } else {
    g <- ggplot(df, aes(x = df[[xcol]], y = df[[ycol]])) +
      geom_point(size  = s$scatter_dot_size  %||% 3,
                 color = s$scatter_dot_color %||% "black",
                 shape = as.numeric(s$scatter_dot_shape %||% 16))
  }

  if (isTRUE(s$scatter_panel_colorPicker_checkbox))
    g <- g + theme(panel.background = element_rect(fill = s$scatter_panel_colorPicker %||% "white"))
  if (isTRUE(s$scatter_axis_confirm))
    g <- g +
      scale_x_continuous(limits = c(s$scatter_xaxis_min, s$scatter_xaxis_max),
                         breaks = seq(s$scatter_xaxis_min, s$scatter_xaxis_max, s$scatter_xstep)) +
      scale_y_continuous(limits = c(s$scatter_yaxis_min, s$scatter_yaxis_max),
                         breaks = seq(s$scatter_yaxis_min, s$scatter_yaxis_max, s$scatter_ystep))
  g <- g + labs(title = s$scatter_title %||% "", x = s$scatter_xlabel %||% xcol, y = s$scatter_ylabel %||% ycol)
  g <- apply_pub_layers(g, build_pub_layers_from_style(s$scatter_pub_style))
  g <- apply_theme_typography(g, s, "scatter")
  if (isTRUE(s$scatter_log_x)) g <- g + scale_x_log10()
  if (isTRUE(s$scatter_log_y)) g <- g + scale_y_log10()
  g
}

build_boxplot_plot_from_settings <- function(s, df) {
  if (is.null(df)) return(blank_gallery_plot("No data loaded"))
  mode <- s$boxplot_single_or_group %||% "single"

  if (mode == "single") {
    v <- s$boxplot_single_var %||% ""
    if (nchar(v) == 0 || !v %in% names(df)) return(blank_gallery_plot("Column not found"))
    col_to_plot <- df[[v]]
    if (isTRUE(s$boxplot_convert_to_numeric)) col_to_plot <- as.numeric(col_to_plot)
    g <- ggplot(df, aes(x = "", y = col_to_plot)) +
      geom_boxplot(notch  = isTRUE(s$boxplot_notched),
                   color  = s$box_single_color_outline %||% "black",
                   fill   = s$box_single_color_fill    %||% "white",
                   alpha  = s$boxplot_strata_alpha %||% 1,
                   width  = s$boxplot_width %||% 0.5)
  } else {
    yv <- s$boxplot_var %||% ""; xv <- s$boxplot_factor_var %||% ""
    if (nchar(yv) == 0 || nchar(xv) == 0 || !yv %in% names(df) || !xv %in% names(df))
      return(blank_gallery_plot("Column not found"))
    lev       <- sort(unique(gsub(" ", "_", df[[xv]])))
    n         <- length(lev)
    cols      <- s$dynamic_cols      %||% rep("black", n)
    cols_fill <- s$dynamic_cols_fill %||% gg_fill_hue(n)
    g <- ggplot(df, aes(x = df[[xv]], y = df[[yv]],
                        color = df[[xv]], fill = df[[xv]])) +
      geom_boxplot(notch    = isTRUE(s$boxplot_notched),
                   aes(group = df[[xv]]),
                   alpha    = s$boxplot_strata_alpha %||% 1,
                   varwidth = isTRUE(s$boxplot_multi_varwidth),
                   width    = s$boxplot_width %||% 0.5) +
      scale_color_manual(name = s$boxplot_legend_title %||% "", values = cols) +
      scale_fill_manual(name  = s$boxplot_legend_title %||% "", values = cols_fill)
  }

  if (isTRUE(s$boxplot_plot_flip))        g <- g + coord_flip()
  if (isTRUE(s$boxplot_plot_mean_points)) g <- g + stat_summary(fun = mean, geom = "point", shape = 23, size = 4)
  if (isTRUE(s$boxplot_plot_dotplot))
    g <- g + geom_dotplot(binaxis = "y", stackdir = "center", dotsize = s$boxplot_plot_dotplot_size %||% 1)
  if (isTRUE(s$boxplot_plot_jitterplot))  g <- g + geom_jitter(shape = 16, position = position_jitter(0.2))
  if (isTRUE(s$boxplot_show_significance) && mode == "group")
    g <- g + stat_compare_means(method = s$boxplot_sig_test %||% "wilcox.test",
                                 label  = s$boxplot_sig_label %||% "p.signif")

  g <- g + labs(title = s$boxplot_title %||% "", x = s$boxplot_xlabel %||% "", y = s$boxplot_ylabel %||% "")
  g <- apply_pub_layers(g, build_pub_layers_from_style(s$boxplot_pub_style))
  if (isTRUE(s$boxplot_panel_colorPicker_checkbox))
    g <- g + theme(panel.background = element_rect(fill = s$boxplot_panel_colorPicker %||% "white"))
  g <- apply_theme_typography(g, s, "boxplot")
  if (isTRUE(s$boxplot_axis_confirm))
    g <- g + coord_cartesian(ylim = c(s$boxplot_yaxis_min, s$boxplot_yaxis_max))
  if (isTRUE(s$boxplot_log_x)) g <- g + scale_x_log10()
  if (isTRUE(s$boxplot_log_y)) g <- g + scale_y_log10()
  g
}

build_violin_plot_from_settings <- function(s, df) {
  if (is.null(df)) return(blank_gallery_plot("No data loaded"))
  mode <- s$violinplot_single_or_group %||% "single"

  if (mode == "single") {
    v <- s$violin_single_var %||% ""
    if (nchar(v) == 0 || !v %in% names(df)) return(blank_gallery_plot("Column not found"))
    g <- ggplot(df, aes(x = "", y = df[[v]])) +
      geom_violin(trim  = isTRUE(s$violin_plot_trim),
                  color = s$violin_single_color_outline %||% "black",
                  fill  = s$violin_single_color_fill    %||% "white",
                  alpha = s$violin_strata_alpha %||% 1,
                  width = s$violin_width %||% 0.5)
  } else {
    yv <- s$violin_var %||% ""; xv <- s$violin_factor_var %||% ""
    if (nchar(yv) == 0 || nchar(xv) == 0 || !yv %in% names(df) || !xv %in% names(df))
      return(blank_gallery_plot("Column not found"))
    lev       <- sort(unique(gsub(" ", "_", df[[xv]])))
    n         <- length(lev)
    cols      <- s$dynamic_cols      %||% rep("black", n)
    cols_fill <- s$dynamic_cols_fill %||% gg_fill_hue(n)
    g <- ggplot(df, aes(x = df[[xv]], y = df[[yv]],
                        color = df[[xv]], fill = df[[xv]])) +
      geom_violin(trim  = isTRUE(s$violin_plot_trim),
                  alpha = s$violin_strata_alpha %||% 1,
                  width = s$violin_width %||% 0.5) +
      scale_color_manual(name = s$violinplot_legend_title %||% "", values = cols) +
      scale_fill_manual(name  = s$violinplot_legend_title %||% "", values = cols_fill)
  }

  if (isTRUE(s$violin_plot_mean_points))
    g <- g + stat_summary(fun = mean, geom = "point", shape = 23, size = 2)
  if (isTRUE(s$violin_plot_median_points))
    g <- g + stat_summary(fun = median, geom = "point", shape = 24, size = 2)
  if (isTRUE(s$violin_plot_boxplot))  g <- g + geom_boxplot(width = 0.1)
  if (isTRUE(s$violin_plot_mean_bar))
    g <- g + stat_summary(fun.data = mean_sdl, mult = 1, geom = "pointrange", color = "red")
  if (isTRUE(s$violin_plot_dotplot))
    g <- g + geom_dotplot(binaxis = "y", stackdir = "center", dotsize = s$violin_plot_dotplot_size %||% 1)
  if (isTRUE(s$violin_plot_jitterplot)) g <- g + geom_jitter(shape = 16, position = position_jitter(0.2))
  if (isTRUE(s$violin_plot_flip))       g <- g + coord_flip()
  if (isTRUE(s$violin_show_significance) && mode == "group")
    g <- g + stat_compare_means(method = s$violin_sig_test %||% "wilcox.test",
                                 label  = s$violin_sig_label %||% "p.signif")

  g <- g + labs(title = s$violin_title %||% "", x = s$violin_xlabel %||% "", y = s$violin_ylabel %||% "")
  g <- apply_pub_layers(g, build_pub_layers_from_style(s$violin_pub_style))
  if (isTRUE(s$violin_panel_colorPicker_checkbox))
    g <- g + theme(panel.background = element_rect(fill = s$violin_panel_colorPicker %||% "white"))
  g <- apply_theme_typography(g, s, "violin")
  if (isTRUE(s$violin_axis_confirm))
    g <- g + coord_cartesian(ylim = c(s$violin_yaxis_min, s$violin_yaxis_max))
  if (isTRUE(s$violin_log_x)) g <- g + scale_x_log10()
  if (isTRUE(s$violin_log_y)) g <- g + scale_y_log10()
  g
}

build_histogram_plot_from_settings <- function(s, df) {
  if (is.null(df)) return(blank_gallery_plot("No data loaded"))
  v <- s$histogram_var %||% ""
  if (nchar(v) == 0 || !v %in% names(df)) return(blank_gallery_plot("Column not found"))

  use_binwidth <- identical(s$histogram_bin_choice, "Numerical Width of Bins")
  density_on   <- isTRUE(s$histogram_add_density_plot)
  strata_on    <- isTRUE(s$histogram_strata_on) &&
    nchar(trimws(s$histogram_strata_choices %||% "")) > 0 &&
    (s$histogram_strata_choices %in% names(df))

  if (!strata_on) {
    if (use_binwidth) {
      g <- ggplot(df, aes(x = df[[v]])) +
        geom_histogram(binwidth = as.numeric(s$histogram_binwidth %||% 1),
                       color    = s$histogram_color    %||% "black",
                       fill     = s$histogram_fill     %||% "white",
                       linetype = s$histogram_linetype %||% "solid",
                       aes(y    = if (density_on) ..density.. else ..count..))
    } else {
      g <- ggplot(df, aes(x = df[[v]])) +
        geom_histogram(bins     = s$histogram_bins %||% 10,
                       color    = s$histogram_color    %||% "black",
                       fill     = s$histogram_fill     %||% "white",
                       linetype = s$histogram_linetype %||% "solid",
                       aes(y    = if (density_on) ..density.. else ..count..))
    }
    if (density_on)
      g <- g + geom_density(alpha = s$histogram_density_plot_alpha %||% 0.2,
                             fill  = s$histogram_density_plot_color %||% "red")
    if (isTRUE(s$histogram_mean_line))
      g <- g + geom_vline(aes(xintercept = mean(df[[v]])),
                          color = "blue", linetype = "dashed", size = 1)
  } else {
    n   <- length(unique(df[[s$histogram_strata_choices]]))
    lcs <- s$dynamic_line_cols %||% gg_fill_hue(n)
    fcs <- s$dynamic_fill_cols %||% gg_fill_hue(n)
    if (use_binwidth) {
      g <- ggplot(df, aes(x = df[[v]],
                          color = df[[s$histogram_strata_choices]],
                          fill  = df[[s$histogram_strata_choices]])) +
        geom_histogram(binwidth = as.numeric(s$histogram_binwidth %||% 1),
                       linetype = s$histogram_linetype %||% "solid",
                       alpha    = s$histogram_strate_alpha %||% 0.5,
                       position = s$histogram_strata_overlap_position %||% "stack",
                       aes(y    = if (density_on) ..density.. else ..count..))
    } else {
      g <- ggplot(df, aes(x = df[[v]],
                          color = df[[s$histogram_strata_choices]],
                          fill  = df[[s$histogram_strata_choices]])) +
        geom_histogram(bins     = s$histogram_bins %||% 10,
                       linetype = s$histogram_linetype %||% "solid",
                       alpha    = s$histogram_strate_alpha %||% 0.5,
                       position = s$histogram_strata_overlap_position %||% "stack",
                       aes(y    = if (density_on) ..density.. else ..count..))
    }
    g <- g +
      scale_color_manual(name = s$histogram_legend_title %||% "", values = lcs) +
      scale_fill_manual(name  = s$histogram_legend_title %||% "", values = fcs)
  }

  g <- g + labs(title = s$histogram_title %||% "",
                x     = s$histogram_xlabel %||% v,
                y     = s$histogram_ylabel %||% if (density_on) "Density" else "Count")
  g <- apply_pub_layers(g, build_pub_layers_from_style(s$histogram_pub_style))
  if (isTRUE(s$histogram_panel_colorPicker_checkbox))
    g <- g + theme(panel.background = element_rect(fill = s$histogram_panel_colorPicker %||% "white"))
  g <- apply_theme_typography(g, s, "histogram")
  if (isTRUE(s$histogram_axis_confirm))
    g <- g + coord_cartesian(ylim = c(s$histogram_yaxis_min, s$histogram_yaxis_max))
  if (isTRUE(s$histogram_log_x)) g <- g + scale_x_log10()
  if (isTRUE(s$histogram_log_y)) g <- g + scale_y_log10()
  g
}

build_lineplot_plot_from_settings <- function(s, df) {
  if (is.null(df)) return(blank_gallery_plot("No data loaded"))
  xv  <- s$lineplot_xvar %||% ""
  yvs <- s$lineplot_yvar
  if (nchar(xv) == 0 || is.null(yvs) || length(yvs) == 0)
    return(blank_gallery_plot("Variables not set"))
  if (!all(c(xv, yvs) %in% names(df))) return(blank_gallery_plot("Column not found"))

  tryCatch({
    gd    <- gather(select(df, xv, yvs), Variable, Value, -one_of(xv))
    lev   <- sort(unique(gsub(" ", "_", gd$Variable)))
    n     <- length(lev)
    cols  <- s$dynamic_cols  %||% gg_fill_hue(n)
    types <- s$dynamic_types %||% rep("solid", n)

    g <- ggplot(gd, aes(x = gd[[1]], y = Value, color = Variable)) +
      geom_line(aes(linetype = Variable), size = s$line_size_options %||% 1) +
      scale_color_manual(name    = s$line_legend_title %||% "", values = cols) +
      scale_linetype_manual(name = s$line_legend_title %||% "", values = types)

    if (isTRUE(s$line_show_dots)) g <- g + geom_point()

    if (isTRUE(s$line_axis_confirm))
      g <- g +
        scale_x_continuous(limits = c(s$line_xaxis_min, s$line_xaxis_max),
                           breaks = seq(s$line_xaxis_min, s$line_xaxis_max, s$line_xstep)) +
        scale_y_continuous(limits = c(s$line_yaxis_min, s$line_yaxis_max),
                           breaks = seq(s$line_yaxis_min, s$line_yaxis_max, s$line_ystep))

    g <- g + labs(title = s$line_title %||% "", x = s$line_xlabel %||% xv, y = s$line_ylabel %||% "Values")
    g <- apply_pub_layers(g, build_pub_layers_from_style(s$line_pub_style))
    if (isTRUE(s$line_panel_colorPicker_checkbox))
      g <- g + theme(panel.background = element_rect(fill = s$line_panel_colorPicker %||% "white"))
    g <- apply_theme_typography(g, s, "line")
    if (isTRUE(s$line_log_x)) g <- g + scale_x_log10()
    if (isTRUE(s$line_log_y)) g <- g + scale_y_log10()
    g
  }, error = function(e2) blank_gallery_plot(conditionMessage(e2)))
}

build_barplot_plot_from_settings <- function(s, df) {
  if (is.null(df)) return(blank_gallery_plot("No data loaded"))
  mode <- s$barplot_single_or_group %||% "Count"

  if (mode == "Multi Group") {
    yv <- s$barplot_var %||% ""; xv <- s$barplot_factor_var %||% ""; fv <- s$barplot_factor_fill %||% ""
    if (nchar(yv) == 0 || nchar(xv) == 0 || nchar(fv) == 0 ||
        !all(c(yv, xv, fv) %in% names(df))) return(blank_gallery_plot("Column not found"))
    n         <- length(unique(df[[fv]]))
    cols      <- s$dynamic_cols      %||% rep("black", n)
    cols_fill <- s$dynamic_cols_fill %||% gg_fill_hue(n)
    barplot_pos <- switch(s$barplot_stacked_or_dodge %||% "Side-by-Side",
      "Side-by-Side" = "dodge", "Stacked" = "stack", "% Stacked" = "fill", "dodge")
    g <- ggplot(df, aes(x = df[[xv]], y = df[[yv]], fill = df[[fv]])) +
      geom_bar(stat = "identity", width = s$barplot_bar_width %||% 0.5, position = barplot_pos) +
      scale_color_manual(name = s$barplot_legend_title %||% "", values = cols) +
      scale_fill_manual(name  = s$barplot_legend_title %||% "", values = cols_fill)
    if (isTRUE(s$barplot_multi_facet) &&
        nchar(s$barplot_multi_facet_options %||% "") > 0 &&
        s$barplot_multi_facet_options %in% names(df))
      g <- g + facet_wrap(~df[[s$barplot_multi_facet_options]])

  } else if (mode == "Single Group") {
    yv <- s$barplot_var %||% ""; xv <- s$barplot_factor_var %||% ""
    if (nchar(yv) == 0 || nchar(xv) == 0 || !all(c(yv, xv) %in% names(df)))
      return(blank_gallery_plot("Column not found"))
    g <- ggplot(df, aes(x = df[[xv]], y = df[[yv]])) +
      geom_bar(stat  = "identity",
               width = s$barplot_bar_width %||% 0.5,
               color = s$bar_single_color_outline %||% "white",
               fill  = s$bar_single_color_fill    %||% "blue")
    if (isTRUE(s$barplot_show_labels))
      g <- g + geom_text(aes(label = round(df[[yv]], 2)), vjust = -0.3, size = 3.5)
    else if (isTRUE(s$barplot_show_labels_inside))
      g <- g + geom_text(aes(label = round(df[[yv]], 2)), vjust = 1.6, color = "white", size = 3.5)

  } else {
    cv <- s$barplot_count_var %||% ""
    if (nchar(cv) == 0 || !cv %in% names(df)) return(blank_gallery_plot("Column not found"))
    g <- ggplot(df, aes(df[[cv]])) +
      geom_bar(width = s$barplot_bar_width %||% 0.5,
               color = s$bar_count_color_outline %||% "black",
               fill  = s$bar_count_color_fill    %||% "white")
  }

  if (isTRUE(s$barplot_error_bars) && mode != "Count") {
    err_fun <- switch(s$barplot_error_type %||% "SD",
                      "SD" = mean_sdl, "SEM" = mean_se, "95% CI" = mean_cl_normal, mean_sdl)
    if (mode == "Single Group")
      g <- g + stat_summary(fun.data = err_fun, geom = "errorbar",
                             width = s$barplot_errorbar_width %||% 0.2)
    else if (mode == "Multi Group" && identical(s$barplot_stacked_or_dodge, "Side-by-Side"))
      g <- g + stat_summary(fun.data = err_fun, geom = "errorbar",
                             width    = s$barplot_errorbar_width %||% 0.2,
                             position = position_dodge(s$barplot_bar_width %||% 0.5))
  }
  if (isTRUE(s$barplot_show_significance) && mode != "Count")
    g <- g + stat_compare_means(method = s$barplot_sig_test %||% "wilcox.test",
                                 label  = s$barplot_sig_label %||% "p.signif")
  if (isTRUE(s$barplot_plot_flip)) g <- g + coord_flip()

  g <- g + labs(title = s$barplot_title %||% "", x = s$barplot_xlabel %||% "", y = s$barplot_ylabel %||% "")
  g <- apply_pub_layers(g, build_pub_layers_from_style(s$barplot_pub_style))
  if (isTRUE(s$barplot_panel_colorPicker_checkbox))
    g <- g + theme(panel.background = element_rect(fill = s$barplot_panel_colorPicker %||% "white"))
  g <- apply_theme_typography(g, s, "barplot")
  if (isTRUE(s$barplot_axis_confirm))
    g <- g + coord_cartesian(ylim = c(s$barplot_yaxis_min, s$barplot_yaxis_max))
  if (isTRUE(s$barplot_log_x)) g <- g + scale_x_log10()
  if (isTRUE(s$barplot_log_y)) g <- g + scale_y_log10()
  g
}

# ─────────────────────────────────────────────────────────────────────────────
# Restore settings to inputs (for "Edit in X" button)
# ─────────────────────────────────────────────────────────────────────────────

restore_settings_to_inputs <- function(type, s) {
  if (type == "scatter") {
    updateSelectInput(session,  "scatter_xcol",      selected = s$scatter_xcol      %||% "")
    updateSelectInput(session,  "scatter_ycol",      selected = s$scatter_ycol      %||% "")
    updatePickerInput(session,  "scatter_pub_style", selected = s$scatter_pub_style %||% "default")
    updateSliderInput(session,  "scatter_dot_size",  value    = s$scatter_dot_size  %||% 3)
    updateTextInput(session, "scatter_title",  value = s$scatter_title  %||% "")
    updateTextInput(session, "scatter_xlabel", value = s$scatter_xlabel %||% "")
    updateTextInput(session, "scatter_ylabel", value = s$scatter_ylabel %||% "")
    updateSwitchInput(session,  "scatter_axis_confirm", value = isTRUE(s$scatter_axis_confirm))
    updateNumericInput(session, "scatter_xaxis_min",    value = s$scatter_xaxis_min %||% 0)
    updateNumericInput(session, "scatter_xaxis_max",    value = s$scatter_xaxis_max %||% 10)
    updateNumericInput(session, "scatter_xstep",        value = s$scatter_xstep     %||% 1)
    updateNumericInput(session, "scatter_yaxis_min",    value = s$scatter_yaxis_min %||% 0)
    updateNumericInput(session, "scatter_yaxis_max",    value = s$scatter_yaxis_max %||% 10)
    updateNumericInput(session, "scatter_ystep",        value = s$scatter_ystep     %||% 1)
    updateNumericInput(session, "scatter_title_text_size",   value = s$scatter_title_text_size   %||% 22)
    updateNumericInput(session, "scatter_x_axis_title_size", value = s$scatter_x_axis_title_size %||% 12)
    updateNumericInput(session, "scatter_y_axis_title_size", value = s$scatter_y_axis_title_size %||% 12)
    updateNumericInput(session, "scatter_x_axis_text_size",  value = s$scatter_x_axis_text_size  %||% 10)
    updateNumericInput(session, "scatter_y_axis_text_size",  value = s$scatter_y_axis_text_size  %||% 10)
    updateSliderInput(session, "scatter_title_location",  value = s$scatter_title_location  %||% 0.5)
    updateSliderInput(session, "scatter_xtitle_location", value = s$scatter_xtitle_location %||% 0.5)
    updateSliderInput(session, "scatter_ytitle_location", value = s$scatter_ytitle_location %||% 0.5)
    updateSelectInput(session, "scatter_legend_position", selected = s$scatter_legend_position %||% "right")
    updateTextInput(session,   "scatter_legend_title",    value    = s$scatter_legend_title    %||% "")
    updateSwitchInput(session,  "scatter_strata_on", value = isTRUE(s$scatter_strata_on))
    if (!is.null(s$scatter_strata_choices))
      updatePickerInput(session, "scatter_strata_choices", selected = s$scatter_strata_choices)
    updatePrettyCheckbox(session, "scatter_regression_checkbox",
                         value = isTRUE(s$scatter_regression_checkbox))
    if (!is.null(s$dynamic_strata)) rv$pending_scatter_strata_restore <- s$dynamic_strata

  } else if (type == "boxplot") {
    updateRadioGroupButtons(session, "boxplot_single_or_group",
                            selected = s$boxplot_single_or_group %||% "single")
    updateSelectInput(session, "boxplot_single_var",  selected = s$boxplot_single_var  %||% "")
    updateSelectInput(session, "boxplot_var",         selected = s$boxplot_var         %||% "")
    updateSelectInput(session, "boxplot_factor_var",  selected = s$boxplot_factor_var  %||% "")
    updatePickerInput(session, "boxplot_pub_style",   selected = s$boxplot_pub_style   %||% "default")
    updateSliderInput(session, "boxplot_width",        value   = s$boxplot_width        %||% 0.5)
    updateSliderInput(session, "boxplot_strata_alpha", value   = s$boxplot_strata_alpha %||% 1)
    updateTextInput(session, "boxplot_title",  value = s$boxplot_title  %||% "")
    updateTextInput(session, "boxplot_xlabel", value = s$boxplot_xlabel %||% "")
    updateTextInput(session, "boxplot_ylabel", value = s$boxplot_ylabel %||% "")
    updateSelectInput(session, "boxplot_legend_position", selected = s$boxplot_legend_position %||% "right")
    updateTextInput(session,   "boxplot_legend_title",    value    = s$boxplot_legend_title    %||% "")
    updateNumericInput(session, "boxplot_title_text_size",   value = s$boxplot_title_text_size   %||% 22)
    updateNumericInput(session, "boxplot_x_axis_title_size", value = s$boxplot_x_axis_title_size %||% 12)
    updateNumericInput(session, "boxplot_y_axis_title_size", value = s$boxplot_y_axis_title_size %||% 12)
    updateNumericInput(session, "boxplot_x_axis_text_size",  value = s$boxplot_x_axis_text_size  %||% 10)
    updateNumericInput(session, "boxplot_y_axis_text_size",  value = s$boxplot_y_axis_text_size  %||% 10)
    updateSliderInput(session, "boxplot_title_location",  value = s$boxplot_title_location  %||% 0.5)
    updateSliderInput(session, "boxplot_xtitle_location", value = s$boxplot_xtitle_location %||% 0.5)
    updateSliderInput(session, "boxplot_ytitle_location", value = s$boxplot_ytitle_location %||% 0.5)
    updateSwitchInput(session,  "boxplot_axis_confirm", value = isTRUE(s$boxplot_axis_confirm))
    updateNumericInput(session, "boxplot_yaxis_min",    value = s$boxplot_yaxis_min %||% 0)
    updateNumericInput(session, "boxplot_yaxis_max",    value = s$boxplot_yaxis_max %||% 100)

  } else if (type == "violin") {
    updateRadioGroupButtons(session, "violinplot_single_or_group",
                            selected = s$violinplot_single_or_group %||% "single")
    updateSelectInput(session, "violin_single_var",  selected = s$violin_single_var  %||% "")
    updateSelectInput(session, "violin_var",         selected = s$violin_var         %||% "")
    updateSelectInput(session, "violin_factor_var",  selected = s$violin_factor_var  %||% "")
    updatePickerInput(session, "violin_pub_style",   selected = s$violin_pub_style   %||% "default")
    updateSliderInput(session, "violin_width",        value   = s$violin_width        %||% 0.5)
    updateSliderInput(session, "violin_strata_alpha", value   = s$violin_strata_alpha %||% 1)
    updateTextInput(session, "violin_title",  value = s$violin_title  %||% "")
    updateTextInput(session, "violin_xlabel", value = s$violin_xlabel %||% "")
    updateTextInput(session, "violin_ylabel", value = s$violin_ylabel %||% "")
    updateSelectInput(session, "violin_legend_position",  selected = s$violin_legend_position  %||% "right")
    updateTextInput(session,   "violinplot_legend_title", value    = s$violinplot_legend_title %||% "")
    updateSwitchInput(session,  "violin_axis_confirm", value = isTRUE(s$violin_axis_confirm))
    updateNumericInput(session, "violin_yaxis_min",    value = s$violin_yaxis_min %||% 0)
    updateNumericInput(session, "violin_yaxis_max",    value = s$violin_yaxis_max %||% 100)

  } else if (type == "histogram") {
    updateSelectInput(session, "histogram_var",       selected = s$histogram_var       %||% "")
    updatePickerInput(session, "histogram_pub_style", selected = s$histogram_pub_style %||% "default")
    updateRadioGroupButtons(session, "histogram_bin_choice",
                            selected = s$histogram_bin_choice %||% "Number of Bins")
    updateSliderInput(session, "histogram_bins",    value = s$histogram_bins    %||% 10)
    updateTextInput(session,   "histogram_binwidth", value = s$histogram_binwidth %||% "")
    updateTextInput(session,   "histogram_title",   value = s$histogram_title   %||% "")
    updateTextInput(session,   "histogram_xlabel",  value = s$histogram_xlabel  %||% "")
    updateTextInput(session,   "histogram_ylabel",  value = s$histogram_ylabel  %||% "")
    updateSelectInput(session, "histogram_legend_position",
                     selected = s$histogram_legend_position %||% "right")
    updateTextInput(session, "histogram_legend_title", value = s$histogram_legend_title %||% "")
    updateSwitchInput(session,  "histogram_axis_confirm", value = isTRUE(s$histogram_axis_confirm))
    updateNumericInput(session, "histogram_yaxis_min",    value = s$histogram_yaxis_min %||% 0)
    updateNumericInput(session, "histogram_yaxis_max",    value = s$histogram_yaxis_max %||% 100)
    updatePrettyCheckbox(session, "histogram_strata_on", value = isTRUE(s$histogram_strata_on))
    if (!is.null(s$histogram_strata_choices))
      updatePickerInput(session, "histogram_strata_choices", selected = s$histogram_strata_choices)

  } else if (type == "lineplot") {
    updateSelectInput(session, "lineplot_xvar",    selected = s$lineplot_xvar %||% "")
    if (!is.null(s$lineplot_yvar))
      updatePickerInput(session, "lineplot_yvar",  selected = s$lineplot_yvar)
    updatePickerInput(session, "line_pub_style",   selected = s$line_pub_style   %||% "default")
    updateSliderInput(session, "line_size_options", value   = s$line_size_options %||% 1)
    updateTextInput(session, "line_title",  value = s$line_title  %||% "")
    updateTextInput(session, "line_xlabel", value = s$line_xlabel %||% "")
    updateTextInput(session, "line_ylabel", value = s$line_ylabel %||% "")
    updateSelectInput(session, "line_legend_position", selected = s$line_legend_position %||% "right")
    updateTextInput(session,   "line_legend_title",    value    = s$line_legend_title    %||% "")
    updateSwitchInput(session,  "line_axis_confirm", value = isTRUE(s$line_axis_confirm))

  } else if (type == "barplot") {
    updateRadioGroupButtons(session, "barplot_single_or_group",
                            selected = s$barplot_single_or_group %||% "Count")
    updateSelectInput(session, "barplot_count_var",   selected = s$barplot_count_var   %||% "")
    updateSelectInput(session, "barplot_var",         selected = s$barplot_var         %||% "")
    updateSelectInput(session, "barplot_factor_var",  selected = s$barplot_factor_var  %||% "")
    updateSelectInput(session, "barplot_factor_fill", selected = s$barplot_factor_fill %||% "")
    updatePickerInput(session, "barplot_pub_style",   selected = s$barplot_pub_style   %||% "default")
    updateSliderInput(session, "barplot_bar_width",   value    = s$barplot_bar_width   %||% 0.5)
    updateTextInput(session, "barplot_title",  value = s$barplot_title  %||% "")
    updateTextInput(session, "barplot_xlabel", value = s$barplot_xlabel %||% "")
    updateTextInput(session, "barplot_ylabel", value = s$barplot_ylabel %||% "")
    updateSelectInput(session, "barplot_legend_position",
                     selected = s$barplot_legend_position %||% "right")
    updateTextInput(session, "barplot_legend_title", value = s$barplot_legend_title %||% "")
    updateSwitchInput(session,  "barplot_axis_confirm", value = isTRUE(s$barplot_axis_confirm))
    updateNumericInput(session, "barplot_yaxis_min",    value = s$barplot_yaxis_min %||% 0)
    updateNumericInput(session, "barplot_yaxis_max",    value = s$barplot_yaxis_max %||% 100)
  }
}

# ─────────────────────────────────────────────────────────────────────────────
# Save-to-Gallery observers
# ─────────────────────────────────────────────────────────────────────────────

make_gallery_entry <- function(type, capture_fn) {
  tryCatch({
    entry <- list(
      id         = paste0("gal_", as.integer(Sys.time()), "_", type),
      name       = paste0(tools::toTitleCase(type), " ", length(rv$gallery) + 1),
      type       = type,
      created_at = Sys.time(),
      settings   = capture_fn()
    )
    rv$gallery <- c(rv$gallery, list(entry))
    showNotification(paste0('"', entry$name, '" saved to Gallery.'), type = "message", duration = 3)
  }, error = function(e) {
    showNotification(paste("Could not save:", conditionMessage(e)), type = "error", duration = 5)
  })
}

observeEvent(input$scatter_save_to_gallery,
  make_gallery_entry("scatter",   capture_scatter_settings),   ignoreInit = TRUE)
observeEvent(input$boxplot_save_to_gallery,
  make_gallery_entry("boxplot",   capture_boxplot_settings),   ignoreInit = TRUE)
observeEvent(input$violin_save_to_gallery,
  make_gallery_entry("violin",    capture_violin_settings),    ignoreInit = TRUE)
observeEvent(input$histogram_save_to_gallery,
  make_gallery_entry("histogram", capture_histogram_settings), ignoreInit = TRUE)
observeEvent(input$lineplot_save_to_gallery,
  make_gallery_entry("lineplot",  capture_lineplot_settings),  ignoreInit = TRUE)
observeEvent(input$barplot_save_to_gallery,
  make_gallery_entry("barplot",   capture_barplot_settings),   ignoreInit = TRUE)

# ─────────────────────────────────────────────────────────────────────────────
# Gallery UI renderers
# ─────────────────────────────────────────────────────────────────────────────

type_icon_for <- function(t) switch(t,
  scatter = "braille", histogram = "chart-bar", boxplot = "box",
  violin = "music", lineplot = "chart-line", barplot = "chart-column", "chart-area")

type_label_for <- function(t) switch(t,
  scatter   = "Scatter",   histogram = "Histogram",
  boxplot   = "BoxPlot",   violin    = "Violin",
  lineplot  = "Line Plot", barplot   = "Bar Chart", t)

tab_map <- c(
  scatter   = "inner_scatter",   histogram = "inner_histogram",
  boxplot   = "inner_boxplot",   violin    = "inner_violin",
  lineplot  = "inner_lineplot",  barplot   = "inner_barplot"
)

call_build_fn <- function(type, s, df) {
  switch(type,
    scatter   = build_scatter_plot_from_settings(s, df),
    boxplot   = build_boxplot_plot_from_settings(s, df),
    violin    = build_violin_plot_from_settings(s, df),
    histogram = build_histogram_plot_from_settings(s, df),
    lineplot  = build_lineplot_plot_from_settings(s, df),
    barplot   = build_barplot_plot_from_settings(s, df),
    blank_gallery_plot("Unknown plot type")
  )
}

output$gallery_tab_ui <- renderUI({
  if (length(rv$gallery) == 0)
    return(div(class = "gallery-empty",
      tags$i(class = "fa fa-images", style = "font-size:48px; color:#cbd5e0; margin-bottom:12px;"),
      h4("No saved plots yet", style = "color:#2c3e50; margin:0 0 6px 0;"),
      p(style = "color:#888; font-size:13px;",
        "Use ", tags$strong("Save to Gallery"),
        " in any plot tab to start building your collection.")
    ))

  div(
    div(class = "gallery-header",
      h4(paste0("Saved Plots (", length(rv$gallery), ")"),
         style = "margin:0; color:#2c3e50; font-weight:600;"),
      p(style = "color:#777; font-size:13px; margin:4px 0 0 0;",
        "Click any plot to open it in its editor.")
    ),
    div(class = "gallery-grid",
      lapply(rv$gallery, function(e) {
        click_js <- sprintf(
          "Shiny.setInputValue('gallery_open_card', '%s', {priority: 'event'});",
          e$id)
        rename_js <- sprintf(
          "event.stopPropagation(); Shiny.setInputValue('gallery_rename_request', '%s', {priority: 'event'}); return false;",
          e$id)
        delete_js <- sprintf(
          "event.stopPropagation(); Shiny.setInputValue('gallery_delete_card', '%s', {priority: 'event'}); return false;",
          e$id)

        div(class = "gallery-card", onclick = click_js, title = "Click to open in editor",
          div(class = "gallery-card-toolbar",
            tags$span(class = "gallery-card-type-badge",
              icon(type_icon_for(e$type)), " ", type_label_for(e$type)
            ),
            tags$span(class = "gallery-card-actions",
              tags$a(href = "#", class = "gallery-card-action-btn",
                title = "Rename", onclick = rename_js, icon("pen")),
              tags$a(href = "#", class = "gallery-card-action-btn gallery-card-delete",
                title = "Delete", onclick = delete_js, icon("trash"))
            )
          ),
          div(class = "gallery-card-thumb",
            plotOutput(paste0("gallery_thumb_", e$id), height = "180px")
          ),
          div(class = "gallery-card-body",
            div(class = "gallery-card-name", e$name),
            div(class = "gallery-card-meta",
              format(e$created_at, "%b %d, %Y at %H:%M")
            )
          )
        )
      })
    )
  )
})

# ─────────────────────────────────────────────────────────────────────────────
# Unified observers: open / delete / rename (no per-card registration needed)
# ─────────────────────────────────────────────────────────────────────────────

gallery_rename_target <- reactiveVal(NULL)

observeEvent(input$gallery_open_card, {
  id <- input$gallery_open_card
  e  <- Find(function(x) x$id == id, rv$gallery)
  req(!is.null(e))
  restore_settings_to_inputs(e$type, e$settings)
  updateTabsetPanel(session, "graphing_inner_tabs", selected = tab_map[[e$type]])
}, ignoreInit = TRUE)

observeEvent(input$gallery_delete_card, {
  id <- input$gallery_delete_card
  e  <- Find(function(x) x$id == id, rv$gallery)
  rv$gallery <- Filter(function(x) x$id != id, rv$gallery)
  if (!is.null(e))
    showNotification(paste0('"', e$name, '" removed from Gallery.'),
                     type = "message", duration = 3)
}, ignoreInit = TRUE)

observeEvent(input$gallery_rename_request, {
  id <- input$gallery_rename_request
  e  <- Find(function(x) x$id == id, rv$gallery)
  req(!is.null(e))
  gallery_rename_target(id)
  showModal(modalDialog(
    title = "Rename plot",
    textInput("gallery_rename_text", "New name", value = e$name, width = "100%"),
    footer = tagList(
      modalButton("Cancel"),
      actionButton("gallery_rename_confirm", "Rename", class = "btn btn-primary")
    ),
    size = "s", easyClose = TRUE
  ))
}, ignoreInit = TRUE)

observeEvent(input$gallery_rename_confirm, {
  removeModal()
  id       <- isolate(gallery_rename_target())
  new_name <- trimws(input$gallery_rename_text %||% "")
  if (is.null(id) || nchar(new_name) == 0) return()
  rv$gallery <- lapply(rv$gallery, function(x) {
    if (x$id == id) { x$name <- new_name; x } else x
  })
  gallery_rename_target(NULL)
}, ignoreInit = TRUE)

# ─────────────────────────────────────────────────────────────────────────────
# Per-card thumbnail render output
#
# Every time rv$gallery changes (including on session load), we re-register all
# thumbnail outputs. The entry's type and settings are captured into the
# closure so the renderPlot does not need to re-look-up the entry in rv$gallery
# at render time. df_to_use() is wrapped in tryCatch so a silent req() failure
# upstream doesn't leave the thumbnail blank — it falls back to a labeled
# placeholder plot instead.
# ─────────────────────────────────────────────────────────────────────────────

safe_df_to_use <- function() {
  tryCatch(df_to_use(),
           shiny.silent.error = function(e) NULL,
           error              = function(e) NULL)
}

observe({
  gal <- rv$gallery
  for (entry in gal) {
    local({
      e <- entry
      output[[paste0("gallery_thumb_", e$id)]] <- renderPlot({
        df <- safe_df_to_use()
        if (is.null(df)) return(blank_gallery_plot("No data loaded"))
        tryCatch(
          call_build_fn(e$type, e$settings, df),
          error = function(e2) blank_gallery_plot(conditionMessage(e2))
        )
      }, bg = "transparent", res = 72)
    })
  }
})
