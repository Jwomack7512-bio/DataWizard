
#__________________________________________________________________________________________________________
#__________________________________________________________________________________________________________
#__________________________________________________________________________________________________________
#__________________________________________________________________________________________________________

#SUBTAB: Violin Plot
#VIOLIN000

#__________________________________________________________________________________________________________
#__________________________________________________________________________________________________________
#__________________________________________________________________________________________________________
#__________________________________________________________________________________________________________

#updates filter_2 variable choices based on items selected in checkbox selct boxes
observeEvent(input$main_column_select, {
  updateSelectInput(session, 
                    "violin_var", 
                    choices = c("", input$main_column_select)
  )
})

observeEvent(input$main_column_select, {
  updateSelectInput(session, 
                    "violin_factor_var", 
                    choices = c("", input$main_column_select)
  )
})

#updates selectInput for single var choice in violin plot
observeEvent(input$main_column_select, {
  updateSelectInput(session, 
                    "violin_single_var", 
                    choices = c("", input$main_column_select)
  )
})

#changes xlabel for violin plot to selected input
observeEvent(input$violin_var,{
  updateTextInput(session,
                  "violin_ylabel",
                  label = "Y Label",
                  value = input$violin_var)
})

#Renders the color panel for each different stratified categorical variable (each at varied distance color levels)
output$violin_strata_color_options_popdown <- renderUI({
  #if this require isn't here bad things happen but I think I need to change more
  lev <- sort(unique(gsub(" ", "_",df_to_use()[[input$violin_factor_var]])))
  cols <- gg_fill_hue(length(lev))
  numlev <- seq(length(lev))
  
  lapply(seq_along(lev), function(i){
    colourInput(inputId = paste0("cols_violin", numlev[i]),
                label = paste0("Choose line color for ", lev[i]),
                value = "black"
    )
  })
})

output$violin_strata_fill_options_popdown <- renderUI({
  #if this require isn't here bad things happen but I think I need to change more
  lev <- sort(unique(gsub(" ", "_",df_to_use()[[input$violin_factor_var]])))
  cols <- gg_fill_hue(length(lev))
  numlev <- seq(length(lev))
  
  lapply(seq_along(lev), function(i){
    colourInput(inputId = paste0("cols_violin_fill", numlev[i]),
                label = paste0("Choose fill color for ", lev[i]),
                value = cols[i]
    )
  })
})

#this function will set the value of the theme for the graph
theme_output_violin <- function() {
  if (input$violin_theme_choice == 'gray') {
    theme_gray()
  } else if (input$violin_theme_choice == 'bw') {
    theme_bw()
  } else if (input$violin_theme_choice == 'linedraw') {
    theme_linedraw()
  } else if (input$violin_theme_choice == 'light') {
    theme_light()
  } else if (input$violin_theme_choice == 'minimal') {
    theme_minimal()
  } else if (input$violin_theme_choice == 'classic') {
    theme_classic()
  } else if (input$violin_theme_choice == 'void') {
    theme_void()
  } else if (input$violin_theme_choice == 'dark') {
    theme_dark()
  }
}

plotViolinInput <- function() {
  #create violin using ggplot
  if (input$violinplot_single_or_group == "single") {
    if ( input$violin_single_var == "") {
      g_violin <- ggplot(data.frame())
    } else {
      g_violin <- ggplot(df_to_use(), aes(x = "",
                                          y = df_to_use()[[input$violin_single_var]])) +
        geom_violin(
          trim = input$violin_plot_trim,
          color = input$violin_single_color_outline,
          fill = input$violin_single_color_fill,
          alpha = input$violin_strata_alpha,
          width = input$violin_width
        )
    }
  }
  else if (input$violinplot_single_or_group == "group") {
    if (input$violin_var == "" | input$violin_factor_var == "") {
      g_violin <- ggplot(data.frame())
    } else {
      lev <-
        sort(unique(gsub(" ", "_", df_to_use()[[input$violin_factor_var]])))
      numlev <- seq(length(lev))
      
      cols_violin <-
        paste0("c(",
               paste0("input$cols_violin", numlev, collapse = ", "),
               ")")
      cols_violin <- eval(parse(text = cols_violin))
      #print(cols_violin)
      cols_violin_fill <-
        paste0("c(",
               paste0("input$cols_violin_fill", numlev, collapse = ", "),
               ")")
      cols_violin_fill <- unique(eval(parse(text = cols_violin_fill)))
      #print(cols_violin_fill)
      g_violin <-
        ggplot(
          df_to_use(),
          aes(
            x = df_to_use()[[input$violin_factor_var]],
            y = df_to_use()[[input$violin_var]],
            color = df_to_use()[[input$violin_factor_var]],
            fill = df_to_use()[[input$violin_factor_var]]
          )
        ) +
        geom_violin(
          trim = input$violin_plot_trim,
          alpha = input$violin_strata_alpha,
          width = input$violin_width
        ) +
        #names here allows the legend title to be applied properly without causing duplicate titles
        scale_color_manual(name = input$violinplot_legend_title,
                           values = cols_violin) +
        scale_fill_manual(name = input$violinplot_legend_title,
                          values = cols_violin_fill)
      # if(input$violin_strata_on){
      #   g_violin <- g_violin + scale_color_manual(values=cols_violin)
      # }else{g_violin <- g_violin}
    }
  }
  
  if (input$violin_plot_mean_points) {
    g_violin <-
      g_violin + stat_summary(
        fun = mean,
        geom = "point",
        shape = 23,
        size = 2
      )
  } else{
    g_violin <- g_violin
  }
  
  if (input$violin_plot_median_points) {
    g_violin <-
      g_violin + stat_summary(
        fun = median,
        geom = "point",
        shape = 24,
        size = 2
      )
  } else{
    g_violin <- g_violin
  }
  
  if (input$violin_plot_boxplot) {
    g_violin <- g_violin + geom_boxplot(width = 0.1)
  } else{
    g_violin <- g_violin
  }
  
  if (input$violin_plot_mean_bar) {
    g_violin <- g_violin + stat_summary(
      fun.data = mean_sdl,
      mult = 1,
      geom = "pointrange",
      color = "red"
    )
  } else{
    g_violin <- g_violin
  }
  
  if (input$violin_plot_dotplot) {
    g_violin <-
      g_violin + geom_dotplot(
        binaxis = 'y',
        stackdir = 'center',
        dotsize = input$violin_plot_dotplot_size
      )
  } else{
    g_violin <- g_violin
  }
  
  if (input$violin_plot_jitterplot) {
    g_violin <-
      g_violin + geom_jitter(shape = 16, position = position_jitter(0.2))
  } else{
    g_violin <- g_violin
  }
  
  
  # g_violin <- g_violin + theme_output_violin()
  if (input$violin_panel_colorPicker_checkbox) {
    g_violin <-
      g_violin + theme(panel.background = element_rect(fill = input$violin_panel_colorPicker))
  } else{
    g_violin <- g_violin
  }
  
  if (input$violin_plot_flip) {
    g_violin <- g_violin + coord_flip()
  } else{
    g_violin <- g_violin
  }

  #significance brackets using ggpubr (grouped mode only)
  if (isTRUE(input$violin_show_significance) && input$violinplot_single_or_group == "group") {
    g_violin <- g_violin +
      stat_compare_means(method = input$violin_sig_test,
                         label  = input$violin_sig_label)
  }

  if ((input$violin_single_var == "" & input$violinplot_single_or_group == "single") |
      (input$violinplot_single_or_group == "group" & (input$violin_factor_var == "" | input$violin_var == ""))) {
    g_violin <- g_violin +
      #this adds title, xlabel, and ylabel to graph based upon text inputs
      labs(title = "Go to Inputs dropdown and select variable to plot"
      ) +
      #hjust is used to center the title, size is used to change the text size of the title
      theme_output_violin() +
      theme(plot.title = element_text(
            hjust = input$violin_title_location,
            size = input$violin_title_text_size
            )
        ,axis.title.x = element_text(
          hjust = input$violin_xtitle_location,
          size = input$violin_x_axis_title_size
        )
      )
  } else {
    g_violin <- g_violin +
      #this adds title, xlabel, and ylabel to graph based upon text inputs
      labs(
        title = input$violin_title,
        x = input$violin_xlabel,
        y = input$violin_ylabel
      ) +
      #hjust is used to center the title, size is used to change the text size of the title
      theme_output_violin() +
      theme(
        plot.title = element_text(
          hjust = input$violin_title_location,
          size = input$violin_title_text_size
        )
        ,legend.position = input$violin_legend_position
        ,axis.title.x = element_text(
          hjust = input$violin_xtitle_location,
          size = input$violin_x_axis_title_size
        )
        ,
        axis.title.y = element_text(
          hjust = input$violin_ytitle_location,
          size = input$violin_y_axis_title_size
        )
        ,axis.text.x = element_text(size = input$violin_x_axis_text_size)
        ,axis.text.y = element_text(size = input$violin_y_axis_text_size)
      )
  }

  if (isTRUE(input$violin_axis_confirm)) {
    g_violin <- g_violin + coord_cartesian(ylim = c(input$violin_yaxis_min, input$violin_yaxis_max))
  }

  if (isTRUE(input$violin_log_x)) g_violin <- g_violin + scale_x_log10()
  if (isTRUE(input$violin_log_y)) g_violin <- g_violin + scale_y_log10()

  g_violin
}




#create violin plot using ggplot
output$ViolinPlot <- renderPlot({
  tryCatch({print(plotViolinInput())}, error = function(e) {req(FALSE)})
})

#Download violin PlotOutput
output$downloadViolin <- downloadHandler(
  filename = function(){
    paste(input$violin_download_title, input$violin_download_radiobuttons, sep = "")
  },
  content = function(file){
    ggsave(file, plotViolinInput())
  }
)









