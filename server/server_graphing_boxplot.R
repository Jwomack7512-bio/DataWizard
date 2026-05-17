#__________________________________________________________________________________________________________
#__________________________________________________________________________________________________________
#__________________________________________________________________________________________________________
#__________________________________________________________________________________________________________
# SUBTAB: BOXPLOT
# BOXPLOT000
#__________________________________________________________________________________________________________
#__________________________________________________________________________________________________________
#__________________________________________________________________________________________________________
#__________________________________________________________________________________________________________

#updates boxplot variable choices in single option based on items selected in checkbox selct boxes
observeEvent(input$main_column_select, {
  updateSelectInput(session,
                    "boxplot_single_var",
                    choices = c("", input$main_column_select)
  )
})

#updates boxplot variable choices in grouped option based on items selected in checkbox selct boxes
observeEvent(input$main_column_select, {
  updateSelectInput(session,
                    "boxplot_var",
                    choices = c("", input$main_column_select)
  )
})

observeEvent(input$main_column_select, {
  updateSelectInput(session,
                    "boxplot_factor_var",
                    choices = c("", input$main_column_select)
  )
})

#changles strata options to match selected input for histogram plot
observeEvent(input$main_column_select, {
  updatePickerInput(session,
                    "boxplot_strata_choices",
                    choices = input$main_column_select)
})

observeEvent(input$boxplot_single_var, {
  updateTextInput(session, 
                  "boxplot_ylabel",
                  value = input$boxplot_single_var)
})

#changes xlabel for violin plot to selected input
observeEvent(input$boxplot_single_or_group, {
  updateTextInput(session,
                  "boxplot_xlabel",
                  label = "X Label",
                  value = ifelse(input$boxplot_single_or_group == 'group', input$boxplot_factor_var, ""))
})

observeEvent(input$boxplot_factor_var, {
  updateTextInput(session,
                  "boxplot_xlabel",
                  label = "X Label",
                  value = ifelse(input$boxplot_single_or_group == 'group', input$boxplot_factor_var, ""))
})

#changes xlabel for violin plot to selected input
observeEvent(input$boxplot_var,{
  updateTextInput(session,
                  "boxplot_ylabel",
                  label = "Y Label",
                  value = input$boxplot_var)
})

# #Renders the color panel for each different stratified categorical variable (each at varied distance color levels)
output$boxplot_strata_color_options_popdown <- renderUI({
    #if this require isn't here bad things happen but I think I need to change more
  lev <- sort(unique(gsub(" ", "_", df_to_use()[[input$boxplot_factor_var]])))
  cols <- gg_fill_hue(length(lev))
  numlev <- seq(length(lev))
  
  lapply(seq_along(lev), function(i){
    colourInput(inputId = paste0("cols_boxplot", numlev[i]),
                label = paste0("Choose line color for ", lev[i]),
                value = "black"
    )
  })
})

output$boxplot_strata_fill_options_popdown <- renderUI({
  
  lev <- sort(unique(gsub(" ", "_", df_to_use()[[input$boxplot_factor_var]])))

  numlev <- seq(length(lev))
  cols <- gg_fill_hue(length(lev))
  
  lapply(seq_along(lev), function(i){
    colourInput(inputId = paste0("cols_boxplot_fill", numlev[i]),
                label = paste0("Choose fill color for ", lev[i]),
                value = cols[i]
    )
  })
})

#this function will set the value of the theme for the graph
theme_output_boxplot <- function(){
  if (input$boxplot_theme_choice == 'gray') {
    theme_gray()}
  else if (input$boxplot_theme_choice == 'bw') {
    theme_bw()}
  else if (input$boxplot_theme_choice == 'linedraw') {
    theme_linedraw()}
  else if (input$boxplot_theme_choice == 'light') {
    theme_light()}
  else if (input$boxplot_theme_choice == 'minimal') {
    theme_minimal()}
  else if (input$boxplot_theme_choice == 'classic') {
    theme_classic()}
  else if (input$boxplot_theme_choice == 'void') {
    theme_void()}
  else if (input$boxplot_theme_choice == 'dark') {
    theme_dark()}
}

plotBoxplotInput <- function() {
  #req(input$boxplot_single_var != "")
  #create boxplot using ggplot
  if (input$boxplot_single_or_group == "single") {
    if (input$boxplot_single_var == "") {
      g_boxplot <- ggplot(data.frame())
    } else {
      col_to_plot <- df_to_use()[[input$boxplot_single_var]]
      if (input$boxplot_convert_to_numeric) {col_to_plot = as.numeric(col_to_plot)}
      g_boxplot <- ggplot(df_to_use(), aes(x = "",
                                           y = col_to_plot)) +
        geom_boxplot(notch = ifelse(input$boxplot_notched, TRUE, FALSE),
                     color = input$box_single_color_outline,
                     fill = input$box_single_color_fill,
                     alpha = input$boxplot_strata_alpha,
                     width = input$boxplot_width)
    }
  }
  else if (input$boxplot_single_or_group == "group") {
    #req(input$cols_boxplot1)
    if (input$boxplot_factor_var == "" | input$boxplot_var == "") {
      g_boxplot <- ggplot(data.frame())
    } else {
      #sets of color options for multiple boxplot choices
      lev <- sort(unique(gsub(" ", "_", df_to_use()[[input$boxplot_factor_var]])))
      numlev <- seq(length(lev))
      
      cols_boxplot <- paste0("c(", paste0("input$cols_boxplot", numlev, collapse = ", "), ")")
      cols_boxplot <- eval(parse(text = cols_boxplot))
      
      cols_boxplot_fill <- paste0("c(", paste0("input$cols_boxplot_fill", numlev, collapse = ", "), ")")
      cols_boxplot_fill <- unique(eval(parse(text = cols_boxplot_fill)))
      
      g_boxplot <- ggplot(df_to_use(), aes(x = df_to_use()[[input$boxplot_factor_var]],
                                           y = df_to_use()[[input$boxplot_var]],
                                           color = df_to_use()[[input$boxplot_factor_var]],
                                           fill = df_to_use()[[input$boxplot_factor_var]]
                                           )
                          ) +
        #creates boxplot with ifelse to notch if checkbox selected
        geom_boxplot(notch = ifelse(input$boxplot_notched, TRUE, FALSE),
                     aes(group = df_to_use()[[input$boxplot_factor_var]]),
                     #alpha sets the transperancy value of the boxplots
                     alpha = input$boxplot_strata_alpha,
                     #variable size of boxplots - changes width depending on count in boxplot
                     varwidth = ifelse(input$boxplot_multi_varwidth, TRUE, FALSE),
                     width = input$boxplot_width) +
        #set colors for fill and outline
        scale_color_manual(name = input$boxplot_legend_title,
                           values = cols_boxplot) +
        scale_fill_manual(name = input$boxplot_legend_title,
                          values = cols_boxplot_fill)
    }
  }
  
  #flips axis if checkbox is selected
  if (input$boxplot_plot_flip) {
    g_boxplot <- g_boxplot + coord_flip()
  } else {g_boxplot <- g_boxplot}
  
  #adds a mean point to each box plot if checkbox selected
  if (input$boxplot_plot_mean_points) {
    g_boxplot <- g_boxplot + stat_summary(fun = mean, geom = "point", shape = 23, size = 4)
  } else {g_boxplot <- g_boxplot}
  
  #adds dot plot to each box plot if checkbox selected
  if (input$boxplot_plot_dotplot) {
    g_boxplot <- g_boxplot + geom_dotplot(binaxis = 'y', stackdir = 'center', dotsize = input$boxplot_plot_dotplot_size)
  }else{g_boxplot <- g_boxplot}
  
  #adds jitter plot to each box plot if checkbox selected
  if (input$boxplot_plot_jitterplot) {
    g_boxplot <- g_boxplot + geom_jitter(shape = 16, position = position_jitter(0.2))
  } else {g_boxplot <- g_boxplot}

  #significance brackets using ggpubr (grouped mode only)
  if (isTRUE(input$boxplot_show_significance) && input$boxplot_single_or_group == "group") {
    g_boxplot <- g_boxplot +
      stat_compare_means(method = input$boxplot_sig_test,
                         label  = input$boxplot_sig_label)
  }

  if ((input$boxplot_single_var == "" & input$boxplot_single_or_group == "single") |
      (input$boxplot_single_or_group == "group" & (input$boxplot_factor_var == "" | input$boxplot_var == ""))) {
    g_boxplot <- g_boxplot +
      labs(title = "Go to Inputs dropdown and select variable to plot") + 
      theme(plot.title = element_text(hjust = input$boxplot_title_location, size = input$boxplot_title_text_size)
            ,legend.position = input$boxplot_legend_position
            ,axis.title.x = element_text(hjust = input$boxplot_xtitle_location, size = input$boxplot_x_axis_title_size)
            ,axis.title.y = element_text(hjust = input$boxplot_ytitle_location, size = input$boxplot_y_axis_title_size)
      )
  }  else {
    g_boxplot <- g_boxplot +
      #this adds title, xlabel, and ylabel to graph based upon text inputs
      labs(title = input$boxplot_title,
           x = input$boxplot_xlabel,
           y = input$boxplot_ylabel) +
      #hjust is used to center the title, size is used to change the text size of the title
      theme_output_boxplot() +
      theme(plot.title = element_text(hjust = input$boxplot_title_location, size = input$boxplot_title_text_size)
            ,legend.position = input$boxplot_legend_position
            ,axis.title.x = element_text(hjust = input$boxplot_xtitle_location, size = input$boxplot_x_axis_title_size)
            ,axis.title.y = element_text(hjust = input$boxplot_ytitle_location, size = input$boxplot_y_axis_title_size)
            ,axis.text.x = element_text(size = input$boxplot_x_axis_text_size)
            ,axis.text.y = element_text(size = input$boxplot_y_axis_text_size)
      )
  }

  if (isTRUE(input$boxplot_axis_confirm)) {
    g_boxplot <- g_boxplot + coord_cartesian(ylim = c(input$boxplot_yaxis_min, input$boxplot_yaxis_max))
  }

  if (isTRUE(input$boxplot_log_x)) g_boxplot <- g_boxplot + scale_x_log10()
  if (isTRUE(input$boxplot_log_y)) g_boxplot <- g_boxplot + scale_y_log10()

  g_boxplot
}

#create boxplot plot using ggplot
output$BoxPlot <- renderPlot({
  tryCatch({print(plotBoxplotInput())}, error = function(e) {req(FALSE)})
})

output$boxplot_five_number_summary <- renderPrint({
  if (input$boxplot_single_or_group == "single") {
    #summary(df_to_use()[[input$boxplot_single_var]])
    df_to_use() %>% summarise(mean(df_to_use()[[input$boxplot_single_var]]))
  } else if (input$boxplot_single_or_group == "group") {
      df_to_use() %>% 
        group_by_(input$boxplot_factor_var) %>%
        summarise(n = n(),
                  min = fivenum(eval(as.symbol(input$boxplot_var)))[1],
                  Q1 = fivenum(eval(as.symbol(input$boxplot_var)))[2],
                  median = fivenum(eval(as.symbol(input$boxplot_var)))[3],
                  Q3 = fivenum(eval(as.symbol(input$boxplot_var)))[4],
                  max = fivenum(eval(as.symbol(input$boxplot_var)))[5])
        
      # summarise(n = n(),
      #           min = min(., .data[[input$boxplot_var]]),
      #           Q1 = quantile(., .data[[input$boxplot_var]], 0.25),
      #           median = median(., .data[[input$boxplot_var]]),
      #           Q3 = quantile(., .data[[input$boxplot_var]], 0.75),
      #           max = max(., .data[[input$boxplot_var]]))
  }
})

#Download boxplot PlotOutput
output$downloadBoxplot <- downloadHandler(
  filename = function(){
    paste(input$boxplot_download_title, input$boxplot_download_radiobuttons, sep = "")
  },
  content = function(file){
    ggsave(file, plotBoxplotInput())
  }
)







