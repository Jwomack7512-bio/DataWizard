#__________________________________________________________________________________________________________
#__________________________________________________________________________________________________________
#__________________________________________________________________________________________________________
#__________________________________________________________________________________________________________

# SUBTAB: HISTOGRAM
# HISTO000

#__________________________________________________________________________________________________________
#__________________________________________________________________________________________________________
#__________________________________________________________________________________________________________
#__________________________________________________________________________________________________________

#updates filter_2 variable choices based on items selected in checkbox selct boxes
observeEvent(input$main_column_select, {
  updateSelectInput(session, 
                    "histogram_var", 
                    choices = c("",input$main_column_select), 
                    selected = NULL)
})

observeEvent(input$histogram_var, {
  if(is.numeric(df_to_use()[[input$histogram_var]][1])){
    breaks <- pretty(range(df_to_use()[[input$histogram_var]]),
                     n = nclass.FD(df_to_use()[[input$histogram_var]]),
                     min.n = .2)
    bwidth <- breaks[2]-breaks[1]
    
    updateTextInput(session,
                    inputId='histogram_binwidth',
                    value=bwidth)
  }
})

#changles strata options to match selected input for histogram plot
observeEvent(input$main_column_select, {
  updatePickerInput(session,
                    "histogram_strata_choices",
                    choices = input$main_column_select)
})

observeEvent(input$histogram_var, {
  updateTextInput(session,
                  "histogram_xlabel",
                  label="X Label",
                  value=input$histogram_var)
})

#changes xlabel for violin plot to selected input
observeEvent(input$histogram_add_density_plot,{
  updateTextInput(session,
                  "histogram_ylabel",
                  label="Y Label",
                  value=ifelse(input$histogram_add_density_plot, "Density", "Count")
  )
})

#Renders the color panel for each different stratified categorical variable (each at varied distance color levels)
output$histogram_strata_color_options_popdown <- renderUI({
  #if this require isn't here bad things happen but I think I need to change more
  req(input$histogram_strata_on)
  lev <- sort(unique(gsub(" ", "_", df_to_use()[[input$histogram_strata_choices]])))
  cols <- gg_fill_hue(length(lev))
  numlev <- seq(length(lev))
  
  lapply(seq_along(lev), function(i){
    colourInput(inputId = paste0("cols_line_hist", numlev[i]),
                label=paste0("Choose line color for ", lev[i]),
                value=cols[i]
    )
  })
})

output$histogram_strata_fill_options_popdown <- renderUI({
  req(input$histogram_strata_on)
  lev <- sort(unique(gsub(" ", "_", df_to_use()[[input$histogram_strata_choices]])))
  cols <- gg_fill_hue(length(lev))
  numlev <- seq(length(lev))
  
  lapply(seq_along(lev), function(i){
    colourInput(inputId = paste0("cols_fill_hist", numlev[i]),
                label=paste0("Choose fill color for ", lev[i]),
                value=cols[i]
    )
  })
})

#this function will set the value of the theme for the graph
theme_output_histogram <- function(){
  if (input$histogram_theme_choice=='gray'){
    theme_gray()}
  else if(input$histogram_theme_choice=='bw'){
    theme_bw()}
  else if(input$histogram_theme_choice=='linedraw'){
    theme_linedraw()}
  else if(input$histogram_theme_choice=='light'){
    theme_light()}
  else if(input$histogram_theme_choice=='minimal'){
    theme_minimal()}
  else if(input$histogram_theme_choice=='classic'){
    theme_classic()}
  else if(input$histogram_theme_choice=='void'){
    theme_void()}
  else if(input$histogram_theme_choice=='dark'){
    theme_dark()}
}

plotHistogramInput <- function(){
  if (input$histogram_var == "") {
    g_histogram <- ggplot(data.frame())
  } else {
    if(!input$histogram_strata_on){
      if(input$histogram_bin_choice == "Number of Bins"){
        if(input$histogram_add_density_plot){
          g_histogram <- ggplot(df_to_use(), aes(x=df_to_use()[[input$histogram_var]])) +
            geom_histogram(bins=input$histogram_bins,
                           color=input$histogram_color,
                           fill=input$histogram_fill,
                           linetype=input$histogram_linetype
                           ,aes(y=..density..))  + 
            labs(x=input$histogram_xlabel, 
                 y=input$histogram_ylabel,
                 title = input$histogram_title)
        }else{
          g_histogram <- ggplot(df_to_use(), aes(x=df_to_use()[[input$histogram_var]])) +
            geom_histogram(bins=input$histogram_bins,
                           color=input$histogram_color,
                           fill=input$histogram_fill,
                           linetype=input$histogram_linetype) + 
            labs(x=input$histogram_xlabel, 
                 y=input$histogram_ylabel,
                 title = input$histogram_title)
        }
      }
      else if(input$histogram_bin_choice == "Numerical Width of Bins"){
        
        if(input$histogram_add_density_plot){
          g_histogram <- ggplot(df_to_use(), aes(x=df_to_use()[[input$histogram_var]])) +
            geom_histogram(binwidth=as.numeric(input$histogram_binwidth),
                           color=input$histogram_color,
                           fill=input$histogram_fill,
                           linetype=input$histogram_linetype
                           ,aes(y=..density..))  + 
            labs(x=input$histogram_xlabel, 
                 y=input$histogram_ylabel,
                 title = input$histogram_title)
        }else{
          g_histogram <- ggplot(df_to_use(), aes(x=df_to_use()[[input$histogram_var]])) +
            geom_histogram(binwidth=as.numeric(input$histogram_binwidth),
                           color=input$histogram_color,
                           fill=input$histogram_fill,
                           linetype=input$histogram_linetype) + 
            labs(x=input$histogram_xlabel, 
                 y=input$histogram_ylabel,
                 title = input$histogram_title)
        }
      }
      
      #adds mean line
      if(input$histogram_add_density_plot)
      {
        g_histogram <- g_histogram + geom_density(alpha=input$histogram_density_plot_alpha, 
                                                  fill=input$histogram_density_plot_color)
      }
      else
      {
        g_histogram <- g_histogram
      }
      
      if(input$histogram_mean_line)
      {
        g_histogram <- g_histogram + geom_vline(aes(xintercept=mean(df_to_use()[[input$histogram_var]])),
                                                color="blue", linetype="dashed", size=1)
      }
      else
      {
        g_histogram <- g_histogram
      }
      
      # #adds density
      # if(input$histogram_density_overlay){
      #   g_histogram <- g_histogram +
      #     geom_histogram(aes(y=..density..), colour="black", fill="white") +
      #     geom_density(alpha=.2, fill="#FF6666")
      # }else{g_histogram <- g_histogram}
      g_histogram <- g_histogram + theme_output_histogram()
      if(input$histogram_panel_colorPicker_checkbox){
        g_histogram <- g_histogram + theme(panel.background=element_rect(fill = input$histogram_panel_colorPicker),
                                           plot.title = element_text(hjust = input$histogram_title_location, size=input$histogram_title_text_size),
                                           axis.title.x = element_text(hjust = input$histogram_xtitle_location, size = input$histogram_x_axis_title_size),
                                           axis.title.y = element_text(hjust = input$histogram_ytitle_location, size = input$histogram_y_axis_title_size),
                                           axis.text.x = element_text(size = input$histogram_x_axis_text_size),
                                           axis.text.y = element_text(size = input$histogram_y_axis_text_size)
        )
      }
      else
      { 
        g_histogram <- g_histogram + theme(plot.title = element_text(hjust = input$histogram_title_location, size=input$histogram_title_text_size),
                                           axis.title.x = element_text(hjust = input$histogram_xtitle_location, size = input$histogram_x_axis_title_size),
                                           axis.title.y = element_text(hjust = input$histogram_ytitle_location, size = input$histogram_y_axis_title_size),
                                           axis.text.x = element_text(size = input$histogram_x_axis_text_size),
                                           axis.text.y = element_text(size = input$histogram_y_axis_text_size)
        )
      }
      
    }
    else{
      numlev <- seq(length(unique(df_to_use()[[input$histogram_strata_choices]])))
      #creates a list of cols based on the selected ui of the strata choices.
      cols_line_hist <- paste0("c(", paste0("input$cols_line_hist", numlev, collapse=", "), ")")
      #had to add unique of it made a value for all items in column and not just unique.
      cols_line_hist <-unique(eval(parse(text=cols_line_hist)))
      
      cols_fill_hist <- paste0("c(", paste0("input$cols_fill_hist", numlev, collapse=", "), ")")
      cols_fill_hist <-unique(eval(parse(text=cols_fill_hist)))
      
      if(input$histogram_bin_choice == "Number of Bins"){
        if(input$histogram_add_density_plot){
          g_histogram <- ggplot(df_to_use(), aes(x=df_to_use()[[input$histogram_var]],
                                                 color = df_to_use()[[input$histogram_strata_choices]],
                                                 fill = df_to_use()[[input$histogram_strata_choices]])) +
            geom_histogram(bins=input$histogram_bins,
                           linetype=input$histogram_linetype,
                           alpha=input$histogram_strate_alpha,
                           position=input$histogram_strata_overlap_position,
                           aes(y=..density..)) +
            scale_color_manual(name=input$histogram_legend_title,
                               values=cols_line_hist) +
            scale_fill_manual(name=input$histogram_legend_title,
                              values=cols_fill_hist) +
            labs(col = input$histogram_strata_choices,
                 x=input$histogram_xlabel, 
                 y=input$histogram_ylabel,
                 title = input$histogram_title)
        }else{
          g_histogram <- ggplot(df_to_use(), aes(x=df_to_use()[[input$histogram_var]],
                                                 color = df_to_use()[[input$histogram_strata_choices]],
                                                 fill = df_to_use()[[input$histogram_strata_choices]])) +
            geom_histogram(bins=input$histogram_bins,
                           linetype=input$histogram_linetype,
                           alpha=input$histogram_strate_alpha,
                           position=input$histogram_strata_overlap_position) +
            scale_color_manual(name=input$histogram_legend_title,
                               values=cols_line_hist) +
            scale_fill_manual(name=input$histogram_legend_title,
                              values=cols_fill_hist) +
            labs(col = input$histogram_strata_choices,
                 x=input$histogram_xlabel, 
                 y=input$histogram_ylabel,
                 title = input$histogram_title)
        }
      }
      else if(input$histogram_bin_choice == "Numerical Width of Bins"){
        
        if(input$histogram_add_density_plot){
          g_histogram <- ggplot(df_to_use(), aes(x=df_to_use()[[input$histogram_var]],
                                                 color = df_to_use()[[input$histogram_strata_choices]],
                                                 fill = df_to_use()[[input$histogram_strata_choices]])) +
            geom_histogram(binwidth=as.numeric(input$histogram_binwidth),
                           linetype=input$histogram_linetype,
                           alpha=input$histogram_strate_alpha,
                           position=input$histogram_strata_overlap_position,
                           aes(y=..density..)) +
            scale_fill_manual(name=input$histogram_strata_choices, values=cols_fill_hist) +
            scale_color_manual(values=cols_line_hist, guide = "none") +
            labs(col = input$histogram_strata_choices,
                 x=input$histogram_xlabel, 
                 y=input$histogram_ylabel,
                 title = input$histogram_title)
        }else{
          g_histogram <- ggplot(df_to_use(), aes(x=df_to_use()[[input$histogram_var]],
                                                 color = df_to_use()[[input$histogram_strata_choices]],
                                                 fill = df_to_use()[[input$histogram_strata_choices]])) +
            geom_histogram(binwidth=as.numeric(input$histogram_binwidth),
                           linetype=input$histogram_linetype,
                           alpha=input$histogram_strate_alpha,
                           position=input$histogram_strata_overlap_position) +
            scale_fill_manual(name=input$histogram_strata_choices, 
                              values=cols_fill_hist) +
            scale_color_manual(name=input$histogram_strata_choices,
                               values=cols_line_hist) +
            labs(col = input$histogram_strata_choices,
                 x=input$histogram_xlabel, 
                 y=input$histogram_ylabel,
                 title = input$histogram_title)
        }
      }
      g_histogram <- g_histogram + theme_output_histogram()
      
      if (input$histogram_add_density_plot) {
        g_histogram <- g_histogram + geom_density(alpha = .2, fill = "#FF6666")
      } else {
        g_histogram <- g_histogram
      }
    }
    if (input$histogram_var == "") {
      #just the basic if no inputs are selected
      g_histogram <- g_histogram + labs(title = "Go to Inputs dropdown and select variable to plot") + 
          theme(panel.background = element_rect(fill = input$histogram_panel_colorPicker),
                plot.title = element_text(hjust = input$histogram_title_location, size = input$histogram_title_text_size),
                axis.title.x = element_text(hjust = input$histogram_xtitle_location, size = input$histogram_x_axis_title_size),
                axis.title.y = element_text(hjust = input$histogram_ytitle_location, size = input$histogram_y_axis_title_size),
                axis.text.x = element_text(size = input$histogram_x_axis_text_size),
                axis.text.y = element_text(size = input$histogram_y_axis_text_size),
                legend.position = input$histogram_legend_position)
    } else {
      if (input$histogram_panel_colorPicker_checkbox) {
        g_histogram <- g_histogram + theme(panel.background = element_rect(fill = input$histogram_panel_colorPicker),
                                           plot.title = element_text(hjust = input$histogram_title_location, size = input$histogram_title_text_size),
                                           axis.title.x = element_text(hjust = input$histogram_xtitle_location, size = input$histogram_x_axis_title_size),
                                           axis.title.y = element_text(hjust = input$histogram_ytitle_location, size = input$histogram_y_axis_title_size),
                                           axis.text.x = element_text(size = input$histogram_x_axis_text_size),
                                           axis.text.y = element_text(size = input$histogram_y_axis_text_size),
                                           legend.position = input$histogram_legend_position)
      } else { 
        g_histogram <- g_histogram + theme(plot.title = element_text(hjust = input$histogram_title_location, size = input$histogram_title_text_size),
                                           axis.title.x = element_text(hjust = input$histogram_xtitle_location, size = input$histogram_x_axis_title_size),
                                           axis.title.y = element_text(hjust = input$histogram_ytitle_location, size = input$histogram_y_axis_title_size),
                                           axis.text.x = element_text(size = input$histogram_x_axis_text_size),
                                           axis.text.y = element_text(size = input$histogram_y_axis_text_size),
                                           legend.position = input$histogram_legend_position
        )
      }
    }

  }

  if (isTRUE(input$histogram_axis_confirm)) {
    g_histogram <- g_histogram + coord_cartesian(ylim = c(input$histogram_yaxis_min, input$histogram_yaxis_max))
  }

  if (isTRUE(input$histogram_log_x)) g_histogram <- g_histogram + scale_x_log10()
  if (isTRUE(input$histogram_log_y)) g_histogram <- g_histogram + scale_y_log10()

  g_histogram
}

#create histogram using ggplot
output$HistogramPlot <- renderPlot({
  tryCatch({print(plotHistogramInput())}, error = function(e) {req(FALSE)})
})

#this function is used to the histogram output information out of ggplot.
get_hist <- function(p) {
  d <- ggplot_build(p)$data[[1]]
  data.frame(bin_center = d$x, bin_edge_1 = d$xmin, bin_edge_2 = d$xmax, count = d$y)
}

#out histogram bin information
output$histogram_results_table = renderTable({
  myhist = get_hist(plotHistogramInput())
  #prints out bin center, bin edges, and counts of bin to output
})

#Download Histogram PlotOutput
output$downloadHistogram <- downloadHandler(
  filename = function(){
    paste(input$histogram_download_title, input$histogram_download_radiobuttons, sep="")
  },
  content = function(file){
    ggsave(file, plotHistogramInput())
  }
)


