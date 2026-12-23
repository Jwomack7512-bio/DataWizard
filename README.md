# DataWizard

DataWizard is an R/Shiny application for exploring data, making plots, and running statistical tests without writing code.

**[Try it in your browser](https://jwomack7512.shinyapps.io/DataWizard/)**

![Box plot of the iris dataset in DataWizard](docs/images/boxplot.png)

## What it does

| Area | Included |
| --- | --- |
| **Data** | Import CSV, text, and Excel files; filter, sort, edit, and transform; download the result |
| **Plots** | Scatter, line, histogram, box, violin, bar, and forest plots |
| **Group comparisons** | t-test, Wilcoxon, and chi-squared tests, with the steps and supporting graphs shown |
| **Models** | Multiple linear regression, logistic regression, and ANOVA |
| **Survival analysis** | Kaplan-Meier curves and Cox regression |
| **Tables** | Summary statistics tables |

## Run it yourself

1. Install [R](https://cran.r-project.org/) and, optionally, [RStudio](https://posit.co/download/rstudio-desktop/).
2. Download or clone this repository.
3. Install the required packages:

   ```r
   packages <- c(
     "agricolae", "bsplus", "cmprsk", "colourpicker", "data.table", "dplyr",
     "DT", "finalfit", "forestplot", "ggplot2", "ggpmisc", "gplots",
     "gridExtra", "gtsummary", "nortest", "plotly", "RColorBrewer", "readxl",
     "reshape2", "rhandsontable", "shiny", "shinyBS", "shinydashboard",
     "shinydashboardPlus", "shinyjqui", "shinyjs", "shinythemes",
     "shinyWidgets", "sjlabelled", "sjmisc", "sjPlot", "survival", "survminer",
     "tableone", "tidyverse", "vcd"
   )
   install.packages(setdiff(packages, rownames(installed.packages())))
   ```

   Two more packages were removed from CRAN in 2026, so install their last released versions from the CRAN archive. On Windows this may need [Rtools](https://cran.r-project.org/bin/windows/Rtools/).

   ```r
   install.packages("remotes")
   remotes::install_version("dynpred", "0.1.2")
   remotes::install_version("survMisc", "0.5.6")
   ```

4. From the project folder, start the app:

   ```r
   shiny::runApp()
   ```

## License

MIT. See [LICENSE](LICENSE).
