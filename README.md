
# DIG Trial Explorer

The application explores the DIG Trial dataset of 6,800 patients, focusing on patient characteristics, clinical outcomes and survival analysis.

## Live Application

[View Shiny Dashboard](https://ca7nap-tint0htoo-arnt.shinyapps.io/dig-trial-explorer/)

## Dashboard Features

- **Overview:** Trial population, clinical outcomes and interactive filters.
- **Patient Profile:** Demographic and baseline clinical characteristics.
- **Treatment Outcomes:** Clinical outcome comparisons between digoxin and placebo.
- **Survival Analysis:** Kaplan–Meier curves, confidence intervals and number-at-risk table.
- **About & Data:** Trial information, interactive dataset and CSV download.

## Project Structure

```text
dig_trial_analysis/
├── app.R
├── dashboard_ui.R
├── dashboard_server.R
├── README.md
├── .gitignore
├── docs/
├── data/
│   └── DIG.csv
└── R/
    ├── data_preparation.R
    ├── style.R
    ├── overview.R
    ├── patients_profile.R
    ├── outcomes.R
    ├── survival.R
    └── about.R
```

The application uses a modular structure with separate UI and server functions, centralised data preparation and shared visualisation styles.

## Installation and Usage

Clone the repository and open the project directory in RStudio.

Install the required packages:

```r
install.packages(c(
    "shiny", "shinydashboard", "ggplot2",
    "dplyr", "reactable", "plotly",
    "survival", "tidyr", "htmltools"
))
```

Run the application:

```r
shiny::runApp()
```

## Collaboration

This project was developed collaboratively using Git and GitHub through feature branches, incremental commits, pull requests and code reviews.

## References

- DIG Trial dataset and codebook provided in the module.
- [Shiny Documentation](https://shiny.posit.co/r/)
- [Shiny UI Components](https://shiny.posit.co/r/components/)
- [Shiny Layouts](https://shiny.posit.co/r/layouts/)
- [Shinydashboard Documentation](https://rstudio.github.io/shinydashboard/)
- [AdminLTE Documentation](https://adminlte.io/themes/AdminLTE/documentation/)
- [Shiny Hosting and Deployment](https://shiny.posit.co/r/deploy.html)
