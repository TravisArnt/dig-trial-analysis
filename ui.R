ui <- dashboardPage(skin='black',
    dashboardHeader(title = "DIG Trial Explorer",titleWidth = 250),
    dashboardSidebar(
        width = 170,
        sidebarMenu(
            menuItem("Overview", tabName = "overview",
                     icon = icon("dashboard")),
            menuItem("Patient Profile", tabName = "patients",
                     icon = icon("users")),
            menuItem("Treatment Outcomes", tabName = "outcomes",
                     icon = icon("chart-bar")),
            menuItem("Survival Analysis", tabName = "survival",
                     icon = icon("heartbeat")),
            menuItem("About & Data", tabName = "about",
                     icon = icon("info-circle"))
        )
    ),
    
    dashboardBody(
        tabItems(
            tabItem(tabName = "overview", overviewUI()),
            tabItem(tabName = "patients", patientsUI()),
            tabItem(tabName = "outcomes", outcomesUI()),
            tabItem(tabName = "survival", survivalUI()),
            tabItem(tabName="about",aboutUI())
        )
    )
)

# Keep the sidebar and header fixed
# Reference: https://adminlte.io/themes/AdminLTE/documentation/
ui <- htmltools::tagAppendAttributes(ui, class = "fixed")
