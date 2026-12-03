## Variables for patients_profie Tab
patient_variables <- c(
    "Age (years)" = "AGE",
    "Body Mass Index" = "BMI",
    "Systolic Blood Pressure" = "SYSBP",
    "Diastolic Blood Pressure" = "DIABP",
    "Creatinine" = "CREAT",
    "Potassium" = "KLEVEL"
)

patientsUI <- function() {
    tagList(
        h2("Patient Profile"),
        p("Explore demographic and baseline clinical characteristics"),
 
# KPI cards
fluidRow(
    box(
        width = 3,
        h3(icon("calendar"), " ",
           textOutput("patient_mean_age", inline = TRUE)),
        p("Mean Age (years)")
    ),
    
    box(
        width = 3,
        h3(icon("balance-scale"), " ",
           textOutput("patient_mean_bmi", inline = TRUE)),
        p("Mean BMI")
    ),
    
    box(
        width = 3,
        h3(icon("users"), " ",
           textOutput("patient_male", inline = TRUE)),
        p("Male Participants")
    ),
    
    box(
        width = 3,
        h3(icon("heartbeat"), " ",
           textOutput("patient_mean_sbp", inline = TRUE)),
        p("Mean Systolic BP")
    )
),
        
        # Patient filters
        fluidRow(
            box(
                width = 12,
                title = "Patient Filters",
                
                fluidRow(
                    column(
                        width = 6,
                        selectInput(
                            "patient_variable",
                            "Select Variable",
                            choices = patient_variables,
                            width = "100%"
                        )
                    ),
                    
                    column(
                        width = 6,
                        selectInput(
                            "patient_treatment",
                            "Treatment Group",
                            choices = c(
                                "All" = "All",
                                "Digoxin" = "Treatment",
                                "Placebo" = "Placebo"
                            ),
                            width = "100%"
                        )
                    )
                )
            )
        ),
        
        # Patient distribution plots
        fluidRow(
            box(
                title = "Variable Distribution",
                width = 8,
                plotlyOutput("patient_distribution", height = "350px")
            ),
            
            box(
                title = "Sex Distribution",
                width = 4,
                plotlyOutput("patient_sex_plot", height = "350px")
            )
        ),
        
        # Baseline characteristics table
    p("Continuous variables are presented as mean (SD).
  Missing values are excluded from each calculation."),
        fluidRow(
            box(
                title = "Baseline Characteristics - Full Trial",
                width = 12,
                reactableOutput("patient_summary_table")
            )
        )
    )
}

patientsServer <- function(input, output, session, data) {
    # Filtering function
    patient_data <- reactive({
        
        df <- data
        
        if (!is.null(input$patient_treatment)) {
            if (input$patient_treatment != "All") {
                df <- df %>%
                    filter(TRTMT == input$patient_treatment)
            }
        }
        
        df
    })
    
    # Mean age
    output$patient_mean_age <- renderText({
        df <- patient_data()
        round(mean(df$AGE, na.rm = TRUE), 1)
    })
    
    # Mean BMI
    output$patient_mean_bmi <- renderText({
        df <- patient_data()
        round(mean(df$BMI, na.rm = TRUE), 1)
    })
    
    # Male participants
    output$patient_male <- renderText({
        df <- patient_data()
        
        paste0(
            round(mean(df$SEX == "Male", na.rm = TRUE) * 100, 1),
            "%"
        )
    })
    
    # Mean systolic blood pressure
    output$patient_mean_sbp <- renderText({
        df <- patient_data()
        round(mean(df$SYSBP, na.rm = TRUE), 1)
    })
    
    # Variable distribution plot
    output$patient_distribution <- renderPlotly({
        
        df <- patient_data()
        
        if (is.null(input$patient_variable)) {
            return(NULL)
        }        
        # Select the variable from the dropdown
        df$Selected <- df[[input$patient_variable]]
        
        # Get the variable label
        variable_label <- names(patient_variables)[
            patient_variables == input$patient_variable
        ]
        
        # Treatment colour
        bar_colour <- if (input$patient_treatment == "All") {
            "grey50"
        } else {
            trt_colours[input$patient_treatment]
        }
        
        p <- ggplot(df, aes(x = Selected)) +
            geom_histogram(
                bins = 30,
                fill = bar_colour,
                colour = "white",
                na.rm = TRUE
            ) +
            labs(
                x = variable_label,
                y = "Number of patients"
            ) +
            theme_dig()
        
        ggplotly(p)
    })
    # Sex distribution plot
    output$patient_sex_plot <- renderPlotly({
        
        df <- patient_data()
        
        sex_data <- df %>%
            count(SEX)
        
        plot_ly(
            sex_data,
            labels = ~SEX,
            values = ~n,
            type = "pie",
            hole = 0.5,
            textinfo = "label+percent",
            marker = list(
                colors = c("grey45", "grey75")
            )
        )
    })
    
    # Mean and standard deviation
    mean_sd <- function(x) {
        paste0(
            round(mean(x, na.rm = TRUE), 2),
            " (",
            round(sd(x, na.rm = TRUE), 2),
            ")"
        )
    }
    
    # Patient characteristics summary
    patient_summary <- function(df) {
        c(
            mean_sd(df$AGE),
            mean_sd(df$BMI),
            mean_sd(df$SYSBP),
            mean_sd(df$DIABP),
            mean_sd(df$CREAT),
            mean_sd(df$KLEVEL)
        )
    }
    # Baseline characteristics table
    output$patient_summary_table <- renderReactable({
        
        digoxin <- data %>%
            filter(TRTMT == "Treatment")
        
        placebo <- data %>%
            filter(TRTMT == "Placebo")
        
        summary_table <- data.frame(
            Characteristic = c(
                "Age (years)",
                "Body Mass Index",
                "Systolic Blood Pressure",
                "Diastolic Blood Pressure",
                "Creatinine",
                "Potassium"
            ),
            Digoxin = patient_summary(digoxin),
            Placebo = patient_summary(placebo),
            Overall = patient_summary(data)
        )
        
        reactable(
            summary_table,
            striped = TRUE,
            bordered = TRUE,
            pagination = FALSE
        )
    })
    
}
