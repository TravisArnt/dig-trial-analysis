overviewUI <- function() {
    tagList(
        h2("Overview"),
        p("Explore the DIG Trial population and overall clinical outcomes"),

# KPI cards

fluidRow(
    box(
        width = 3,
        h3(icon("users"), " ",
           textOutput("total_patients", inline = TRUE),
           align = "center"),
        p("Participants", align = "center")
    ),
    
    box(
        width = 3,
        h3(icon("medkit"), " ",
           textOutput("total_treatment", inline = TRUE),
           align = "center"),
        p("Digoxin", align = "center")
    ),
    
    box(
        width = 3,
        h3(icon("flask"), " ",
           textOutput("total_placebo", inline = TRUE),
           align = "center"),
        p("Placebo", align = "center")
    ),
    
    box(
        width = 3,
        h3(icon("heartbeat"), " ",
           textOutput("mortality_rate", inline = TRUE),
           align = "center"),
        p("Mortality", align = "center")
    )
),
        # Filter dropdowns
        fluidRow(
            box(
                width = 12,
                title = "Patient Filters",
                
                fluidRow(
                    column(
                        width = 3,
                        sliderInput(
                            "age_range",
                            "Age Range (years)",
                            min = 18,
                            max = 100,
                            value = c(18, 100),
                            step = 1,
                            ticks = FALSE,
                            width = "100%"
                        )
                    ),
                    
                    column(
                        width = 3,
                        selectInput(
                            "sex",
                            "Sex",
                            choices = c("All", "Male", "Female"),
                            width = "100%"
                        )
                    ),
                    
                    column(
                        width = 3,
                        selectInput(
                            "treatment",
                            "Treatment Group",
                            choices = c(
                                "All",
                                "Digoxin",
                                "Placebo"
                            ),
                            width = "100%"
                        )
                    ),
                    
                    column(
                        width = 3,
                        br(),
                        actionButton(
                            "reset_filters",
                            "Reset Filters",
                            icon = icon("refresh")
                        )
                    )
                )
            )
        ),
        
        # Overall clinical outcomes and insights
        fluidRow(
            box(
                title = "Overall Clinical Outcomes",
                width = 8,
                plotlyOutput("overview_outcome_plot", height = "350px")
            ),
            
            box(
                title = "Key Clinical Insights",
                width = 4,
                background = "light-blue",
                textOutput("overview_insight")
            )
        )
    )
    
}


overviewServer <- function(input,output,session, data) {
    
    # Filtering function
    filtered_dig <- reactive({
        
        # Age filter
        df<- data  %>%
            filter(
                AGE >= input$age_range[1],
                AGE <= input$age_range[2]
            )
        # Sex filter
        if (input$sex!= "All"){
            df <- df  %>%
                filter(SEX == input$sex)
        }
        
        # Clinical subgroup
        if (input$treatment != "All") {
            selected_treatment <- if (input$treatment == "Digoxin") {
                "Treatment"
            } else {
                "Placebo"
            }
            
            df <- df %>%
                filter(TRTMT == selected_treatment)
        }
        df
    })
   
    # Four KPI cards
    output$total_patients <- renderText({
        format(nrow(filtered_dig()), big.mark = ",")
    })
    
    output$total_treatment <- renderText({
        format(
            sum(filtered_dig()$TRTMT == "Treatment", na.rm = TRUE),
            big.mark = ","
        )
    })
    
    output$total_placebo <- renderText({
        format(
            sum(filtered_dig()$TRTMT == "Placebo", na.rm = TRUE),
            big.mark = ","
        )
    })
    
    output$mortality_rate <- renderText({
        df <- filtered_dig()
        
        if (nrow(df) == 0) return("N/A")
        
        paste0(
            round(mean(df$DEATH == "Death", na.rm = TRUE) * 100, 1),
            "%"
        )
    })
    
    # Reset filters button 
    observeEvent(input$reset_filters, {
        updateSliderInput(
            session, "age_range",
            value = c(18, 100)
        )
        
        updateSelectInput(
            session, "sex",
            selected = "All"
        )
        
        updateSelectInput(
            session, "treatment",
            selected = "All"
        )
    })
    
    # Overall clinical outcomes plot
    output$overview_outcome_plot <- renderPlotly({
        
        df <- filtered_dig()
        
        plot_data <- data.frame(
            Outcome = c(
                "Mortality",
                "Hospitalization",
                "HF Hospitalization"
            ),
            Count = c(
                sum(df$DEATH == "Death", na.rm = TRUE),
                sum(df$HOSP == "Yes", na.rm = TRUE),
                sum(df$WHF == "Yes", na.rm = TRUE)
            )
        )
        
        # Select colour based on treatment filter
        bar_colour <- if (input$treatment == "All") {
            "grey50"
        } else {
            trt_colours[input$treatment]
        }
        
        p <- ggplot(plot_data, aes(x = Outcome, y = Count)) +
            geom_col(fill = bar_colour, width = 0.6) +
            labs(
                x = NULL,
                y = "Number of patients"
            ) +
            theme_dig()
        
        ggplotly(p)
        
    })
    
    # Key clinical insights
    output$overview_insight <- renderText({
        
        df <- filtered_dig()
        
        if (nrow(df) == 0) {
            return("No patients match the selected filters.")
        }
        
        mortality <- round(
            mean(df$DEATH == "Death", na.rm = TRUE) * 100, 1
        )
        
        hospitalization <- round(
            mean(df$HOSP == "Yes", na.rm = TRUE) * 100, 1
        )
        
        worsening_hf <- round(
            mean(df$WHF == "Yes", na.rm = TRUE) * 100, 1
        )
        
        paste0(
            "Among selected patients, ",
            mortality, "% died, ",
            hospitalization, "% experienced hospitalization, and ",
            worsening_hf, "% were hospitalized for worsening heart failure."
        )
    })
    }
