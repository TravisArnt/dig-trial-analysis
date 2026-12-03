survivalUI <- function() {
    tagList(
        h2("Survival Analysis"),
        p("Explore survival probabilities and cumulative mortality over time across treatment groups and patient subgroups"),
        
        # Filter dropdowns
        fluidRow(
            box(
                width = 12,
                fluidRow(
                    column(
                        width = 3,
                        selectInput(
                            "surv_subgroups",
                            "Subgroup",
                            choices = list(
                                "All Patients" = "all",
                                "Sex" = c("Male" = "male", "Female" = "female"),
                                "Hypertension" = c("Patients with Hypertension" = "Yes", "Patients without Hypertension" = "No")
                            ),
                            width = "100%"
                        )
                    ),
                        
                    column(
                        width = 3,
                        checkboxInput(
                            "surv_ci",
                            "95% CI",
                            FALSE
                            )
                        ),
                    
                    column(
                        width = 3,
                        radioButtons(
                            "surv_scale",
                            "Show",
                            choices = c("Survival" = "surv", "Mortality" = "mort"),
                            selected = "mort",
                            inline = TRUE     
                        )
                    )
                )
            ),
            
            box(
                title = "Key finding",
                width = 12,
                background = "light-blue",
                textOutput("surv_key_finding")
                )
            ),
        
        ## Survivability Risk 
        fluidRow(
            box(
                title = "Kaplan-Meier Curve",
                width = 12,
                plotlyOutput("surv_plot", height = "350px")
            ),
            box(
                title = "Number at risk",
                width = 12,
                reactableOutput("n_risk_table")
            )
        )
   ) 
    
}


survivalServer <- function(input,output,session, data) {
    
    # Subgroups filter
    surv_data <- reactive ({
        switch(input$surv_subgroups,
               "all" = data,
               "male" = data %>% filter(SEX == "Male"),
               "female" = data %>% filter(SEX == "Female"),
               "Yes" = data %>% filter(HYPERTEN == "Yes"),
               "No" = data %>% filter(HYPERTEN == "No"))
    })
    
    # Survivability code from last assignment
    survivability <- reactive({
        fit <- survfit(
            Surv(DEATHDAY / 30, DEATH == "Death") ~ TRTMT,
            data = surv_data()
        ) 
    
    summary(fit, times = 0:59, data.frame = TRUE) %>%
        select(time, n.risk, n.event, surv, strata, lower, upper) %>%
        separate(strata, into = c("Code","TRTMT"), sep = "=") %>%
        select(-Code) %>%
        mutate(
            TRTMT = recode(TRTMT, "Treatment" = "Digoxin"),
            mortality_risk = (1 - surv) * 100,
            mortality_lower = (1 - upper) * 100,
            mortality_upper = (1 - lower) * 100) 
    })
    
    # Survival x Mortality risk plot
    output$surv_plot <- renderPlotly({
        
        df <- survivability()
        
        if (input$surv_scale == "surv") {
            df$y    <- df$surv  * 100
            df$y_lo <- df$lower * 100
            df$y_hi <- df$upper * 100
            y_lab   <- "Survival (%)"
        } else {
            df$y    <- df$mortality_risk
            df$y_lo <- df$mortality_lower
            df$y_hi <- df$mortality_upper
            y_lab   <- "Cumulative mortality (%)"
        }
        
        p <- ggplot(df, aes(x = time, y = y, colour = TRTMT)) +
            geom_step() +
            labs(x = "Months since randomisation", y = y_lab, colour = "Treatment") +
            scale_colour_manual(values = trt_colours) +
            theme_dig()
        
        if (input$surv_ci) {
            p <- p + geom_ribbon(aes(ymin = y_lo, ymax = y_hi, fill = TRTMT),
                                 alpha = 0.2, colour = NA, show.legend = FALSE)
        }
        
        ggplotly(p)
    })
    
    # Risk Months Table
    output$n_risk_table <- renderReactable({
        risk_table <- survivability() %>% 
            filter(time %in% c(0,12,24,36,48,59)) %>%
            select(TRTMT, time, n.risk) %>%
            pivot_wider(
                names_from = time,
                values_from = n.risk,
                names_prefix = "Month "
            ) %>%
            rename(Treatment = TRTMT)
        reactable(risk_table)
    })
    
    output$surv_key_finding <- renderText({
        df <- survivability() %>% filter(time == 36)
        
        dig <- df %>% filter(TRTMT == "Digoxin")
        pla <- df %>% filter(TRTMT == "Placebo")
        
        diff_perce <- round(dig$mortality_risk - pla$mortality_risk, 1)
        
        group_label <- switch(input$surv_subgroups,
                              "all"    = "all patients",
                              "male"   = "male patients",
                              "female" = "female patients",
                              "Yes"    = "patients with hypertension",
                              "No"     = "patients without hypertension"
        )
        
        paste0(
            "In ", group_label, ", cumulative mortality at 36 months was ",
            round(dig$mortality_risk, 1), "% with digoxin vs ",
            round(pla$mortality_risk, 1), "% with placebo (difference ", diff_perce, " percentage points).") 
    })
    
}
