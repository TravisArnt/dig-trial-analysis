survivalUI <- function() {
    tagList(
        h2("Survival Analysis"),
        
        # Filter dropdowns
        fluidRow(
            box(
                width = 12,
                fluidRow(
                   # column(
                  #      width = 3,
                 #       selectInput(
                 #           "sub_groups",
                 #           "Subgroup",
                 #           choices = c(
                 #               "Sex" = "SEX",
                 #               "Hypertension" = "HYPERTEN",
                 #               "BMI" = "BMI_categories"
                 #           ),
                 #           width = "100%"
                 #       )
                 #   ),
                        
                    column(
                        width = 3,
                        checkboxInput(
                            "surv_ci",
                            "95% CI",
                            FALSE
                            )
                        )
                    )
                )
            ),
        
        ## Survivability Risk 
        fluidRow(
            box(
                title = "Cumulative Mortality",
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
    
    # Survivability code from last assignment
    
    survivability_fit <- survfit(Surv(Month, DEATH == "Death") ~ TRTMT, data = data) 
    
    
    survivability <- summary(survivability_fit, times = 0:59, data.frame = TRUE) %>%
        select(time, n.risk, n.event, surv, strata, lower, upper)
    
    
    survivability <- survivability  %>% 
        separate(strata, into = c("Code","TRTMT"), sep = "=") %>%
        select(-Code) 
    
    survivability <- survivability %>%
        mutate(
            TRTMT = recode(TRTMT, "Treatment" = "Digoxin"),
            mortality_risk = (1 - surv) * 100,
            mortality_lower = (1 - upper) * 100,
            mortality_upper = (1 - lower) * 100) 

    
    output$surv_plot <- renderPlotly({
        
        p <- ggplot(survivability, aes(x = time, y = mortality_risk, colour = TRTMT)) +
            geom_step() +
            labs(x = "Months since randomisation", y = "Mortality Risk (%)", colour = "Treatment") +
            theme_minimal()
        
        if (input$surv_ci) {
            p <- p + geom_ribbon(aes(ymin = mortality_lower, ymax = mortality_upper, fill = TRTMT),
                                 alpha = 0.2, colour = NA)
        }
        
        ggplotly(p)
    })
    
    # Risk Months Table
    output$n_risk_table <- renderReactable({
        risk_table <- survivability %>% 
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
    
    
    
}
