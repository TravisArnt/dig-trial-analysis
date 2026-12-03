# Treatment arms colours
trt_colours <- c(
    "Digoxin"   = "deepskyblue4", 
    "Placebo"   = "darkorange3",   
    "Treatment" = "deepskyblue4"    # same as Digoxin, for plots not yet recoded
)

# Plots theme
theme_dig <- function() {
    theme_minimal(base_size = 13) +
        theme(
            plot.title    = element_text(face = "bold", size = 14, colour = "grey3"),
            axis.title    = element_text(colour = "grey3"),
            axis.text     = element_text(colour = "grey3"),
            legend.position = "top",
            legend.title    = element_text(face = "bold")
        )
}


