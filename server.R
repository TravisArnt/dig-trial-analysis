server <- function(input, output, session) {
    aboutServer(output,cleaned_dig)
    overviewServer(input,output,session,cleaned_dig)
    outcomesServer(input,output,session,cleaned_dig)
    survivalServer(input,output,session,cleaned_dig)
    # later 
    # aboutSuvival()
    
    # outcomes()
    
    
}