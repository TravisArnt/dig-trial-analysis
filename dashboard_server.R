server <- function(input, output, session) {
    overviewServer(input,output,session,cleaned_dig)
    patientsServer(input, output, session, cleaned_dig)
    outcomesServer(input,output,session,cleaned_dig)
    survivalServer(input,output,session,cleaned_dig)
    aboutServer(output,cleaned_dig)
    
}