library(shiny)


shinyUI(fluidPage(
  titlePanel("Sample size for biological variability studies: simulation"),
  
  sidebarLayout(position = "left",
                sidebarPanel( h2("Inputs"),
                              h3("Type of data and results"),
                              
                              
                              radioButtons(inputId="choice",
                                           label = "Data type", 
                                           choices = c("Normal", "Log-Normal")),
                              conditionalPanel(
                                condition="input.choice=='Normal'",
                                radioButtons(inputId="choice2",
                                           label = "SD or CV",
                                           choices=c("SD", "CV"))),
                              radioButtons(inputId="choice3",
                                           label = "Results type", 
                                           choices = c("Simulation performance", "BVS results")),
                              
                              h3("Sample size"),
                                numericInput("n1", "Number of participants", 20, min=2, max=500, step=1),
                                numericInput("n2", "Number of observations", 4, min=2, max=100, step=1),
                                numericInput("n3", "Number of assessments", 2, min=2, max=20, step=1),
                              h3("Variability estimates"),
                              conditionalPanel(
                                condition = "input.choice2 == 'CV'|| input.choice=='Log-Normal'",
                                numericInput("cva", "Analytical variability (CV %)", 5, min=1.0, max=40, step=0.1)),
                              conditionalPanel(
                                condition = "input.choice2 == 'CV'|| input.choice=='Log-Normal'",
                                numericInput("cvi", "Within-individual variability (CV %)", 10, min=2, max=60, step=0.1)),
                              conditionalPanel(
                                condition = "input.choice2 == 'CV'|| input.choice=='Log-Normal'",
                                numericInput("cvg", "Between-individual variability (CV %)", 20, min=2, max=100, step=0.1)),
                              
                              conditionalPanel(
                                condition = "input.choice2 == 'SD'&& input.choice=='Normal'",
                                numericInput("sda", "Analytical SD", 0.5, min=0.1, max=10000, step=0.01)),
                              conditionalPanel(
                                condition = "input.choice2 == 'SD'&& input.choice=='Normal'",
                                numericInput("sdi", "Within-individual SD", 1.0, min=0.2, max=10000, step=0.01)),
                              conditionalPanel(
                                condition = "input.choice2 == 'SD'&& input.choice=='Normal'",
                                numericInput("sdg", "Between-individual SD", 2.0, min=0.2, max=100000, step=0.01)),
                              h3("Other information"),
                              numericInput("alpha", "Alpha", 5, min=1, max=100, step=1),
                              conditionalPanel(
                                condition = "input.choice == 'Normal'",
                                numericInput("mean1", "Mean", 10.0, step=0.1)),
                              conditionalPanel(
                                condition = "input.choice == 'Log-Normal'",
                                numericInput("mean2", "Mean on log scale", 10, step=0.1)),
                              numericInput("sims", "Number of simulations", 10),
                              numericInput("seed", "Set seed", 1)
                              
                              
                              
                ),
                
                mainPanel(h1("Results"),
                          h3("Please increase the number of simulations and wait for results to be generated."),
                          
                         
                          conditionalPanel(
                            condition = "input.choice == 'Normal' && input.choice3=='Simulation performance'", uiOutput("table1")),
                          conditionalPanel(
                            condition = "input.choice == 'Normal' && input.choice3=='BVS results'", uiOutput("table2")),
                          conditionalPanel(
                            condition = "input.choice == 'Log-Normal' && input.choice3=='Simulation performance'", uiOutput("table3")),
                          conditionalPanel(
                            condition = "input.choice == 'Log-Normal' && input.choice3=='BVS results'", uiOutput("table4"))
                          )
)))
