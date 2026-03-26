shinyUI(fluidPage(
  titlePanel("Confidence Intervals for variability estimates"),
  
  sidebarLayout(position = "left",
    sidebarPanel( 
     radioButtons(inputId="graphval",
                label = "Display", 
               choices = c("Graph", "Values")),
      
      
      h4("Inputs"),
                  helpText("Choose the data type, and values you would like to look at"),
                  
                  h4("Type of data and results"),

      numericInput("alpha", "Alpha", 5, min=1, max=100, step=1),
      radioButtons(inputId="choice",
                         label = "Data type", 
                         choices = c("Normal", "Log-Normal")),
     conditionalPanel(
       condition = "input.choice == 'Normal'",
       radioButtons(inputId="choice3",
                    label = "Input for CV or SD",
                    choices=c("CV", "SD"))),
     conditionalPanel(
       condition = "input.choice == 'Log-Normal'",
       radioButtons(inputId="choice3A",
                    label = "Input",
                    choices=c("CV"))),
     conditionalPanel(
        condition = "input.choice == 'Log-Normal'",
        radioButtons(inputId="choice2",
                    label = "Results for CV or SD",
                    choices=c("CV", "SD"))),

                      
      conditionalPanel(
        condition = "input.graphval == 'Graph'",         
        h4("Sample size to change and range"),
      selectInput("var", 
                  label = "Variable",
                  choices = list("Number of participants", "Number of observations",
                                 "Number of assessments"),
                  selected = "Number of participants")),
    
      
      conditionalPanel(
       condition = "input.var == 'Number of participants' && input.graphval=='Graph'",
      sliderInput("rangen1", 
                label = "Range of interest:",
                min = 2, max = 500, value = c(2, 500))),
        conditionalPanel(
          condition = "input.var == 'Number of observations' && input.graphval=='Graph'",
          sliderInput("rangen2", 
                      label = "Range of interest:",
                      min = 2, max = 100, value = c(2, 100))),
      conditionalPanel(
          condition = "input.var == 'Number of assessments'&& input.graphval=='Graph'",
          sliderInput("rangen3", 
                      label = "Range of interest:",
                      min = 2, max = 20, value = c(2, 20))),
      
      conditionalPanel(
        condition = "input.graphval=='Graph' ",
               h4("Fixed values of other variables"),
      conditionalPanel(
        condition = "input.var != 'Number of participants'",
      numericInput("n1", "Number of participants", 20, min=2, max=500, step=1)),
      conditionalPanel(
        condition = "input.var != 'Number of observations'",
        numericInput("n2", "Number of observations", 10, min=2, max=100, step=1)),
      conditionalPanel(
        condition = "input.var != 'Number of assessments'",
        numericInput("n3", "Number of assessments", 2, min=2, max=20, step=1)),
      conditionalPanel(
        condition = "(input.var != 'Analytical variability (CV %)' && input.choice3!='SD')||(input.var != 'Analytical variability (CV %)' && input.choice=='Log-Normal')",
        numericInput("sa", "Analytical variability (CV %)", 5, min=2, max=40, step=0.1)),
      conditionalPanel(
        condition = "(input.var != 'Within-individual variability (CV %)' && input.choice3!='SD')||(input.var != 'Within-individual variability (CV %)' && input.choice=='Log-Normal')",
        numericInput("si", "Within-individual variability (CV %)", 10, min=2, max=60, step=0.1)),
      conditionalPanel(
        condition = "(input.var != 'Between-individual variability (CV %)' && input.choice3!='SD')||(input.var != 'Between-individual variability (CV %)' && input.choice=='Log-Normal')",
        numericInput("sg", "Between-individual variability (CV %)", 20, min=2, max=100, step=0.1)),
      conditionalPanel(
        condition = "input.choice == 'Log-Normal' || input.choice3!='SD'",
        numericInput("mean", "Mean", 10)),
      conditionalPanel(
        condition = "input.var != 'Analytical variability (CV %)' && input.choice3=='SD' && input.choice=='Normal'",
        numericInput("sda", "Analytical variability (SD)", 0.5, min=0.02, max=40, step=0.1)),
      conditionalPanel(
        condition = "input.var != 'Within-individual variability (CV %)' && input.choice3=='SD' && input.choice=='Normal'",
        numericInput("sdi", "Within-individual variability (SD)", 1.0, min=0.02, max=60, step=0.1)),
      conditionalPanel(
        condition = "input.var != 'Between-individual variability (CV %)' && input.choice3=='SD' && input.choice=='Normal'",
        numericInput("sdg", "Between-individual variability (SD)", 2.0, min=0.02, max=100, step=0.1))),
      

      conditionalPanel(
        condition = "input.graphval=='Values'",
        h4("Input values"),
          numericInput("ln1", "Number of participants", 20, min=2, max=500, step=1),
          numericInput("ln2", "Number of observations", 10, min=2, max=100, step=1),
          numericInput("ln3", "Number of assessments", 2, min=2, max=20, step=1),
        conditionalPanel(
          condition = "input.choice3!='SD'||input.choice == 'Log-Normal'",
          numericInput("lsa", "Analytical variability (CV %)", 5, min=2, max=40, step=0.1)),
        conditionalPanel(
          condition = "input.choice3!='SD'||input.choice == 'Log-Normal'",
          numericInput("lsi", "Within-individual variability (CV %)", 10, min=2, max=60, step=0.1)),
        conditionalPanel(
          condition = "input.choice3!='SD'||input.choice == 'Log-Normal'",
          numericInput("lsg", "Between-individual variability (CV %)", 20, min=2, max=100, step=0.1)),
        conditionalPanel(
          condition = "input.choice3!='SD'||input.choice == 'Log-Normal'",
          numericInput("lmean", "Mean", 10)),
        conditionalPanel(
          condition = "input.choice3=='SD'&& input.choice=='Normal'",
          numericInput("lsda", "Analytical variability (SD)", 0.5, min=0.02, max=40, step=0.1)),
        conditionalPanel(
          condition = "input.choice3=='SD'&& input.choice=='Normal'",
          numericInput("lsdi", "Within-individual variability (SD)", 1.0, min=0.02, max=60, step=0.1)),
        conditionalPanel(
          condition = "input.choice3=='SD'&& input.choice=='Normal'",
          numericInput("lsdg", "Between-individual variability (SD)", 2.0, min=0.02, max=100, step=0.1)))
     
      
      
          
    ),
    
    mainPanel(h1("Results"),
             # textOutput("text1"),
             # textOutput("text2"),
             
             conditionalPanel(condition = "input.graphval == 'Graph'&& input.choice=='Log-Normal'",
              conditionalPanel(
                condition = "input.graphval == 'Graph' && input.choice2 == 'SD' ", plotOutput("plot1")),
              conditionalPanel(
                condition = "input.graphval == 'Graph' && input.choice2 == 'SD'", plotOutput("plot2")),
              conditionalPanel(
                condition = "input.graphval == 'Graph' && input.choice2 == 'SD' ", plotOutput("plot3")),
              conditionalPanel(
                condition = "input.graphval == 'Graph' && input.choice2 == 'CV'", plotOutput("plot7")),
              conditionalPanel(
                condition = "input.graphval == 'Graph' && input.choice2 == 'CV'", plotOutput("plot8")),
              conditionalPanel(
                condition = "input.graphval == 'Graph' && input.choice2 == 'CV'", plotOutput("plot9"))
             ),
             
             conditionalPanel(condition = "input.graphval == 'Values'&& input.choice=='Log-Normal'",
             conditionalPanel(
               condition = "input.graphval == 'Values' && input.choice2 == 'SD' ", uiOutput("table3")),
             conditionalPanel(
               condition = "input.graphval == 'Values' && input.choice2 == 'CV'", uiOutput("table4"))
                              ),
             
             conditionalPanel(condition = "input.graphval == 'Graph'&& input.choice=='Normal'",
             conditionalPanel(
                condition = "input.choice3=='CV'", plotOutput("plot4")),
              conditionalPanel(
                condition = "input.choice3=='CV'", plotOutput("plot5")),
              conditionalPanel(
                condition = "input.choice3=='CV'", plotOutput("plot6")),
             conditionalPanel(
               condition = "input.choice3=='SD'", plotOutput("plot4A")),
             conditionalPanel(
               condition = "input.choice3=='SD'", plotOutput("plot5A")),
             conditionalPanel(
               condition = "input.choice3=='SD'", plotOutput("plot6A"))
             ),
             
             conditionalPanel(condition = "input.graphval == 'Values'&& input.choice=='Normal'",
            conditionalPanel(
               condition = "input.choice3=='SD'", uiOutput("table1")),
            conditionalPanel(
              condition = "input.choice3=='CV'", uiOutput("table2"))
             )

      
    ))))

