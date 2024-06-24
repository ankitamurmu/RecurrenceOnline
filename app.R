library(shiny)
library(shinythemes)
library(ggplot2)  # For plotting
library(h2o)
h2o.init() # run h2o cluster
library(bslib)  # Import bslib library for defining custom themes


# Load models
chemo_models <- list()
nochemo_models <- list()

for (i in 1:4) {
  model_path <- paste0("D:/PhD%20work/SEER/Shiny%20app/RecurrenceOnline/chemo_h2o_models/chemo_", i)
  chemo_models[[i]] <- h2o.loadModel(URLdecode(model_path))
}
for (i in 1:7) {
  model_path <- paste0("D:/PhD%20work/SEER/Shiny%20app/RecurrenceOnline/nochemo_h2o_models/nochemo_", i)
  nochemo_models[[i]] <- h2o.loadModel(URLdecode(model_path))
}


#chemo_models <- h2o.loadModel("D:/PhD work/SEER/Shiny app/RecurrenceOnline/chemo_1")
############################UI#####################################################
#add custom theme 

#define user interface

ui <- fluidPage(
  theme = bs_theme(version = 4, bootswatch = "flatly"), # Apply bs_theme from bslib
  navbarPage("Recurrence Online: Predict the Effect of Chemotherapy", # title of the page
             tabsetPanel(
               tabPanel("Analysis",
                        sidebarLayout(
                          fluid = TRUE,
                          sidebarPanel(
                            h2("Enter Patient Data:", style = "font-size: 18px;"),  # Increase font size here
                            tags$style(HTML(".variable-input { font-size: 3px; }")),  # Define CSS class for font size of variable inputs
                            layout_columns(
                              col_widths = 3,
                                textInput("PatientID", "Patient ID", ""),
                                textInput("Histology", "Histology", ""),
                                numericInput("Size", "Tumor Size", ""),
                                h6("Tumor Size must be measured in mm."), # Add instruction for tumor size below
                                radioButtons("HER2", "HER2 Status", choices = c("0", "1", "NA")),
                                radioButtons("ESR1", "Estrogen Receptor Status", choices = c("0", "1", "NA")),
                                radioButtons("PGR", "Progesterone Receptor Status", choices = c("0", "1", "NA")),
                                numericInput("No_of_LN", "Number of lymph nodes investigated", ""),
                                numericInput("No_of_posLN", "Number of positive lymph nodes", "")
                              ),
                              column(
                                selectInput("Stage", "Stage", choices = c("Select", "1", "2", "3", "4")),
                                selectInput("Grade", "Grade", choices = c("Select", "1", "2", "3", "4")),
                                selectInput("T", "T", choices = c("Select", "1", "2", "3", "4")),
                                selectInput("M", "M", choices = c("Select", "0", "1")),
                                numericInput("Age", "Age", value = 50, min = 0, max = 100),
                                h6("Age must be between 18 and 100."), # Add instruction for age below
                                radioButtons("First_malig", "First Malignancy", choices = c("0", "1", "NA")),
                                radioButtons("Sex", "Sex", choices = c("0", "1")),
                                selectInput("Race", "Race", choices = c("Select", "1", "2", "3")),
                                radioButtons("Surgery", "Surgery", choices = c("0", "1")),
                                radioButtons("Chemo", "Chemotherapy", choices = c("0", "1")),
                                numericInput("Diag_Year", "Year of diagnosis", "")
                              )
                            ),
                            actionButton("resetbutton", "Reset", icon = icon("refresh")),
                            actionButton("submitbutton", "Submit", icon = icon("play"),
                                         style = "color: #fff; background-color: #337ab7; border-color: #2e6da4")
                          ),
                          mainPanel(
                            tags$label(h3('Status/Output')), # Status/Output Text Box
                            verbatimTextOutput('contents'),
                            tableOutput('tabledata') # Prediction results table
                          )
                        )
               ),
               tabPanel("About",
                        h4("Content")
                        # Add content for other tabs here
               ),
               tabPanel("Download"),
               tabPanel("Cite us"),
               tabPanel("Contact")
             )
  )


############################SERVER#####################################################

# Define the server logic
server <- function(input, output) {
  
  # Reactive expression to create the dataset
  datasetInput <- eventReactive(input$submitbutton,{
    # Create data frame from inputs
    df <- data.frame(
      PatientID = input$Patient.ID,
      Histology = input$Histology,
      Size = input$Size,
      HER2 = input$HER2.Status,
      ESR1 = input$Estrogen.Receptor.Status,
      PGR = input$Progesterone.Receptor.Status,
      No_of_LN = input$Number.of.lymph.nodes.investigated,
      No_of_posLN = input$Number.of.positive.lymph.nodes,
      Stage = input$Stage,
      Grade = input$Grade,
      T = input$T,
      M = input$M,
      Age = input$Age,
      First_malig = input$First.malignancy,
      Sex = input$Sex,
      Race = input$Race,
      Surgery = input$Surgery,
      Chemo = input$Chemotherapy,
      Diag_year = input$Year.of.diagnosis,
      stringsAsFactors = FALSE
    )
    
    # Select the appropriate model list 
    models <- ifelse(input$Chemotherapy == "Yes", chemo_models, nochemo_models)
    
    # Initialize output
    Output <- data.frame()
    
    
    # Use each model to make predictions and combine results
    for (i in seq_along(models)) {
      model <- models[[i]]
      prediction <- h2o.gbm(model, as.h2o(df))
      predictions <- c(predictions, as.data.frame(prediction$predict))
      
    }
    # Combine predictions from all models
    combined_predictions <- do.call(rbind, predictions)
    
    # Return combined predictions
    return(combined_predictions)
    
    # Display the prediction
    paste("Predicted probabilities:", combined_prediction)
  })
  
  # Bar plot for predictions with Chemo = 1
  output$plot1 <- renderPlot({
    df <- datasetInput()
    chemo_probs <- df[df$Chemo == 1, "prob", drop = FALSE]
    chemo_probs <- chemo_probs / sum(chemo_probs) * 100  # Convert to percentages
    barplot(chemo_probs, main = "Predicted Probabilities (Chemo = 1)", xlab = "Model", ylab = "Probability (%)", col = "skyblue")
  })
  
  # Bar plot for predictions with Chemo = 0
  output$plot2 <- renderPlot({
    df <- datasetInput()
    no_chemo_probs <- df[df$Chemo == 0, "prob", drop = FALSE]
    no_chemo_probs <- no_chemo_probs / sum(no_chemo_probs) * 100  # Convert to percentages
    barplot(no_chemo_probs, main = "Predicted Probabilities (Chemo = 0)", xlab = "Model", ylab = "Probability (%)", col = "lightgreen")
  })
  
  # Status/Output Text Box
  output$contents <- renderPrint({
    if (input$submitbutton > 0) { 
      isolate("Calculation complete.") 
    } else {
      return("Server is ready for calculation.")
    }
  })
}



##################Create the shiny app###########################
shinyApp(ui = ui, server = server)







# Define server (if applicable)
#server <- function(input, output, session) {
  # Server logic goes here
#}

# Run the Shiny app
#shinyApp(ui, server)
