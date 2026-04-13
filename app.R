##################AI classifier: RECURRENCE ONLINE#############################
#Main steps:
#Step1: Load the saved gradient boosting machine learning chemo and no chemo models
#Step2: UI interface 
# 1. Create the header, footer, sidebar panel for input values and main panel for results
# 2. Create action buttons to load random data, submit the input values for prediction and reset the input values
# 3. Create download button for saving the results/report as pdf
#Step3: Server interface
# 1. Predicting probabilities using the list of chemo and no chemo models
# 2. Event handlers for all the action buttons
# 3. PDF report file formatting

################################################################################
# Load libraries
library(shiny)
library(shinycssloaders)# for spinner
library(shinybusy)
library(ggplot2)  # For plotting
library(bslib)
library(htmltools) # for html tags
library(grid) #for the PDF content
library(rvest)  # Load the rvest package for HTML-to-text conversion
library(gridExtra) #for the PDF content
library(shinyjs)
library(reticulate) #for python models
#reticulate::py_config()
reticulate::py_require("joblib")
reticulate::py_require("pandas")
reticulate::py_require("scikit-learn == 1.6.1") #because models are from this version

pd <- import("pandas")
joblib <- import("joblib")

# Load models
chemo_model <- list()
nochemo_model <- list()

for (i in 1:6) {
  model_path <- paste0(getwd(), "/chemo_gb_models/chemo_fullmodel_split_", i, ".joblib")
  chemo_model[[i]] <- joblib$load(URLdecode(model_path))
}

for (i in 1:9) {
  model_path <- paste0(getwd(), "/nochemo_gb_models/nochemo_fullmodel_split_", i, ".joblib")
  nochemo_model[[i]] <- joblib$load(URLdecode(model_path))
}

############################UI#####################################################

# Get current year dynamically for the page
current_year <- format(Sys.Date(), "%Y")

# Define user interface
ui <- fluidPage(
  shinyjs::useShinyjs(),
  # Custom CSS for input elements and layout
  tags$head(
  tags$style(HTML("
  .header {
  padding: 13px;
  display: flex;
  justify-content: space-between;
  align-items: center;
  color: #fff; /* Text color */
  height: 60px; /* Height of the header */
  margin-bottom: 15px; /* Add space below the header */
  }
  
  .header-content {
  display: flex;
  align-items: center;
  }
  
  .header-logo {
  margin-right: 15px;
  }
  
  .header-text {
  display: flex;
  flex-direction: column;
  }
  
  .header-title {
  margin: 0;
  /*cursor: pointer;*/
  font-size: 30px; /* Adjust title font size */
  font-weight: bold; /* Make title bold */
  color: #000000;
  }
  
  .header-subtitle {
  margin: 0;
  font-size: 14px; /* Adjust subtitle font size */
  color: #404040; /* Text color */
  }
  
  .header-button {
  text-align: right; 
  margin-left: auto; /* Pushes the button to the far right */
  }
  
  .input-box {
  background-color: #FAF3E0; 
  border: 1px solid #ddd; /* Optional: Add border for clarity */
  max-width: 800px;
  min-height: 80px;
  }
    
  .selectize-input,
  .radio-inline {
  font-size: 13px; /* Change this value to adjust the font size of choices */
  color: #000000;
  }
  .selectize-dropdown .selectize-dropdown-content {
  font-size: 13px; /* Adjust font size in dropdown list */
  color: #000000;
  }
  
  /* footer of the webpage */
  .footer-with-bar {
  font-size: 16px;
  text-align: center;
  color: #555;
  margin-top: 3px;
  padding: 4px;
  background-color: #337ab7; /* Background color of the footer bar */
  border-color: #2e6da4;
  }

  /* Adjustments for radio buttons and their labels */
  .radio-inline label,
  .radio label {
  color: #000000; /* Change this to your desired color */
  }
  
  /* Adjust the color of the action buttons */
  .action-buttons .btn-primary {
  background-color: #000000; /* Change this to your desired color */
  border-color: #000000;
  }
  
  .action-buttons {
  text-align: center; /* Center-align the action buttons */
  }
  
  /* Red asterisk for mandatory fields */
  .mandatory-field::after {
  content: '*';
  color: red;
  margin-right: 3px;
  font-size: 14px; /* Adjust asterisk size */
  }
  
  /* Terms of use checkbox */
  .terms-checkbox {
  display: flex;
  justify-content: center;
  #margin-bottom: 2px;
  #margin-top: 4px;
  }

  .terms-checkbox label {
  font-size: 13px;
  color: #000;
  }
  
  .terms-checkbox a {
  color: #337ab7;
  text-decoration: underline;
  }
  
  .terms-checkbox a:hover {
  color: #23527c;
  }
    
  .highlight {
  background-color: yellow; /* for last point of conclusion */
  }
    
  .invalid-input {
  border: 2px solid red;
  }

                  "))
  ),
  
  # Header with logo, title, and external link as button
  tags$header(
    class = "header",
    tags$div(
      class = "header-content",
      tags$img(src = "newlogo.png", width = "60px", height = "60px", class = "header-logo"),
      tags$div(
        class = "header-text",
        tags$h2("Recurrence Online", class = "header-title"),
        tags$h4("Predict the Benefit of Chemotherapy in Breast Cancer", class = "header-subtitle")
      )
    ),
    # External link button aligned to the right
    tags$div(
      class = "header-button",
      tags$a(
        href = "https://recurrenceonline.com/gene-array/",  # Link to the external website
        target = "_blank",  # Opens the link in a new tab or window
        class = "btn btn-primary",
        style = "color: #fff; background-color: #337ab7; border-color: #2e6da4;",  # Custom button style
        icon("arrow-right"), "Use gene array data"
      )
    )
    
  ),
  
  sidebarLayout(
    sidebarPanel(
      width = 7,
      class = "input-box",
      fluidRow(
        column(
          width = 8,
          h2("Clinical Pathology"),
          wellPanel(
            fluidRow(
              column(
                width = 6,
                selectInput("Histology", HTML("<span style='font-size: 13px;'>Histology</span>"), choices = c("Infiltrating ductal carcinoma", "Lobular carcinoma", "Mucinous adenocarcinoma", "Tubular adenocarcinoma", "Others")),
                radioButtons("Stage", HTML("<span style='font-size: 13px;'>Stage</span>"), choices = c("1", "2", "3", "4", "NA"), inline = TRUE, selected = "NA"),
                radioButtons("Grade", HTML("<span style='font-size: 13px;'>Grade</span>"), choices = c("I", "II", "III", "IV", "NA"), inline = TRUE,selected = "NA"),
                radioButtons("T", HTML("<span style='font-size: 13px;'>T</span>"), choices = c("1", "2", "3", "4", "NA"), inline = TRUE,selected = "NA"),
                radioButtons("M", HTML("<span style='font-size: 13px;'>M</span>"), choices = c("0", "1","NA"), inline = TRUE, selected = "NA")
              ),
              column(
                width = 6,
                numericInput("Size", HTML("<span style='font-size: 13px;'>Tumor size (mm)</span>"), min = 0, max = 400, ""),
                numericInput("Lymph_node_positive", HTML("<span style='font-size: 13px;'>Positive lymph nodes</span>"), min = 0, max = 90, ""),
                radioButtons("HER2_status", HTML("<span style='font-size: 13px;'>HER2 status</span>"), choices = c("Positive", "Negative", "NA"), selected = "NA", inline = TRUE),
                radioButtons("ESR_status", HTML("<span style='font-size: 13px;'>Estrogen receptor status</span>"), choices = c("Positive", "Negative", "NA"), selected = "NA", inline = TRUE),
                radioButtons("PGR_status", HTML("<span style='font-size: 13px;'>Progesterone receptor status</span>"), choices = c("Positive", "Negative", "NA"), selected = "NA", inline = TRUE)
              )
            )
          )
        ),
        
        # Demographics panel
        column(
          width = 4,
          h2("Demographics"),
          wellPanel(
            sliderInput("Age", HTML("<span style='font-size: 13px;'>Age at diagnosis (18-90)</span>"), 
                        value = 60, min = 18, max = 90, step = 1, ticks = FALSE),
            radioButtons("Sex", HTML("<span style='font-size: 13px;'>Sex</span>"), choices = c("Female", "Male"), selected = "Female", inline = TRUE),
            #radioButtons("Race", HTML("<span style='font-size: 13px;'>Race</span>"), choices = c("White", "Black", "Asian"), selected = "White", inline = TRUE),
            radioButtons("Surgery", HTML("<span style='font-size: 13px;'>Surgery</span>"), choices = c("Yes", "No"), inline = TRUE, selected = "Yes")
          ),
        tags$div(
          style = "display: flex; align-items: center;",
          tags$div(style = "margin-top: 16px;", textInput("patientID", NULL, "", width = "230px", placeholder = "Enter case number (optional)"))
        )
        )
      ),
      
      tags$div(
        class = "terms-checkbox",
        checkboxInput("terms_checkbox", HTML("<span>Please read and accept the <a href='https://recurrenceonline.com/?q=node/44' target='_blank'>terms of use</a> <span class='mandatory-field'></span></span>"), value = FALSE)
        ),
      tags$div(
        class = "action-buttons",
        actionButton("submitbutton", "Submit", icon = icon("play"), style = "color: #fff; background-color: #03A892; border-color: #DFD9DF"),
        actionButton("resetbutton", "Reset", icon = icon("refresh")),
        actionButton("demobutton","Load random data", icon = icon("table"))
        )
      ),
    
    # For displaying results, error messages
    mainPanel(
      width = 5,
      tags$div(
        style = "margin-left: 20px; height: 60%; width: 92%",  # Add margin to top of the result output
        #tags$div(style = "color: red;", textOutput("validation_message")),
        uiOutput("validation_message"),
        #textOutput("contents"),
        withSpinner(plotOutput("barplot",height = "320px", width = "500px")),
        uiOutput("conclusion_text"), # Placeholder for dynamic conclusion text
        
        tags$div(
          style = "display: flex; align-items: center;",
          #tags$div(style = "margin-top: 16px;", textInput("patientID", NULL, "", width = "200px", placeholder = "Enter case number")),
          downloadButton("downloadData", "Download report as PDF")
        )
      )
    )
    
  ),
  
  tags$footer(
    class = "footer-with-bar",
    style = "color: white;",
    tags$p(
      HTML(paste("Copyright &copy; 2009 -", current_year, " | RecurrenceOnline.com | All rights reserved | ",
      #"<span title='Manuscript submitted' style='cursor:pointer;'>How to cite</span>",
      "<a href='#' title='Manuscript submitted' style='color: inherit; cursor: pointer;'>How to cite</a>",
      "|",
      tags$a(href = "mailto:gyorffy.balazs@yahoo.com", "Contact", style = "color: inherit;")))
      )
    )
  )


##################################SERVER#####################################################

server <- function(input, output, session) {
  
  user_interacted <- reactiveVal(FALSE)

  
  to_numeric_or_na <- function(x) {
    if (is.null(x) || is.na(x) || x == "" || x == "NA") return(NA_real_)
    as.numeric(x)
  }
  
  to_mapped_or_na <- function(map, x) {
    if (is.null(x) || is.na(x) || x == "" || x == "NA") return(NA_real_)
    as.numeric(map[x])
  }
  
  
  # Placeholder for validation messages
  output$validation_message <- renderText({
    ""
  })
  
  
  mappings <- list(
    Histology = c("Infiltrating ductal carcinoma" = 1, "Lobular carcinoma" = 2,
                  "Mucinous adenocarcinoma" = 3, "Tubular adenocarcinoma" = 4, "Others" = 5),
    HER2_status = c("Positive" = 1, "Negative" = 0),
    ESR_status = c("Positive" = 1, "Negative" = 0),
    PGR_status = c("Positive" = 1, "Negative" = 0),
    Grade = c("I" = 1, "II" = 2, "III" = 3, "IV" = 4),
    Sex = c("Female" = 0, "Male" = 1),
    #Race = c("White" = 1, "Black" = 2, "Asian" = 3),
    Surgery = c("Yes" = 1, "No" = 0)
  )
  
  # Reactive expression to count missing values 
  missing_count <- reactive({
    count <- 0
    
    # Check each field individually
    if (is.na(to_numeric_or_na(input$Size))) count <- count + 1
    if (is.na(to_numeric_or_na(input$Lymph_node_positive))) count <- count + 1
    if (is.na(to_numeric_or_na(input$Stage))) count <- count + 1
    if (is.na(to_numeric_or_na(input$T))) count <- count + 1
    if (is.na(to_numeric_or_na(input$M))) count <- count + 1
    if (input$HER2_status == "NA") count <- count + 1
    if (input$ESR_status == "NA") count <- count + 1
    if (input$PGR_status == "NA") count <- count + 1
    if (input$Grade == "NA") count <- count + 1
    
    return(count)
  })
  
 
  
  
  #observe({
    #if (missing_count() >= 6) {
      #shinyjs::disable("submitbutton")
      #plot_data(NULL)
      #probability_with_chemo(NULL)
      #probability_without_chemo(NULL)
      #output$validation_message <- renderText("Enter more data to proceed!")
      
      #if (user_interacted() && missing_count() >= 6) {
        #shinyjs::disable("submitbutton")
        #output$validation_message <- renderText("Enter more data to proceed!")
      #} else {
        #output$validation_message <- renderText("")
      #}
    #} else {
      #shinyjs::enable("submitbutton")
      #output$validation_message <- renderText("")
    #}
  #})
  
  
  observeEvent(
    list(
      input$Size, input$Lymph_node_positive, input$Stage, input$T, input$M,
      input$HER2_status, input$ESR_status, input$PGR_status, input$Grade
    ),
    {
      user_interacted(TRUE)
    },
    ignoreInit = TRUE
  )
  
  observe({
    if (missing_count() >= 6) {
      
      shinyjs::disable("submitbutton")
      plot_data(NULL)
      probability_with_chemo(NULL)
      probability_without_chemo(NULL)
      
      if (user_interacted() && missing_count() >= 6) {
        shinyjs::disable("submitbutton")
        
        output$validation_message <- renderUI(
          HTML(
            "<div style='color:red; font-size:22px; font-weight:bold; text-align:center;'>
           Enter more data to proceed!
         </div>"
          )
        )
      }
      } else {

      shinyjs::enable("submitbutton")
      plot_data(NULL)
      probability_with_chemo(NULL)
      probability_without_chemo(NULL)
      
      output$validation_message <- renderUI(
        HTML(
          "<div style='color:green; font-size:22px; font-weight:bold; text-align:center;'>
           Server is ready for calculation!
         </div>"
        )
      )
    }
  })
  
  
  
  
  # Reactive expression to handle input conversion and validation
  #datasetInput <- eventReactive(input$submitbutton, {

    # Convert inputs to a data frame
    #data <- data.frame(
      #Histology = mappings$Histology[input$Histology],
      #HER2_status = mappings$HER2_status[input$HER2_status],
      #ESR_status = mappings$ESR_status[input$ESR_status],
      #PGR_status = mappings$PGR_status[input$PGR_status],
      #Size = as.numeric(input$Size),
      #Lymph_node_positive = as.numeric(input$Lymph_node_positive),
      #Stage = as.numeric(input$Stage),
      #Grade = mappings$Grade[input$Grade],
      #T = as.numeric(input$T),
      #M = as.numeric(input$M),
      #Age = as.numeric(input$Age),
      #Sex = mappings$Sex[input$Sex],
      #Race = mappings$Race[input$Race],
      #Surgery = mappings$Surgery[input$Surgery],
      #stringsAsFactors = FALSE
    #)
    
    
  #})
  
  
  
  
  datasetInput <- eventReactive(input$submitbutton, {
    
    data <- data.frame(
      Histology = to_mapped_or_na(mappings$Histology, input$Histology),
      HER2_status = to_mapped_or_na(mappings$HER2_status, input$HER2_status),
      ESR_status = to_mapped_or_na(mappings$ESR_status, input$ESR_status),
      PGR_status = to_mapped_or_na(mappings$PGR_status, input$PGR_status),
      
      Size = to_numeric_or_na(input$Size),
      Lymph_node_positive = to_numeric_or_na(input$Lymph_node_positive),
      Stage = to_numeric_or_na(input$Stage),
      
      Grade = to_mapped_or_na(mappings$Grade, input$Grade),
      
      T = to_numeric_or_na(input$T),
      M = to_numeric_or_na(input$M),
      
      Age = to_numeric_or_na(input$Age),
      
      Sex = to_mapped_or_na(mappings$Sex, input$Sex),
      #Race = to_mapped_or_na(mappings$Race, input$Race),
      Surgery = to_mapped_or_na(mappings$Surgery, input$Surgery),
      
      stringsAsFactors = FALSE
    )
    return(data)

})


  # Observe the inputs and show warning popups if values exceed limits
  observe({
    # Check if the number of positive lymph nodes is valid
    if (!is.null(input$Lymph_node_positive) && !is.na(input$Lymph_node_positive) && input$Lymph_node_positive > 90) {
      
      if(input$Lymph_node_positive > 90){
        # Show a popup warning
        showModal(
          modalDialog(
            title = strong("Warning", style = "font-size:24px; color: red;"),
            p("Invalid number of positive lymph nodes", style = "font-size:16px"),
            footer = modalButton("Close")
            )
          )
        #reset the input to the max allowed value
        updateNumericInput(
          session, "Lymph_node_positive", 
          label = "Positive lymph nodes",
          value = 0
        )
      }

    }

  })
  
  observe({
    # Check if the tumor size is valid
    if (!is.null(input$Size) && !is.na(input$Size) && input$Size > 400) {
      if(input$Size > 400){
        # Show a popup warning
        showModal(
          modalDialog(
            title = strong("Warning", style = "font-size:24px; color: red;"),
            p("Invalid tumor size", style = "font-size:16px"),
            footer = modalButton("Close")
          )
        )
        #reset the input to the max allowed value
        updateNumericInput(
          session, "Size", 
          label = "Tumor size (mm)",
          value = 0
        )
      }
    }
    
  })
  
  observe({
    if (!is.null(input$Stage) && !is.null(input$M) && !is.na(input$Stage) && !is.na(input$M) &&
        input$Stage == "4" && input$M == "1") {
      
      showModal(
        modalDialog(
          title = strong(
            "Stage IV / Metastatic (M1) cases are outside the scope of this model!",
            style = "font-size:20px; color: red;"
          ),
          p(
            "Please analyze only non-metastatic (Stage I-III) patients",
            style = "font-size:18px"
          ),
          footer = modalButton("Close")
        )
      )
      
      updateRadioButtons(session, "Stage", selected = "NA")
      updateRadioButtons(session, "M", selected = "NA")
    }
  })
  
  
  
  # Define the model lists for prediction
  models_with_chemo <- chemo_model  
  models_without_chemo <- nochemo_model 
  
  # Variables to hold probabilities
  probability_with_chemo <- reactiveVal(NULL)
  probability_without_chemo <- reactiveVal(NULL)
  
  # Variable to store plot data
  plot_data <- reactiveVal(NULL)

  # Inside observeEvent for submit button
  observeEvent(input$submitbutton, {
    
    validate(
      need(missing_count() <= 6,{
        HTML(
          "div style='color:red; font-size:22px, font-weight:boldltext-align:center;'>
          Enter more data to proceed!
          </div>"
        )
        #output$validation_message <- renderText("Enter more data to proceed!")
        #FALSE
      })
    )
    # Validate that the terms checkbox is checked
    validate(
      need(input$terms_checkbox, {
        output$validation_message <- renderText("Please read and accept the terms of use to proceed!")
        FALSE
        })
      )
    
    
    output$validation_message <- renderText("") # Clear validation messages if validation passes
    
    show_modal_spinner(spin = "fading-circle", text = "Please Wait...")
    
    data <- datasetInput()
    
    # Function to predict probability using a list of models
    predict_probability <- function(models, data) {
      #data_matrix <- as.matrix(data)
      X_input <- pd$DataFrame(data)
      probabilities <- sapply(models, function(model) {
        prediction <- model$predict_proba(data)
        #as.numeric(prediction[,2]) #probability of dead
        as.numeric(prediction[,1]) #probability of survival
        #as.vector(prediction)  # Ensure numeric vector
      })
      mean(probabilities, na.rm = TRUE)
    }
    
    
    # Calculate probabilities for both scenarios
    probability_with_chemo(predict_probability(chemo_model, data))
    probability_without_chemo(predict_probability(nochemo_model, data))
    
    predictions <- data.frame(
      Scenario = factor(c("With chemotherapy", "Without chemotherapy"), 
                        levels = c("With chemotherapy", "Without chemotherapy")),
      Probability = c(probability_with_chemo(), probability_without_chemo())
    )
    
    plot_data(predictions)
    remove_modal_spinner()
  })
  

  # Render bar plot for predictions
  output$barplot <- renderPlot({
    req(plot_data())
    df <- plot_data()
    plot <- ggplot(df, aes(x = Scenario, y = Probability, fill = Scenario)) +
      geom_bar(stat = "identity", width = 0.2, show.legend = FALSE) +
      geom_text(aes(label = scales::percent(Probability, accuracy = 0.1)),
                vjust = -0.5, color = "black", size = 6) +
      theme_classic() +
      labs(title = "RESULTS",
           x = "", y = "Probability of survival after 5 years (%)") +
      scale_y_continuous(labels = scales::percent, limits = c(0, 1)) +
      scale_fill_manual(values = c("#2ca02c","#d62728")) +  
      theme(
        plot.title = element_text(size = 27, hjust = 0.5, color = "black"),  
        axis.text.x = element_text(size = 16, color = "black"),  
        axis.text.y = element_text(size = 16, color = "black"),  
        axis.title.x = element_text(size = 16, color = "black"), 
        axis.title.y = element_text(size = 16, color = "black")
      )
    vals$barplot <- plot  # Update reactive value
    plot  # Return the plot
  })
  
 
  
  # Render conclusion text below the bar plot
  output$conclusion_text <- renderUI({
    req(probability_with_chemo(), probability_without_chemo())
    
    absolute_increase <- round((probability_with_chemo() - probability_without_chemo()) * 100, 1)
    relative_increase <- round(((probability_with_chemo() - probability_without_chemo()) / probability_without_chemo()) * 100, 1)
    
    with_chemo <- round(probability_with_chemo() * 100, 1)
    without_chemo <- round(probability_without_chemo() * 100, 1)
    
    if (probability_with_chemo() > probability_without_chemo()) {
      conclusion <- HTML(paste(
        "<dl>",
        "<p>Gradient boosting was employed to predict the probability of survival after 5 years utilizing data of <strong>263,544</strong> breast cancer patients who received chemotherapy and <strong>333,611</strong> breast cancer patients who did not receive chemotherapy.</p>",
        "<strong>CONCLUSION:</strong>", "<br>",
        "<ul>",
        #"<li>Gradient boosting was employed to predict the probability of survival after 5 years utilizing data of <strong>263,544</strong> breast cancer patients who received chemotherapy and <strong>333,611</strong> breast cancer patients who did not receive chemotherapy.</li>",
        "<li>Probability of survival after 5 years with chemotherapy: <strong>", with_chemo, "%,</strong> without chemotherapy: <strong>", without_chemo, "%</strong>. </li>",
        "<li><span class='highlight'>Chemotherapy can increase the absolute survival probability by <strong>", absolute_increase, "%</strong> and relative survival probability by <strong>", relative_increase, "%</strong>.</span></li>",
        "</ul>",
        "</dl>"
      ))
    }else {
      conclusion <- HTML(paste(
        "<dl>",
        "<p>Gradient boosting was employed to predict the probability of survival after 5 years utilizing data of <strong>263,544</strong> breast cancer patients who received chemotherapy and <strong>333,611</strong> breast cancer patients who did not receive chemotherapy.</p>",
        "<strong>CONCLUSION:</strong>", "<br>",
        "<ul>",
        #"<li>Gradient boosting was employed to predict the probability of survival after 5 years utilizing data of <strong>263,544</strong> breast cancer patients who received chemotherapy and <strong>333,611</strong> breast cancer patients who did not receive chemotherapy.</li>",
        "<li>Probability of survival after 5 years with chemotherapy: <strong>", with_chemo, "%,</strong> without chemotherapy: <strong>", without_chemo, "%</strong>. </li>",
        "</ul>",
        "</dl>"
      ))
    }
    vals$conclusion_text <- conclusion  # Update reactive value
    conclusion  # Return the UI element
  })

    # Event handler for reset button
    observeEvent(input$resetbutton, {
      updateCheckboxInput(session, "terms_checkbox", value = FALSE)
      updateNumericInput(session, "Size", value = "")
      updateNumericInput(session, "Lymph_node_positive", value = "")
      updateSelectInput(session, "Histology", selected = "Infiltrating ductal carcinoma")
      updateRadioButtons(session, "HER2_status", selected = "NA")
      updateRadioButtons(session, "ESR_status", selected = "NA")
      updateRadioButtons(session, "PGR_status", selected = "NA")
      updateRadioButtons(session, "Stage", selected = "NA")
      updateRadioButtons(session, "Grade", selected = "NA")
      updateRadioButtons(session, "T", selected = "NA")
      updateRadioButtons(session, "M", selected = "NA")
      updateRadioButtons(session, "Surgery", selected = "Yes")
      updateSliderInput(session, "Age", value = 60, min = 18, max = 90, step = 1)
      updateRadioButtons(session, "Sex", selected = "Female")
      #updateRadioButtons(session, "Race", selected = "White")
      updateTextInput(session, "patientID", value = "")
      
      #clear the reactive values
      plot_data(NULL)
      probability_with_chemo(NULL)
      probability_without_chemo(NULL)
      
      # Reset error message text
      #output$validation_message <- renderText({
        #"Server is ready for calculation!"
      #})
 
      })

  
    # Define multiple sets of demo data
    demo_data_list <- list(
      list(
        Size = 70, Lymph_node_positive = 5, Histology = "Infiltrating ductal carcinoma",
        HER2_status = "Negative", ESR_status = "Positive", PGR_status = "Positive", Stage = 3, Grade = "II",
        T = 3, M = 0, Surgery = "Yes", Age = 50, Sex = "Female"
      ),
      list(
        Size = 22, Lymph_node_positive = 0, Histology = "Infiltrating ductal carcinoma",
        HER2_status = "Positive", ESR_status = "Positive", PGR_status = "Positive", Stage = 2, Grade = "III",
        T = 2, M = 0, Surgery = "Yes", Age = 80, Sex = "Female"
      ),
      list(
        Size = 50, Lymph_node_positive = 12, Histology = "Lobular carcinoma",
        HER2_status = "Negative", ESR_status = "Positive", PGR_status = "Positive", Stage = 3, Grade = "II",
        T = 3, M = 0, Surgery = "Yes", Age = 42, Sex = "Female"
      ),
      list(
        Size = 35, Lymph_node_positive = 13, Histology = "Lobular carcinoma",
        HER2_status = "Negative", ESR_status = "Positive", PGR_status = "Positive", Stage = 3, Grade = "I",
        T = 2, M = 0, Surgery = "Yes", Age = 50, Sex = "Female"
      )
    )
    
  
  # Event handler for demo button
  observeEvent(input$demobutton, {
    # Select a random set of demo data
    demo_data <- demo_data_list[[sample(length(demo_data_list), 1)]]
    
    # Update input fields with the demo data
    updateNumericInput(session, "Size", value = demo_data$Size)
    updateNumericInput(session, "Lymph_node_positive", value = demo_data$Lymph_node_positive)
    updateSelectInput(session, "Histology", selected = demo_data$Histology)
    updateRadioButtons(session, "HER2_status", selected = demo_data$HER2_status)
    updateRadioButtons(session, "ESR_status", selected = demo_data$ESR_status)
    updateRadioButtons(session, "PGR_status", selected = demo_data$PGR_status)
    updateRadioButtons(session, "Stage", selected = demo_data$Stage)
    updateRadioButtons(session, "Grade", selected = demo_data$Grade)
    updateRadioButtons(session, "T", selected = demo_data$T)
    updateRadioButtons(session, "M", selected = demo_data$M)
    updateRadioButtons(session, "Surgery", selected = demo_data$Surgery)
    updateSliderInput(session, "Age", value = demo_data$Age)
    updateRadioButtons(session, "Sex", selected = demo_data$Sex)
    #updateRadioButtons(session, "Race", selected = demo_data$Race)
    
  })
  
  # Status/Output Text Box
  #output$contents <- renderText({
  output$contents <- renderUI({
    if(missing_count() >= 5){
      HTML("span style='color:red; font-size:20px;'>Enter more to proceed!</span>")
      #return("Enter more data to proceed!")
    } else {
      HTML("span style='color:red;font-size:20px;'>Server is ready for calculation!</span>")
    }
    
    #if (input$submitbutton>0) { 
      #isolate("") 
    #} else {
      #return("Server is ready for calculation!")
    #}
  })
  
  # The element vals will store plots and conclusion text
  vals <- reactiveValues(barplot=NULL,
                         conclusion_text=NULL)
  
  #for download and saving as pdf files
  output$downloadData <- downloadHandler(
    filename = function() {
      patient_id <- gsub(" ", "_", input$patientID)
      paste(patient_id, "_", Sys.Date(), ".pdf", sep = "")
    },
    content = function(file) {
      pdf(file, onefile = TRUE, width = 10, height = 14)
  
      
      grid.newpage()
      pushViewport(viewport(layout = grid.layout(14, 1,
                                                 heights = unit(c(0.1, 0.06, 0.02, 0.02, 0.02, 0.04, 0.2, 0.04, 0.06, 0.05, 0.2, 0.1, 0.04, 0.07), "npc"), 
                                                 widths = unit(0.8, "npc"))))
      
      # Title
      title_text <- "RecurrenceOnline Analysis Report"
      title_vp <- viewport(layout.pos.row = 1, layout.pos.col = 1)
      pushViewport(title_vp)
      grid.text(title_text, x = unit(0.5, "npc"), y = unit(0.06, "npc"), just = "center", gp = gpar(fontsize = 16, fontface = "bold"))
      popViewport()
      
      # Subtitle
      subtitle_text <- "An advanced machine learning model for the prediction of clinical benefit from adjuvant chemotherapy in breast cancer"
      subtitle_vp <- viewport(layout.pos.row = 2, layout.pos.col = 1)
      pushViewport(subtitle_vp)
      grid.text(subtitle_text, x = unit(0.5, "npc"), y = unit(0.7, "npc"), just = "center", gp = gpar(fontsize = 12))
      popViewport()
      
      #Case ID
      patient_id_vp <- viewport(layout.pos.row = 3, layout.pos.col = 1)
      pushViewport(patient_id_vp)
      grid.text("Case ID:", x = unit(0.0001, "npc"), y = unit(0.3, "npc"), just = "left", gp = gpar(fontsize = 14, fontface = "bold"))
      grid.text(input$patientID, x = unit(0.1, "npc"), y = unit(0.3, "npc"), just = "left", gp = gpar(fontsize = 12))
      popViewport()
      
      # Analysis Date
      analysis_date_vp <- viewport(layout.pos.row = 4, layout.pos.col = 1)
      pushViewport(analysis_date_vp)
      grid.text("Analysis date:", x = unit(0.0001, "npc"), y = unit(0.5, "npc"), just = "left", gp = gpar(fontsize = 14, fontface = "bold"))
      grid.text(Sys.Date(), x = unit(0.17, "npc"), y = unit(0.5, "npc"), just = "left", gp = gpar(fontsize = 12))
      popViewport()
      
      # Analysis Platform
      analysis_platform_vp <- viewport(layout.pos.row = 5, layout.pos.col = 1)
      pushViewport(analysis_platform_vp)
      grid.text("Analysis platform:", x = unit(0.0001, "npc"), y = unit(0.8, "npc"), just = "left", gp = gpar(fontsize = 14, fontface = "bold"))
      grid.text("RecurrenceOnline machine learning clinical classifier for breast cancer", x = unit(0.22, "npc"), y = unit(0.8, "npc"), just = "left", gp = gpar(fontsize = 12))
      popViewport()
      
      # Input Data Section Header
      input_data_header_vp <- viewport(layout.pos.row = 6, layout.pos.col = 1)
      pushViewport(input_data_header_vp)
      grid.text("Input data:", x = unit(0.0001, "npc"), y = unit(0.5, "npc"), just = "left", gp = gpar(fontsize = 14, fontface = "bold"))
      popViewport()
      
      # Collect input labels and values
      input_labels <- c(
        "Age at diagnosis", "Sex", "Surgery",
        "Tumor size (mm)", "Positive lymph nodes",
        "HER2 status", "Estrogen receptor status", "Progesterone receptor status",
        "Histology", "Stage", "Grade", "T", "M"
      )
      
      input_values <- c(
        input$Age, input$Sex, input$Surgery,
        input$Size, input$Lymph_node_positive,
        input$HER2_status, input$ESR_status, input$PGR_status,
        input$Histology, input$Stage, input$Grade, input$T, input$M
      )
      
      
      input_data <- data.frame(
        Parameters = input_labels,
        Value = input_values,
        stringsAsFactors = FALSE
      )
      
      # Define a custom theme to control input table appearance
      custom_theme <- ttheme_default(
        core = list(
          fg_params = list(fontsize = 12),  
          padding = unit(c(2, 2), "mm")   
        ),
        colhead = list(
          fg_params = list(fontsize = 12)   
        )
      )
      
      # Print the input table
      table_vp <- viewport(layout.pos.row = 7, layout.pos.col = 1)
      pushViewport(table_vp)
      grid.table(input_data, rows = NULL, theme = custom_theme)
      popViewport()
      
      # Analysis Details Header
      analysis_details_header_vp <- viewport(layout.pos.row = 8, layout.pos.col = 1)
      pushViewport(analysis_details_header_vp)
      grid.text("Analysis details:", x = unit(0.0001, "npc"), y = unit(0.1, "npc"), just = "left", gp = gpar(fontsize = 14,fontface = "bold"))
      popViewport()
      
      # Analysis Details Text
      analysis_details_text <- "Gradient boosting was employed to predict the probability of survival after 5 years utilizing data of 263,544 breast 
cancer patients who received chemotherapy and 333,611 breast cancer patients who did not receive chemotherapy."
      details_vp <- viewport(layout.pos.row = 9, layout.pos.col = 1)
      pushViewport(details_vp)
      grid.text(analysis_details_text, x = unit(0.0001, "npc"), y = unit(0.5, "npc"), just = "left", gp = gpar(fontsize = 12))
      popViewport()
      
      # Analysis Results Header
      analysis_vp <- viewport(layout.pos.row = 10, layout.pos.col = 1)
      pushViewport(analysis_vp)
      grid.text("Analysis results:", x = unit(0.0001, "npc"), y = unit(0.7, "npc"), just = "left", gp = gpar(fontsize = 14,fontface = "bold"))
      popViewport()
      
      # Print the plot from the reactive value
      if (!is.null(vals$barplot)) {
        df <- plot_data()
        pdf_plot <- ggplot(df, aes(x = Scenario, y = Probability, fill = Scenario)) +
          geom_bar(stat = "identity", width = 0.3, show.legend = FALSE) +
          geom_text(aes(label = scales::percent(Probability, accuracy = 0.1)),
                    vjust = -0.5, color = "black", size = 4) +
          theme_classic() +
          labs(title = "", x = "", y = "Probability of death after 5 years (%)") +
          scale_y_continuous(labels = scales::percent, limits = c(0, 1)) +
          scale_fill_manual(values = c("#2ca02c","#d62728")) +
          theme(
            axis.text.x = element_text(size = 11, color = "black"),
            axis.text.y = element_text(size = 11, color = "black"),
            axis.title.x = element_text(size = 11, color = "black"),
            axis.title.y = element_text(size = 11, color = "black")
          )
        plot_vp <- viewport(layout.pos.row = 11, layout.pos.col = 1)
        pushViewport(plot_vp)
        print(pdf_plot, newpage = FALSE)
        popViewport()
      }
      
      # Conclusion Text
      conclusion_text <- list(
        bquote("-Probability of survival after 5 years with chemotherapy: " * .(round(probability_with_chemo() * 100, 1)) * "%, without chemotherapy: " * .(round(probability_without_chemo() * 100, 1)) * "%."),
        bquote("-Chemotherapy can increase the absolute survival probability by " * .(round((probability_with_chemo() - probability_without_chemo()) * 100, 1)) * "% and the relative survival probability by " * .(round((probability_with_chemo() - probability_without_chemo()) / probability_with_chemo() * 100, 1)) * "%.")
      )
      
      text_vp <- viewport(layout.pos.row = 12, layout.pos.col = 1)
      pushViewport(text_vp)
      
      for (i in 1:length(conclusion_text)) {
        y_position <- unit(0.8 - (i - 1) * 0.2, "npc")
        
        if (i == 2) {  # Highlight the second sentence in yellow
          # Calculate the width of the text for the rectangle
          text_width <- grobWidth(textGrob(conclusion_text[[i]], gp = gpar(fontsize = 12)))
          
          # Draw a rectangle behind the text
          grid.rect(x = unit(0.01, "npc") + text_width * 0.5, y = y_position, 
                    width = text_width, height = unit(1, "lines"), 
                    just = "center", gp = gpar(fill = "yellow", col = NA))
          
          # Draw the text over the rectangle
          grid.text(conclusion_text[[i]], 
                    x = unit(0.01, "npc"), 
                    y = y_position, 
                    just = "left", 
                    gp = gpar(fontsize = 12))
        } else {
          grid.text(conclusion_text[[i]], 
                    x = unit(0.01, "npc"), 
                    y = y_position, 
                    just = "left", 
                    gp = gpar(fontsize = 12))
        }
      }
      
      popViewport()
      
      # Reference and Copyright
      current_year <- as.integer(format(Sys.Date(), "%Y"))
      copyright_text <- paste0("RecurrenceOnline.com Copyright \u00A9 2009-", current_year) #u00A9 for copyright symbol
      ref_vp <- viewport(layout.pos.row = 13, layout.pos.col = 1)
      pushViewport(ref_vp)
      grid.text("Reference:", x = unit(0.0001, "npc"), y = unit(1.5, "npc"), just = "left", gp = gpar(fontsize = 14, fontface = "bold"))
      grid.text("Manuscript submitted for publication", x = unit(0.13, "npc"), y = unit(1.5, "npc"), just = "left", gp = gpar(fontsize = 12))
      popViewport()
      copyright_vp <- viewport(layout.pos.row = 14, layout.pos.col = 1)
      pushViewport(copyright_vp)
      grid.text(copyright_text, x = unit(0.5, "npc"), y = unit(1, "npc"), just = "center", gp = gpar(fontsize = 10))
      popViewport()
      
      dev.off()
    }
  )
  
  # Open the old recurrence online platform
  observeEvent(input$open_external, {
    browseURL("https://recurrenceonline.com/")
  })
  

}


##################Create the shiny app###########################
#Run the application
shinyApp(ui = ui, server = server)




