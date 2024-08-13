##################AI classifier: RECURRENCE ONLINE#############################
#Main steps:
#Step1: Load the saved h2o machine learning chemo and no chemo models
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
library(h2o) #for machine learning predictions
h2o.init() # run h2o cluster
library(bslib)
library(htmltools) # for html tags
library(grid) #for the PDF content
library(rvest)  # Load the rvest package for HTML-to-text conversion
library(gridExtra) #for the PDF content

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

############################UI#####################################################

# Get current year dynamically for the page
current_year <- format(Sys.Date(), "%Y")

# Define user interface
ui <- fluidPage(
  # Custom CSS for input elements and layout
  tags$head(
    tags$style(HTML("
    .header {
    padding: 20px;
    display: flex;
    justify-content: space-between;
    align-items: center;
    color: #fff; /* Text color */
    height: 60px; /* Height of the header */
    margin-bottom: 30px; /* Add space below the header */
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
    }
    .selectize-input,
    .radio-inline {
    font-size: 13px !important; /* Change this value to adjust the font size of choices */
    color: #000000;
    }
    .selectize-dropdown .selectize-dropdown-content {
    font-size: 13px !important; /* Adjust font size in dropdown list */
    color: #000000;
    }
    /* footer of the webpage */
    .footer-with-bar {
    font-size: 16px;
    text-align: center;
    color: #555;
    margin-top: 20px;
    padding: 10px;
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
    margin-right: 5px;
    font-size: 18px; /* Adjust asterisk size */
    }
    /* Terms of use checkbox */
    .terms-checkbox {
      display: flex;
      justify-content: center;
      margin-bottom: 2px;
      margin-top: -2px;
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
        tags$h4("Predict the Benefit from Chemotherapy in Breast Cancer", class = "header-subtitle")
      )
    ),
    # External link button aligned to the right
    tags$div(
      class = "header-button",
      tags$button(
        type = "button",
        class = "btn btn-primary",
        style = "color: #fff; background-color: #337ab7; border-color: #2e6da4;",  # Custom button style
        onclick = "openExternalLink();",  # Call JavaScript function to open URL in default browser
        icon("arrow-right"), "Go to old version"
      )
    )
  ),
  
  # Embed JavaScript to open the link in the system's default browser
  tags$script(HTML("
    function openExternalLink() {
      if (window.Shiny && window.Shiny.setInputValue) {
        Shiny.setInputValue('open_external', Math.random());
      } else {
        window.open('https://recurrenceonline.com/', '_blank');
      }
    }
  ")),
  
  # Main layout
  sidebarLayout(
    sidebarPanel(
      class = "input-box",
      width = 6, # Adjust width as needed for sidebar
      # Input fields within the sidebarPanel
      fluidRow(tags$style("[type = 'number'] {font-size:13px}"), #font size of numeric input values
               column(
                 width = 4,
                 card(
                   radioButtons("First_malig", HTML("<span style='font-size: 13px;'>Is this the first malignancy?</span>"), choices = c("Yes", "No", "NA"), selected = "Yes", inline = TRUE),
                   sliderInput("Age", HTML("<span style='font-size: 13px' class = 'mandatory-field' id = 'age'>Age at diagnosis (18-100)</span>"), 
                               value = 65, min = 18, max = 100, step = 1, ticks = FALSE),
                   radioButtons("Sex", HTML("<span style='font-size: 13px;'>Sex</span>"), choices = c("Male", "Female"), selected = "Female", inline = TRUE),
                   radioButtons("Race", HTML("<span style='font-size: 13px;'>Race</span>"), choices = c("White", "Black", "Asian"), selected = "White", inline = TRUE),
                   radioButtons("Surgery", HTML("<span style='font-size: 13px;'>Surgery</span>"), choices = c("Yes", "No"), inline = TRUE, selected = "Yes"),
                   numericInput("Size", HTML("<span class='mandatory-field' id='size_label' style='font-size: 13px;'>Tumor size (mm)</span>"), min = 0, max = 989, "")
                 )
               ),
               column(
                 width = 4,
                 card(
                   numericInput("No_of_LN", HTML("<span style='font-size: 13px' class='mandatory-field' id='ln_investigated_label'>Lymph nodes investigated</span>"), min = 0, max = 90, ""),
                   numericInput("No_of_posLN", HTML("<span style='font-size: 13px' class='mandatory-field' id='pos_ln_label'>Positive lymph nodes</span>"), min = 0, max = 90, ""),
                   radioButtons("HER2", HTML("<span style='font-size: 13px;'>HER2 status</span>"), choices = c("Positive", "Negative", "NA"), selected = "NA", inline = TRUE),
                   radioButtons("ESR1", HTML("<span style='font-size: 13px;'>Estrogen receptor status</span>"), choices = c("Positive", "Negative", "NA"), selected = "NA", inline = TRUE),
                   radioButtons("PGR", HTML("<span style='font-size: 13px;'>Progesterone receptor status</span>"), choices = c("Positive", "Negative", "NA"), selected = "NA", inline = TRUE)
                   
                 )
               ),
               column(
                 width = 4,
                 card(
                   selectInput("Histology", HTML("<span style='font-size: 13px' class='mandatory-field' id='histology'>Histology</span>"), choices = c("Infiltrating duct carcinoma", "Lobular carcinoma", 
                                                                                                                 "Mucinous adenocarcinoma", "Tubular adenocarcinoma", "Others"), selected = "Infiltrating duct carcinoma", selectize = FALSE),
                   radioButtons("Stage", HTML("<span style='font-size: 13px;'>Stage</span>"), choices = c("1", "2", "3", "4", "NA"), inline = TRUE, selected = "NA"),
                   radioButtons("Grade", HTML("<span style='font-size: 13px;'>Grade</span>"), choices = c("1", "2", "3", "4", "NA"), inline = TRUE,selected = "NA"),
                   radioButtons("T", HTML("<span style='font-size: 13px;'>T</span>"), choices = c("1", "2", "3", "4", "NA"), inline = TRUE,selected = "NA"),
                   radioButtons("M", HTML("<span style='font-size: 13px;'>M</span>"), choices = c("0", "1","NA"), inline = TRUE, selected = "NA")
                 )
               )
      ),
      
      
      # Action buttons placed below the input fields
      fluidRow(
        column(
          width = 12,
          tags$div(
            class = "terms-checkbox",
            checkboxInput("terms_checkbox", HTML("<span>Please read and accept the <a href='https://recurrenceonline.com/?q=node/44' target='_blank'>terms of use</a> <span class='mandatory-field'></span></span>"), value = FALSE)
          ),
          tags$div(
            class = "action-buttons", # Apply action-buttons class for CSS adjustments
            actionButton("submitbutton", "Submit", icon = icon("play"),
                         style = "color: #fff; background-color: #03A892; border-color: #DFD9DF"),
            actionButton("resetbutton", "Reset", icon = icon("refresh")),
            actionButton("demobutton","Load random data", icon = icon("table"))
            
          )
        )
      )
    ),
    
    # For displaying results, error messages
    mainPanel(
      width = 6,
      tags$div(
        style = "margin-left: 20px; height: 60%; width: 92%",  # Add margin to top of the result output
        tags$div(style = "color: red;", textOutput("validation_message")),
        textOutput("contents"),
        withSpinner(plotOutput("barplot",height = "400px", width = "550px")),
        uiOutput("conclusion_text"), # Placeholder for dynamic conclusion text
        
        tags$div(
          style = "display: flex; align-items: center;",
          tags$div(style = "margin-top: 16px;", textInput("patientID", NULL, "", width = "200px", placeholder = "Enter case number")),
          tags$div(style = "margin-left: 10px;", downloadButton("downloadData", "Download report as PDF"))
        )
      )
    )
    
  ),
  
  # Footer
  tags$footer(
    class = "footer-with-bar",
    style = "color: white;", # Adjust text color in the footer bar
    tags$p(
      HTML(paste("Copyright &copy; 2009 -", current_year, " | ", "RecurrenceOnline.com", " | ", "All rights reserved", " | ", "How to cite", " | ",
                 tags$a(href = "mailto:gyorffy.balazs@yahoo.com", "Contact", style = "color: inherit;"))
      )
    )
  )
  
)


##################################SERVER#####################################################

server <- function(input, output, session) {
  
  # Placeholder for validation messages
  output$validation_message <- renderText({
    ""
  })
  
  # Mappings from categorical to numerical values
  mappings <- list(
    Histology = c("Infiltrating duct carcinoma" = 1, "Lobular carcinoma" = 2,
                  "Mucinous adenocarcinoma" = 3, "Tubular adenocarcinoma" = 4, "Others" = 5),
    HER2 = c("Positive" = 1, "Negative" = 0, "NA" = NA),
    ESR1 = c("Positive" = 1, "Negative" = 0, "NA" = NA),
    PGR = c("Positive" = 1, "Negative" = 0, "NA" = NA),
    Grade = c("1" = 1, "2" = 2, "3" = 3, "4" = 4, "NA" = NA),
    First_malig = c("Yes" = 1, "No" = 0, "NA" = NA),
    Sex = c("Male" = 1, "Female" = 0),
    Race = c("White" = 1, "Black" = 2, "Asian" = 3),
    Surgery = c("Yes" = 1, "No" = 0)
  )
  
  # Reactive expression to handle input conversion and validation
  datasetInput <- eventReactive(input$submitbutton, {

    # Convert inputs to a data frame
    data <- data.frame(
      Age = as.numeric(input$Age),
      Sex = mappings$Sex[input$Sex],
      Race = mappings$Race[input$Race],
      First_malig = mappings$First_malig[input$First_malig],
      Size = as.numeric(input$Size),
      No_of_LN = as.numeric(input$No_of_LN),
      No_of_posLN = as.numeric(input$No_of_posLN),
      Histology = mappings$Histology[input$Histology],
      HER2 = mappings$HER2[input$HER2],
      ESR1 = mappings$ESR1[input$ESR1],
      PGR = mappings$PGR[input$PGR],
      Stage = as.numeric(input$Stage),
      Grade = mappings$Grade[input$Grade],
      T = as.numeric(input$T),
      M = as.numeric(input$M),
      Surgery = mappings$Surgery[input$Surgery],
      Diag_year = NA,
      stringsAsFactors = FALSE
    )
    
    
  })
  
  # Define the model lists for prediction
  models_with_chemo <- chemo_models  
  models_without_chemo <- nochemo_models 
  
  # Variables to hold probabilities
  probability_with_chemo <- reactiveVal(NULL)
  probability_without_chemo <- reactiveVal(NULL)
  
  # Variable to store plot data
  plot_data <- reactiveVal(NULL)

  # Inside observeEvent for submit button
  observeEvent(input$submitbutton, {
    
    # Validate that the terms checkbox is checked
    validate(
      need(input$terms_checkbox, {
        output$validation_message <- renderText("Please read and accept the terms of use to proceed!")
        FALSE
      })
    )
    
    # Combined validation for required fields
    validate(
      need(input$No_of_posLN != "" && input$No_of_LN != "" && input$Size != "", {
        output$validation_message <- renderText("All marked fields are required!")
        FALSE
      })
    )
    
    output$validation_message <- renderText("") # Clear validation messages if validation passes
    
    show_modal_spinner(spin = "fading-circle", text = "Please Wait...")
    
    data <- datasetInput()
    
    # Function to predict probability using a list of models
    predict_probability <- function(models, data) {
      probabilities <- sapply(models, function(model) {
        prediction <- h2o.predict(model, as.h2o(data))
        as.vector(prediction$p1)
      })
      mean(probabilities, na.rm = TRUE)
    }
    
    # Calculate probabilities for both scenarios
    probability_with_chemo(predict_probability(chemo_models, data))
    probability_without_chemo(predict_probability(nochemo_models, data))
    
    predictions <- data.frame(
      Scenario = factor(c("Without chemotherapy", "With chemotherapy"), 
                        levels = c("Without chemotherapy", "With chemotherapy")),
      Probability = c(probability_without_chemo(), probability_with_chemo())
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
           x = "", y = "Probability of death after 5 years (%)") +
      scale_y_continuous(labels = scales::percent, limits = c(0, 1)) +
      scale_fill_manual(values = c("#d62728","#2ca02c")) +  
      theme(
        plot.title = element_text(size = 20, hjust = 0.5, color = "black"),  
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
    
    absolute_reduction <- round((probability_without_chemo() - probability_with_chemo()) * 100, 1)  
    relative_reduction <- round(((probability_without_chemo() - probability_with_chemo()) / probability_without_chemo()) * 100, 1)
    
    with_chemo <- round(probability_with_chemo() * 100, 1)
    without_chemo <- round(probability_without_chemo() * 100, 1)
    
    if (probability_with_chemo() < probability_without_chemo()) {
      conclusion <- HTML(paste(
        "<dl>",
        "<strong>CONCLUSION:</strong>", "<br>",
        "<ul>",
        "<li>Gradient boosting was employed to predict the probability of death after 5 years utilizing data of <strong>282,185</strong> breast cancer patients who received chemotherapy and <strong>392,737</strong> breast cancer patients who did not receive chemotherapy.</li>",
        "<li>Probability of death after 5 years with chemotherapy: <strong>", with_chemo, "%,</strong> without chemotherapy: <strong>", without_chemo, "%</strong>. </li>",
        "<li><span class='highlight'>Chemotherapy can reduce the absolute risk of death by <strong>", absolute_reduction, "%</strong> and relative risk of death by <strong>", relative_reduction, "%</strong>.</span></li>",  # Added span with class 'highlight'
        "</ul>",
        "</dl>"
      ))
    }else {
      conclusion <- HTML(paste(
        "<dl>",
        "<strong>CONCLUSION:</strong>", "<br>",
        "<ul>",
        "<li>Gradient boosting was employed to predict the probability of death after 5 years utilizing data of <strong>282,185</strong> breast cancer patients who received chemotherapy and <strong>392,737</strong> breast cancer patients who did not receive chemotherapy.</li>",
        "<li>Probability of death after 5 years with chemotherapy: <strong>", with_chemo, "%,</strong> without chemotherapy: <strong>", without_chemo, "%</strong>. </li>",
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
      updateRadioButtons(session, "First_malig", selected = "Yes")
      updateSliderInput(session, "Size", value = "")
      updateNumericInput(session, "No_of_LN", value = "")
      updateNumericInput(session, "No_of_posLN", value = "")
      updateSelectInput(session, "Histology", selected = "Infiltrating duct carcinoma")
      updateRadioButtons(session, "HER2", selected = "Yes")
      updateRadioButtons(session, "ESR1", selected = "Yes")
      updateRadioButtons(session, "PGR", selected = "Yes")
      updateRadioButtons(session, "Stage", selected = "NA")
      updateRadioButtons(session, "Grade", selected = "NA")
      updateRadioButtons(session, "T", selected = "NA")
      updateRadioButtons(session, "M", selected = "NA")
      updateRadioButtons(session, "Surgery", selected = "Yes")
      updateSliderInput(session, "Age", value = 65, min = 18, max = 100, step = 1)
      updateRadioButtons(session, "Sex", selected = "Female")
      updateRadioButtons(session, "Race", selected = "White")
      updateTextInput(session, "patientID", value = "")
      
      #clear the reactive values
      plot_data(NULL)
      probability_with_chemo(NULL)
      probability_without_chemo(NULL)
      
      # Reset error message text
      output$validation_message <- renderText({
        "Server is ready for calculation!"
      })
 
      })

  
  # Define multiple sets of demo data
  demo_data_list <- list(
    list(
      First_malig = "No", Size = 19, No_of_LN = 19, No_of_posLN = 1, Histology = "Infiltrating duct carcinoma",
      HER2 = "NA", ESR1 = "NA", PGR = "NA", Stage = 2, Grade = "1",
      T = 1, M = 0, Surgery = "Yes", Age = 71, Sex = "Female", Race = "White"
    ),
    list(
      First_malig = "Yes", Size = 12, No_of_LN = 1, No_of_posLN = 0, Histology = "Lobular carcinoma",
      HER2 = "NA", ESR1 = "Positive", PGR = "Positive", Stage = 1, Grade = "2",
      T = 1, M = 0, Surgery = "Yes", Age = 65, Sex = "Female", Race = "White"
    ),
    list(
      First_malig = "Yes", Size = 150, No_of_LN = 15, No_of_posLN = 4, Histology = "Mucinous adenocarcinoma",
      HER2 = "Positive", ESR1 = "Positive", PGR = "NA", Stage = 3, Grade = "3",
      T = 2, M = 1, Surgery = "No", Age = 59, Sex = "Female", Race = "Black"
    ),
    list(
      First_malig = "No", Size = 25, No_of_LN = 7, No_of_posLN = 1, Histology = "Tubular adenocarcinoma",
      HER2 = "Negative", ESR1 = "Negative", PGR = "NA", Stage = 2, Grade = "1",
      T = 1, M = 0, Surgery = "Yes", Age = 58, Sex = "Female", Race = "Asian"
    )
  )
  
  # Event handler for demo button
  observeEvent(input$demobutton, {
    # Select a random set of demo data
    demo_data <- demo_data_list[[sample(length(demo_data_list), 1)]]
    
    # Update input fields with the demo data
    updateRadioButtons(session, "First_malig", selected = demo_data$First_malig)
    updateNumericInput(session, "Size", value = demo_data$Size)
    updateNumericInput(session, "No_of_LN", value = demo_data$No_of_LN)
    updateNumericInput(session, "No_of_posLN", value = demo_data$No_of_posLN)
    updateSelectInput(session, "Histology", selected = demo_data$Histology)
    updateRadioButtons(session, "HER2", selected = demo_data$HER2)
    updateRadioButtons(session, "ESR1", selected = demo_data$ESR1)
    updateRadioButtons(session, "PGR", selected = demo_data$PGR)
    updateRadioButtons(session, "Stage", selected = demo_data$Stage)
    updateRadioButtons(session, "Grade", selected = demo_data$Grade)
    updateRadioButtons(session, "T", selected = demo_data$T)
    updateRadioButtons(session, "M", selected = demo_data$M)
    updateRadioButtons(session, "Surgery", selected = demo_data$Surgery)
    updateSliderInput(session, "Age", value = demo_data$Age)
    updateRadioButtons(session, "Sex", selected = demo_data$Sex)
    updateRadioButtons(session, "Race", selected = demo_data$Race)
    
  })
  
  # Status/Output Text Box
  output$contents <- renderText({
    if (input$submitbutton>0) { 
      isolate("") 
    } else {
      return("Server is ready for calculation!")
    }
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
      subtitle_text <- "An advanced AI model for the prediction of clinical benefit from adjuvant chemotherapy in breast cancer"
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
      grid.text("RecurrenceOnline AI clinical classifier for breast cancer", x = unit(0.22, "npc"), y = unit(0.8, "npc"), just = "left", gp = gpar(fontsize = 12))
      popViewport()
      
      # Input Data Section Header
      input_data_header_vp <- viewport(layout.pos.row = 6, layout.pos.col = 1)
      pushViewport(input_data_header_vp)
      grid.text("Input data:", x = unit(0.0001, "npc"), y = unit(0.5, "npc"), just = "left", gp = gpar(fontsize = 14, fontface = "bold"))
      popViewport()
      
      # Collect input labels and values
      input_labels <- c(
        "Is this the first malignancy?", "Age at diagnosis", "Sex", "Race", "Surgery",
        "Tumor size (mm)", "Lymph nodes investigated", "Positive lymph nodes",
        "HER2 status", "Estrogen receptor status", "Progesterone receptor status",
        "Histology", "Stage", "Grade", "T", "M"
      )
      
      input_values <- c(
        input$First_malig, input$Age, input$Sex, input$Race, input$Surgery,
        input$Size, input$No_of_LN, input$No_of_posLN,
        input$HER2, input$ESR1, input$PGR,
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
          padding = unit(c(2, 1.5), "mm")   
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
      analysis_details_text <- "Gradient Boosting was employed to predict the probability of death after 5 years utilizing data of 282,185 breast 
cancer patients who received chemotherapy and 392,737 breast cancer patients who did not receive chemotherapy."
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
          scale_fill_manual(values = c("#d62728","#2ca02c")) +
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
        bquote("• Probability of death after 5 years with chemotherapy: " * .(round(probability_with_chemo() * 100, 1)) * "%, without chemotherapy: " * .(round(probability_without_chemo() * 100, 1)) * "%."),
        bquote("• Chemotherapy can reduce the absolute risk of death by " * .(round((probability_without_chemo() - probability_with_chemo()) * 100, 1)) * "% and the relative risk of death by " * .(round((probability_without_chemo() - probability_with_chemo()) / probability_without_chemo() * 100, 1)) * "%.")
      )
      
      text_vp <- viewport(layout.pos.row = 12, layout.pos.col = 1)
      pushViewport(text_vp)
      
      for (i in 1:length(conclusion_text)) {
        y_position <- unit(0.8 - (i - 1) * 0.2, "npc")
        
        if (i == 2) {  # Highlight the second sentence in yellow
          # Calculate the width of the text for the rectangle
          text_width <- grobWidth(textGrob(conclusion_text[[i]], gp = gpar(fontsize = 12)))
          
          # Draw a rectangle behind the text
          grid.rect(x = unit(0.05, "npc") + text_width / 2, y = y_position, 
                    width = text_width, height = unit(1, "lines"), 
                    just = "center", gp = gpar(fill = "yellow", col = NA))
          
          # Draw the text over the rectangle
          grid.text(conclusion_text[[i]], 
                    x = unit(0.05, "npc"), 
                    y = y_position, 
                    just = "left", 
                    gp = gpar(fontsize = 12))
        } else {
          grid.text(conclusion_text[[i]], 
                    x = unit(0.05, "npc"), 
                    y = y_position, 
                    just = "left", 
                    gp = gpar(fontsize = 12))
        }
      }
      
      popViewport()
      
      # Reference and Copyright
      copyright_text <- "RecurrenceOnline.com Copyright © 2009-2024"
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




