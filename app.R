library(shiny)
library(shinybusy) #add spinner/gif/progress bar when server is busy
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

# Get current year dynamically for the page
current_year <- format(Sys.Date(), "%Y")

#define user interface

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
    .selectize-input,
    .radio-inline {
    font-size: 13px !important; /* Change this value to adjust the font size of choices */
    color: #000000;
    }
    .selectize-dropdown .selectize-dropdown-content {
    font-size: 13px !important; /* Adjust font size in dropdown list */
    color: #000000;
    }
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
    .shiny-output-error-validation {
    color: red;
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
        tags$i("Predict the Benefit from Chemotherapy", class = "header-subtitle")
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
  
  #button to paper pdf
  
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
      width = 6, # Adjust width as needed for sidebar
      # Input fields within the sidebarPanel
      fluidRow(tags$style("[type = 'number'] {font-size:13px}"), #font size of numeric input values
               column(
                 width = 4,
                 card(
                   radioButtons("First_malig", HTML("<span style='font-size: 13px;'>Is this the first malignancy?</span>"), choices = c("Yes", "No", "NA"), inline = TRUE, selected = character(0)),
                   numericInput("Age", HTML("<span style='font-size: 13px;'>Age at diagnosis<br><small><i>(between 18 and 100)</i></small></span>"), value = 0, min = 18, max = 100),
                   radioButtons("Sex", HTML("<span style='font-size: 13px;'>Sex</span>"), choices = c("Male", "Female"), selected = character(0), inline = TRUE),
                   radioButtons("Race", HTML("<span style='font-size: 13px;'>Race</span>"), choices = c("White", "Black", "Asian"), selected = character(0), inline = TRUE),
                   radioButtons("Surgery", HTML("<span style='font-size: 13px;'>Surgery</span>"), choices = c("Yes", "No"), inline = TRUE, selected = character(0)),
                   numericInput("Size", HTML("<span class='mandatory-field' id='size_label' style='font-size: 13px;'>Tumor Size</span><br><small><i>(in mm)</i></small></span>"), "")
                 )
               ),
               column(
                 width = 4,
                 card(
                   numericInput("No_of_LN", HTML("<span class='mandatory-field' id='ln_investigated_label'>Lymph nodes investigated</span>"), ""),
                   numericInput("No_of_posLN", HTML("<span class='mandatory-field' id='pos_ln_label'>Positive lymph nodes</span>"), ""),
                   selectInput("Histology", HTML("<span style='font-size: 13px;'>Histology</span>"), choices = c("", "Infiltrating duct carcinoma", "Lobular carcinoma", "Mucinous adenocarcinoma", "Tubular adenocarcinoma", "Others")),
                   radioButtons("HER2", HTML("<span style='font-size: 13px;'>HER2 Status</span>"), choices = c("Positive", "Negative", "NA"), inline = TRUE, selected = character(0)),
                   radioButtons("ESR1", HTML("<span style='font-size: 13px;'>Estrogen Receptor Status</span>"), choices = c("Positive", "Negative", "NA"), inline = TRUE, selected = character(0)),
                   radioButtons("PGR", HTML("<span style='font-size: 13px;'>Progesterone Receptor Status</span>"), choices = c("Positive", "Negative", "NA"), inline = TRUE, selected = character(0))
                   
                 )
               ),
               column(
                 width = 4,
                 card(
                   radioButtons("Stage", HTML("<span style='font-size: 13px;'>Stage</span>"), choices = c("1", "2", "3", "4"), inline = TRUE, selected = character(0)),
                   radioButtons("Grade", HTML("<span style='font-size: 13px;'>Grade</span>"), choices = c("I", "II", "III", "IV"), inline = TRUE, selected = character(0)),
                   radioButtons("T", HTML("<span style='font-size: 13px;'>T</span>"), choices = c("1", "2", "3", "4"), inline = TRUE, selected = character(0)),
                   radioButtons("M", HTML("<span style='font-size: 13px;'>M</span>"), choices = c("0", "1"), inline = TRUE, selected = character(0))
                 )
               )
      ),
      
      
      # Action buttons placed below the input fields
      fluidRow(
        column(
          width = 12,
          tags$div(
            class = "action-buttons", # Apply action-buttons class for CSS adjustments
            actionButton("submitbutton", "Submit", icon = icon("play"),
                         style = "color: #fff; background-color: #03A892; border-color: #DFD9DF"),
            actionButton("resetbutton", "Reset", icon = icon("refresh")),
            actionButton("demobutton","Load demo data", icon = icon("table"))
            
          )
        )
      )
    ),
    
    mainPanel(
      width = 6,
      tags$div(
        style = "margin-left: 20px; height: 60%; width: 80%",  # Add margin to top of the result output
        plotOutput("barplot"),
        add_busy_spinner(spin = "fading-circle", 
                         color = "#112446",
                         position = "bottom-right")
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
  
  # Mappings from categorical to numerical values
  mappings <- list(
    Histology = c("Infiltrating duct carcinoma" = 1, "Lobular carcinoma" = 2,
                  "Mucinous adenocarcinoma" = 3, "Tubular adenocarcinoma" = 4, "Others" = 5),
    HER2 = c("Positive" = 1, "Negative" = 0, "NA" = NA),
    ESR1 = c("Positive" = 1, "Negative" = 0, "NA" = NA),
    PGR = c("Positive" = 1, "Negative" = 0, "NA" = NA),
    Grade = c("I" = 1, "II" = 2, "III" = 3, "IV" = 4),
    First_malig = c("Yes" = 1, "No" = 0, "NA" = NA),
    Sex = c("Male" = 1, "Female" = 0),
    Race = c("White" = 1, "Black" = 2, "Asian" = 3),
    Surgery = c("Yes" = 1, "No" = 0)
  )
  
  # Reactive expression to handle input conversion and validation
  datasetInput <- eventReactive(input$submitbutton, {
    
    # Using validate and need to ensure that required fields are not missing or NA
    validate(
      need(input$No_of_posLN != "" && (input$No_of_LN) != "" && (input$Size) != "" &&
             (input$First_malig) != "" && (input$Age) != "" && (input$Sex) != "" &&
             (input$Race) != "" && (input$Surgery) != "" && (input$HER2) != "" &&
             (input$ESR1) != "" && (input$PGR) != "" && (input$Stage) != "" && (input$Histology) != "" &&
             (input$Grade) != "" && (input$T) != "" && (input$M) != "","All fields are required!")
    )
    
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
      stringsAsFactors = FALSE
    )
    
    # Define the model lists for prediction
    models_with_chemo <- chemo_models  # Ensure these models are preloaded
    models_without_chemo <- nochemo_models  # Ensure these models are preloaded
    
    # Function to predict probability using a list of models
    predict_probability <- function(models, data) {
      probabilities <- sapply(models, function(model) {
        prediction <- h2o.predict(model, as.h2o(data))
        # the prediction returns a column 'p1' for the probability of death
        as.vector(prediction$p1)
      })
      mean(probabilities, na.rm = TRUE)  # Return the average probability across models, ignoring NA values
    }
    
    # Calculate probabilities for both scenarios
    probability_with_chemo <- predict_probability(models_with_chemo, data)
    probability_without_chemo <- predict_probability(models_without_chemo, data)
    
    # Create a data frame for the predictions
    predictions <- data.frame(
      Scenario = factor(c("Without Chemotherapy", "With Chemotherapy"), 
                        levels = c("Without Chemotherapy", "With Chemotherapy")),
      Probability = c(probability_without_chemo, probability_with_chemo)
    )
    
    predictions
  })
  
  # Render bar plot for predictions
  output$barplot <- renderPlot({
    df <- datasetInput()
    if (is.null(df)) {
      plot.new()
      text(0.5, 0.5, "No valid data provided for plotting.", cex = 1.5)
    } else {
      ggplot(df, aes(x = Scenario, y = Probability, fill = Scenario)) +
        geom_bar(stat = "identity", width = 0.5, show.legend = FALSE) +
        geom_text(aes(label = scales::percent(Probability, accuracy = 0.1)),
                  vjust = -0.5, color = "black", size = 6) +
        theme_classic() +
        labs(title = "RESULTS",
             x = "", y = "Probability of death after 5 years (%)") +
        scale_y_continuous(labels = scales::percent, limits = c(0, 1)) +
        theme(
          plot.title = element_text(size = 20, hjust = 0.5),  # Change title size and adjust it to center
          axis.text.x = element_text(size = 16),  # Change x-axis text size
          axis.text.y = element_text(size = 16),  # Change y-axis text size
          axis.title.x = element_text(size = 16), # Change x-axis title size
          axis.title.y = element_text(size = 16)  # Change y-axis title size
        )
    }
  })
  
  
  # Function to reset all input values
  resetInputs <- function() {
    updateRadioButtons(session, "First_malig", selected = character(0))
    updateNumericInput(session, "Size", value = "")
    updateNumericInput(session, "No_of_LN", value = "")
    updateNumericInput(session, "No_of_posLN", value = "")
    updateSelectInput(session, "Histology", selected = "")
    updateRadioButtons(session, "HER2", selected = character(0))
    updateRadioButtons(session, "ESR1", selected = character(0))
    updateRadioButtons(session, "PGR", selected = character(0))
    updateRadioButtons(session, "Stage", selected = character(0))
    updateRadioButtons(session, "Grade", selected = character(0))
    updateRadioButtons(session, "T", selected = character(0))
    updateRadioButtons(session, "M", selected = character(0))
    updateRadioButtons(session, "Surgery", selected = character(0))
    updateNumericInput(session, "Age", value = 0)
    updateRadioButtons(session, "Sex", selected = character(0))
    updateRadioButtons(session, "Race", selected = character(0))
    
    # Clear the plot output
    output$barplot <- renderPlot(NULL)
  }
  
  # Event handler for reset button
  observeEvent(input$resetbutton, {
    resetInputs()  # Call the function to reset all inputs
    
    
  })
  
  # Define multiple sets of demo data
  demo_data_list <- list(
    list(
      First_malig = "No", Size = 19, No_of_LN = 19, No_of_posLN = 1, Histology = "Infiltrating duct carcinoma",
      HER2 = "NA", ESR1 = "NA", PGR = "NA", Stage = 2, Grade = "I",
      T = 1, M = 0, Surgery = "Yes", Age = 71, Sex = "Female", Race = "White"
    ),
    list(
      First_malig = "Yes", Size = 12, No_of_LN = 1, No_of_posLN = 0, Histology = "Lobular carcinoma",
      HER2 = "NA", ESR1 = "Positive", PGR = "Positive", Stage = 1, Grade = "II",
      T = 1, M = 0, Surgery = "Yes", Age = 65, Sex = "Female", Race = "White"
    ),
    list(
      First_malig = "Yes", Size = 150, No_of_LN = 15, No_of_posLN = 4, Histology = "Mucinous adenocarcinoma",
      HER2 = "Positive", ESR1 = "Positive", PGR = "NA", Stage = 3, Grade = "III",
      T = 2, M = 1, Surgery = "No", Age = 59, Sex = "Male", Race = "Black"
    ),
    list(
      First_malig = "No", Size = 25, No_of_LN = 7, No_of_posLN = 1, Histology = "Tubular adenocarcinoma",
      HER2 = "Negative", ESR1 = "Negative", PGR = "NA", Stage = 2, Grade = "I",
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
    updateNumericInput(session, "Age", value = demo_data$Age)
    updateRadioButtons(session, "Sex", selected = demo_data$Sex)
    updateRadioButtons(session, "Race", selected = demo_data$Race)
    
  })
  
  
  # Open the old recurrence online platform
  observeEvent(input$open_external, {
    browseURL("https://recurrenceonline.com/")
  })
  
}


##################Create the shiny app###########################
#Run the application
shinyApp(ui = ui, server = server)









# Define server (if applicable)
#server <- function(input, output, session) {
# Server logic goes here
#}

# Run the Shiny app
#shinyApp(ui, server)

