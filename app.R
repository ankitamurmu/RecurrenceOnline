library(shiny)
library(shinythemes)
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
  theme = bs_theme(version = 5, bootswatch = "yeti"), 
  
  # Custom CSS for input elements and layout
  tags$head(
    tags$style(HTML("
    .header {
    padding: 5px;
    display: flex;
    justify-content: space-between;
    align-items: center;
    color: #fff; /* Text color */
    height: 60px; /* Height of the header */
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
    font-size: 24px; /* Adjust title font size */
    font-weight: bold; /* Make title bold */
    color: #000000;
    }
    .header-subtitle {
    margin: 0;
    font-size: 12px; /* Adjust subtitle font size */
    color: #404040; /* Text color */
    }
      .header-button {
        text-align: right; 
        margin-left: auto; /* Pushes the button to the far right */
      }
      .selectize-input,
      .radio-inline {
        font-size: 9px !important; /* Change this value to adjust the font size of choices */
        color: #000000;
      }
      .selectize-dropdown .selectize-dropdown-content {
        font-size: 9px !important; /* Adjust font size in dropdown list */
        color: #000000;
      }

      .footer-without-bar {
        font-size: 12px;
        text-align: right;
        color: #555;
        padding: 10px 0;
      }
      .footer-with-bar {
        font-size: 10px;
        text-align: center;
        color: #555;
        margin-top: 10px;
        padding: 10px 0;
        background-color: #337ab7; /* Background color of the footer bar */
        border-color: #2e6da4;
      }
      .footer-with-bar p,
      .footer-without-bar p {
        margin: 0;
      }
      
      /* Adjustments for radio buttons and their labels */
      .radio-inline label,
      .radio label {
        color: #000000; /* Change this to your desired color */
        font-weight: bold;
      }
      
      /* Adjust the color of the action buttons */
      .action-buttons .btn-primary {
        background-color: #000000; /* Change this to your desired color */
        border-color: #000000;
      }
      .action-buttons {
        text-align: center; /* Center-align the action buttons */
      }
    "))
  ),
  
  # Header with logo, title, and external link as button
  tags$header(
    class = "header",
    tags$div(
      class = "header-content",
      tags$img(src = "newlogo.png", height = "50px", class = "header-logo"),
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
      width = 8, # Adjust width as needed for sidebar
      # Input fields within the sidebarPanel
      fluidRow(tags$style("[type = 'number'] {font-size:9px}"), #font size of numeric input
        column(
          width = 3,
          card(
            class = "bg-secondary",
            style = "font-size: 6px;",
            radioButtons("First_malig", HTML("<span style='font-size: 11px;'>Is this the first malignancy?</span>"), choices = c("Yes", "No", "NA"), inline = TRUE, selected = character(0)),
            numericInput("Age", HTML("<span style='font-size: 11px;'>Age at diagnosis<br><small><i>(between 18 and 100)</i></small></span>"), value = 0, min = 18, max = 100),
            radioButtons("Sex", HTML("<span style='font-size: 11px;'>Sex</span>"), choices = c("Male", "Female"), selected = character(0), inline = TRUE),
            radioButtons("Race", HTML("<span style='font-size: 11px;'>Race</span>"), choices = c("White", "Black", "Asian"), selected = character(0), inline = TRUE),
            radioButtons("Surgery", HTML("<span style='font-size: 11px;'>Surgery</span>"), choices = c("Yes", "No"), inline = TRUE, selected = character(0))
          )
        ),
        column(
          width = 2,
          card(
            class = "bg-secondary",
            numericInput("Size", HTML("<span style='font-size: 11px;'>Tumor Size<br><small><i>(in mm)</i></small></span>"), ""),
            numericInput("No_of_LN", HTML("<span style='font-size: 11px;'>Lymph nodes investigated</span>"), ""),
            numericInput("No_of_posLN", HTML("<span style='font-size: 11px;'>Positive lymph nodes</span>"), "")
          )
        ),
        column(
          width = 4,
          card(
            class = "bg-secondary",
            selectInput("Histology", HTML("<span style='font-size: 11px;'>Histology</span>"), choices = c("Select", "Infiltrating duct carcinoma", "Lobular carcinoma", "Mucinous adenocarcinoma", "Tubular adenocarcinoma", "Others")),
            radioButtons("HER2", HTML("<span style='font-size: 11px;'>HER2 Status</span>"), choices = c("Positive", "Negative", "NA"), inline = TRUE, selected = character(0)),
            radioButtons("ESR1", HTML("<span style='font-size: 11px;'>Estrogen Receptor Status</span>"), choices = c("Positive", "Negative", "NA"), inline = TRUE, selected = character(0)),
            radioButtons("PGR", HTML("<span style='font-size: 11px;'>Progesterone Receptor Status</span>"), choices = c("Positive", "Negative", "NA"), inline = TRUE, selected = character(0))
          )
        ),
        column(
          width = 3,
          card(
            class = "bg-secondary",
            radioButtons("Stage", HTML("<span style='font-size: 11px;'>Stage</span>"), choices = c("1", "2", "3", "4"), inline = TRUE, selected = character(0)),
            radioButtons("Grade", HTML("<span style='font-size: 11px;'>Grade</span>"), choices = c("I", "II", "III", "IV"), inline = TRUE, selected = character(0)),
            radioButtons("T", HTML("<span style='font-size: 11px;'>T</span>"), choices = c("1", "2", "3", "4"), inline = TRUE, selected = character(0)),
            radioButtons("M", HTML("<span style='font-size: 11px;'>M</span>"), choices = c("0", "1"), inline = TRUE, selected = character(0))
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
            actionButton("dumybutton","Load demo data", icon = icon("table"))
            
          )
        )
      )
    ),
    
    # No main panel to display results separately
    #mainPanel(width = 0)
    
    mainPanel(
      width = 4,
      # Results/output panel
      tags$div(
        style = "height: 60%; width: 80%",
        #h3("Results will appear here", style = "font-size: 30px; text-align: center;"),
        plotOutput("barplot")
      )
    )
    
  ),
  
  # Footer
  tags$footer(
    class = "footer-without-bar",
    style = "color: black;",
    tags$p("How to cite: manuscript submitted for publication")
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
  ),
  
  add_busy_spinner(spin = "fading-circle", 
                   color = "#112446",
                   position = "bottom-right")
)




############################SERVER#####################################################

server <- function(input, output, session) {
  
  # Mappings from categorical to numerical values
  mappings <- list(
    Histology = c("Infiltrating duct carcinoma" = 1, "Lobular carcinoma" = 2,
                  "Mucinous adenocarcinoma" = 3, "Tubular adenocarcinoma" = 4, "Others" = 5),
    HER2 = c("Positive" = 1, "Negative" = 0, "NA" = NA),
    ESR1 = c("Positive" = 1, "Negative" = 0, "NA" = NA),
    PGR = c("Positive" = 1, "Negative" = 0, "NA" = NA),
    Grade = c("I" = 1, "II" = 2, 
              "III" = 3, "IV" = 4),
    First_malig = c("Yes" = 1, "No" = 0, "NA" = NA),
    Sex = c("Male" = 1, "Female" = 0),
    Race = c("White" = 1, "Black" = 2, "Asian" = 3),
    Surgery = c("Yes" = 1, "No" = 0)
  )
  
  
  # Reactive expression to handle input conversion
  datasetInput <- eventReactive(input$submitbutton, {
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
      mean(probabilities)  # Return the average probability across models
    }
    
    # Calculate probabilities for both scenarios
    probability_with_chemo <- predict_probability(models_with_chemo, data)
    probability_without_chemo <- predict_probability(models_without_chemo, data)
    
    # Create a data frame for the predictions
    predictions <- data.frame(
      Scenario = c("With Chemotherapy", "Without Chemotherapy"),
      Probability = c(probability_with_chemo, probability_without_chemo)
    )
    
    predictions
  })
  
  # Render bar plot for predictions
  output$barplot <- renderPlot({
    df <- datasetInput()
    
    if (nrow(df) == 0) {
      return(NULL)  # No data to plot
    }
    
    ggplot(df, aes(x = Scenario, y = Probability, fill = Scenario)) +
      geom_bar(stat = "identity", width = 0.5, show.legend = FALSE) +
      geom_text(aes(label = scales::percent(Probability, accuracy = 0.1)),
                vjust = -0.5, color = "black", size = 6) +
      theme_classic() +
      labs(title = "RESULTS",
           x = "", y = "Probability of death after 5 years (%)") +
      scale_y_continuous(labels = scales::percent, limits = c(0, 1))+
      theme(
        plot.title = element_text(size = 20, hjust = 0.5),  # Change title size and adjust it to center
        axis.text.x = element_text(size = 11),  # Change x-axis text size
        axis.text.y = element_text(size = 11),  # Change y-axis text size
        axis.title.x = element_text(size = 11), # Change x-axis title size
        axis.title.y = element_text(size = 11)  # Change y-axis title size
      )
  })
  
  
  # Function to reset all input values
  resetInputs <- function() {
    updateRadioButtons(session, "First_malig", selected = character(0))
    updateNumericInput(session, "Size", value = "")
    updateNumericInput(session, "No_of_LN", value = "")
    updateNumericInput(session, "No_of_posLN", value = "")
    updateSelectInput(session, "Histology", selected = "Select")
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
    
    # Scroll to the top of the page after reset
    #session$sendCustomMessage(type = "scrollTop")
  }
  
  # Event handler for reset button
  observeEvent(input$resetbutton, {
    resetInputs()  # Call the function to reset all inputs
  })
  
  
  #open the old recurrence online platform
  observeEvent(input$open_external, {
    browseURL("https://recurrenceonline.com/")
  })
  
  # Define multiple sets of dummy data
  dummy_data_list <- list(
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
      HER2 = "Positive", ESR1 = "Positive", PGR = "Unknown", Stage = 3, Grade = "II",
      T = 3, M = 0, Surgery = "Yes", Age = 37, Sex = "Female", Race = "Black"
    ),
    list(
      First_malig = "Yes", No_of_LN = 12, No_of_posLN = 12, Histology = "Others",
      HER2 = "NA", ESR1 = 0, PGR = 0, Stage = 4, Grade = "III",
      T = 4, M = 0, Surgery = "Yes", Age = 59, Sex = "Female", Race = "Asian"
    )
    # Add more dummy data sets as needed
  )
  
  # Event handler for loading dummy data
  observeEvent(input$dumybutton, {
    # Randomly select a dummy data set
    selected_dummy_data <- dummy_data_list[[sample(1:length(dummy_data_list), 1)]]
    
    # Update the input fields with selected dummy data
    updateRadioButtons(session, "First_malig", selected = selected_dummy_data$First_malig)
    updateNumericInput(session, "Size", value = selected_dummy_data$Size)
    updateNumericInput(session, "No_of_LN", value = selected_dummy_data$No_of_LN)
    updateNumericInput(session, "No_of_posLN", value = selected_dummy_data$No_of_posLN)
    updateSelectInput(session, "Histology", selected = selected_dummy_data$Histology)
    updateRadioButtons(session, "HER2", selected = selected_dummy_data$HER2)
    updateRadioButtons(session, "ESR1", selected = selected_dummy_data$ESR1)
    updateRadioButtons(session, "PGR", selected = selected_dummy_data$PGR)
    updateSelectInput(session, "Stage", selected = selected_dummy_data$Stage)
    updateSelectInput(session, "Grade", selected = selected_dummy_data$Grade)
    updateSelectInput(session, "T", selected = selected_dummy_data$T)
    updateSelectInput(session, "M", selected = selected_dummy_data$M)
    updateRadioButtons(session, "Surgery", selected = selected_dummy_data$Surgery)
    updateNumericInput(session, "Age", value = selected_dummy_data$Age)
    updateRadioButtons(session, "Sex", selected = selected_dummy_data$Sex)
    updateRadioButtons(session, "Race", selected = selected_dummy_data$Race)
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

