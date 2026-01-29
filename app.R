source("global.R")

ui <- fluidPage(
  
  # Logo + title
  titlePanel(
    div(
      style = "display: flex; align-items: center; gap: 15px;", # Flex container for logo + title
      # Logo on the left
      tags$img(
        src = "logo.png",
        style = "height: 4em;" # Adjust to match two lines of text
      ),
      # Title on the right, can wrap over two lines
      div(
        style = "line-height: 1.2em;", # controls vertical spacing between lines
        HTML(
          paste0(
            # First line: Monocytosis with SRSF2
            "<div>",
            "<span><span style='color:red; font-weight:bold;'>MoSAIC: Mo</span>nocytosis</span> with ",
            "<span style='font-style:italic;'><span style='color:red; font-weight:bold;'>S</span>RSF2</span>",
            "</div>",
            # Second line: Automatically Inferred from Counts
            "<div>",
            "<span><span style='color:red; font-weight:bold;'>A</span>utomatically</span> ",
            "<span><span style='color:red; font-weight:bold;'>I</span>nferred</span> from ",
            "<span><span style='color:red; font-weight:bold;'>C</span>ounts</span>",
            "</div>"
          )
        )
      )
    )
  )
  ,
  
  sidebarLayout(
    sidebarPanel(
      
      numericInput("BAS", HTML("Basophils &times; 10<sup>9</sup>/L"), value = NA, step = 0.1),
      numericInput("EO",  HTML("Eosinophils &times; 10<sup>9</sup>/L"), value = NA, step = 0.1),
      numericInput("HGB", "Haemoglobin concentration (g/dL)", value = NA, step = 10),
      numericInput("LY",  HTML("Lymphocytes &times; 10<sup>9</sup>/L"), value = NA, step = 1),
      numericInput("MO",  HTML("Monocytes &times; 10<sup>9</sup>/L"), value = NA, step = 0.1),
      numericInput("NE",  HTML("Neutrophils &times; 10<sup>9</sup>/L"), value = NA, step = 1),
      numericInput("PLT", HTML("Platelets &times; 10<sup>9</sup>/L"), value = NA, step = 10),
      numericInput("WBC", HTML("Total White Blood Cells &times; 10<sup>9</sup>/L"), value = NA, step = 1),
      
      radioButtons(
        "output_type",
        "Prediction type",
        choices = c("Class", "Probability"),
        selected = "Class"
      ),
      
      actionButton("predict", "Run prediction")
    ),
    
    mainPanel(
      h3("Prediction result"),
      uiOutput("prediction"),
      
      # Info panel 
      wellPanel(
        style = "background-color: #f9f9f9; border: 1px solid #ddd; padding: 10px;",
        h4("About this tool"),
        p(HTML("This app predicts the presence of clonal monocytosis (CMUS/CCMUS) bearing somatic driver mutations in <em>SRSF2</em>, based on routine blood counts.")),
        h4("How was it developed?"),
        p(HTML("MoSAIC was developed by training a machine learning binary classifier to predict the presence or absence of <em>SRSF2</em>-CMUS, using complete blood count
               indices and somatic mutation variant calls from 431,531 UK Biobank participants.")),
        h4("How does it work?"),
        p(HTML("The underlying model is a very simple type of ensemble machine learning model called a Random Forest. Broadly speaking, MoSAIC identifies individuals with
               a low platelet count relative to their monocyte count, and also uses additional indices (especially eosinophil count) to refine its predictions further.")),
        h4("When should I use it?"),
        p(HTML("MoSAIC was trained on individuals with monocytosis (monocytes &ge;0.5 &times; 10<sup>9</sup>/L and &ge;10% of white blood cells), 
               so it should only be used to make predictions in this context.")),
        h4("What type of prediction should I choose?"),
        p(HTML("If you are making predictions on an unselected population (the context in which MoSAIC was trained), class predictions are appropriate. Here, we have
               chosen a high threshold for predicting the presence of <em>SRSF2</em>-CMUS, balancing sensitivity with positive predictive value, since <em>SRSF2</em>-CMUS
               is rare in the general population. 
               If you want to choose your own prediction threshold, or are applying MoSAIC to a curated population where the prevalence may be higher than in an 
               unselected population, we recommend choosing to return a probability, rather than a class prediction.")),
        h4("How can I make predictions on lots of CBC values?"),
        p(HTML("If you want to use MoSAIC on a spreadsheet or data frame of values, we recommend downloading the model directly (<a href='https://github.com/billydunn/mosaic' target='_blank'>available here</a>) 
               and following the instructions for how to run the model in R.")),
        h4("Important disclaimer"),
        p(HTML("MoSAIC has not been clinically validated. We make it available as a research tool - it should never be used to guide clinical decision making.")),
        h4("Contact the author"),
        p("If you have any questions or want to collaborate, feel free to e-mail me (Dr William Dunn) at ",
          tags$a("wd289@cam.ac.uk", 
                 href = "mailto:wd289@cam.ac.uk?subject=MoSAIC%20Question"),
          "."),
        h5("Citations"),
        tags$ul(
          tags$li(HTML("Dunn WG et al. (2026), The prevalence and clinical significance of clonal monocytosis, <em>In revision</em>")),
          tags$li(HTML("Dunn WG et al. (2025), CHIC: A machine learning framework for inferring the presence of high-risk clonal 
                       hematopoiesis using complete blood count data from 431,531 UK Biobank participants, <em>Hemasphere</em>"))
        )
      )
    )
  )
)

server <- function(input, output, session) {
  
  # Collect user input into a data frame
  # Collect user input into a data frame
  # Collect user input into a data frame
user_data <- reactive({
  req(input$BAS, input$EO, input$HGB, input$LY,
      input$MO, input$NE, input$PLT, input$WBC)
  
  data.frame(
    BAS = input$BAS,
    EO  = input$EO,
    HGB = input$HGB,
    LY  = input$LY,
    MO  = input$MO,
    NE  = input$NE,
    PLT = input$PLT,
    WBC = input$WBC
  )
})

# Prediction reactive: updates on button click OR output type change
prediction_result <- eventReactive(list(input$predict, input$output_type), {
  req(user_data())
  
  # Always calculate probabilities first
  probs <- predict(rf_model, newdata = user_data(), type = "prob")
  prob_positive <- as.numeric(probs[, 2])  # assumes positive class is second column
  
  if (input$output_type == "Class") {
    # Apply threshold: if probability >= 0.82, call it "clone"; else "no_mutation"
    if (prob_positive >= 0.82) {
      "clone"
    } else {
      "no_mutation"
    }
    
  } else if (input$output_type == "Probability") {
    prob_positive
  }
})

# Render prediction nicely
output$prediction <- renderUI({
  req(prediction_result())
  
  if (input$output_type == "Class") {
    pred <- prediction_result()
    
    # Map classes to human-readable text with SRSF2 italic
    if (pred == "no_mutation") {
      HTML("Monocytosis without <span style='font-style:italic;'>SRSF2</span>")
    } else if (pred == "clone") {
      HTML("<span style='font-style:italic;'>SRSF2</span>-CMUS")
    } else {
      pred
    }
    
  } else if (input$output_type == "Probability") {
    prob <- prediction_result()
    
    HTML(
      paste0(
        "Probability of <span style='font-style:italic;'>SRSF2</span>-CMUS: ",
        round(prob, 3)
      )
    )
  }
})

  
}

shinyApp(ui = ui, server = server)

