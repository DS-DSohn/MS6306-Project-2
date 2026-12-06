# shiny_app/app.R
library(shiny)
library(dplyr)
library(ggplot2)

# Load artifacts exported from Section 5 of your RMarkdown report
test_data <- readRDS("shiny_app/taxi_test_data.rds")
lm_model  <- readRDS("shiny_app/taxi_lm_model.rds")
kb_lines  <- readLines("project_knowledge_base.txt", warn = FALSE)
kb_chunks <- kb_lines[nzchar(trimws(kb_lines))]

# --- Simple Retrieval-Augmented Generation (RAG) Engine ---
retrieve_context <- function(query, chunks, top_k = 2) {
  q_tokens <- unique(tolower(unlist(strsplit(gsub("[^a-zA-Z0-9 ]", "", query), "\\s+"))))
  q_tokens <- q_tokens[nchar(q_tokens) > 2]
  
  scores <- sapply(chunks, function(chunk) {
    c_tokens <- unique(tolower(unlist(strsplit(gsub("[^a-zA-Z0-9 ]", "", chunk), "\\s+"))))
    if (length(q_tokens) == 0) return(0)
    sum(q_tokens %in% c_tokens) / sqrt(length(c_tokens))})
  
  best_idx <- order(scores, decreasing = TRUE)[seq_len(min(top_k, length(chunks)))]
  list(
    top_chunks = chunks[best_idx],
    top_score  = max(scores))}

generate_rag_answer <- function(query, chunks) {
  res <- retrieve_context(query, chunks, top_k = 2)
  if (res$top_score == 0) {
    return(list(
      answer = "I could not find specific details matching that question in the project knowledge base. Try asking about JFK vs. Midtown tips, model RMSE/MAE, tolls, or fare drivers.",
      sources = "None matched",
      similarity = 0))}
  answer_text <- paste(
    "Based on the DS 6306 NYC Yellow Taxi analysis:\n",
    paste("•", gsub("^-\\s*", "", res$top_chunks), collapse = "\n"))
  list(
    answer = answer_text,
    sources = paste(res$top_chunks, collapse = " | "),
    similarity = round(res$top_score, 3))}

# --- UI ---
ui <- fluidPage(
  titlePanel("NYC Yellow Taxi Tipping Analysis & Prediction Dashboard (DS 6306)"),
  
  sidebarLayout(
    sidebarPanel(
      h4("1. Explore Tipping Data"),
      selectInput("zone_filter", "Pickup Zone:",
                  choices = c("All Zones", "JFK Airport", "Midtown Center"),
                  selected = "All Zones"),
      sliderInput("fare_range", "Fare Amount Range ($):",
                  min = 3, max = 60, value = c(3, 60)),
      hr(),
      h4("2. Predict Tip Amount"),
      selectInput("pred_zone", "Trip Pickup Zone:",
                  choices = c("JFK Airport", "Midtown Center")),
      numericInput("pred_fare", "Fare Amount ($):", value = 20, min = 3, max = 60),
      numericInput("pred_tolls", "Tolls Amount ($):", value = 0, min = 0, max = 30),
      numericInput("pred_duration", "Trip Duration (min):", value = 15, min = 1, max = 180),
      selectInput("pred_time", "Time of Day:",
                  choices = c("Morning Rush", "Midday", "Evening Rush", "Night/Late Night")),
      actionButton("predict_btn", "Predict Tip", class = "btn-primary")),
    
    mainPanel(
      tabsetPanel(
        tabPanel("Visual Insights & Prediction",
                 br(),
                 wellPanel(
                   h4("Predicted Tip Output"),
                   verbatimTextOutput("tip_prediction_out")
                 ),
                 plotOutput("tip_scatter_plot", height = "380px")
        ),
        tabPanel("Ask the Project (RAG Q&A)",
                 br(),
                 p("Ask a question in plain English about our dataset, insights, or regression model:"),
                 textInput("user_query", "Your Question:",
                           value = "How does the model perform and what are the RMSE and MAE?",
                           width = "100%"),
                 actionButton("ask_btn", "Ask Assistant", class = "btn-success"),
                 br(), br(),
                 wellPanel(
                   h4("Grounded Answer"),
                   verbatimTextOutput("rag_answer_out"),
                   tags$small(textOutput("rag_source_out"))))))))

# --- Server ---
server <- function(input, output) {
  
  filtered_data <- reactive({
    df <- test_data %>%
      filter(fare_amount >= input$fare_range[1], fare_amount <= input$fare_range[2])
    if (input$zone_filter != "All Zones") {
      df <- df %>% filter(Pickup_Zone == input$zone_filter)}
    df})
  
  output$tip_scatter_plot <- renderPlot({
    ggplot(filtered_data(), aes(x = fare_amount, y = tip_amount, color = Pickup_Zone)) +
      geom_point(alpha = 0.25) +
      geom_smooth(method = "lm", se = FALSE) +
      labs(
        title = "Fare Amount vs. Tip Amount (Filtered Test Set)",
        x = "Fare Amount ($)",
        y = "Tip Amount ($)",
        color = "Pickup Zone") +
      theme_minimal()})
  
  pred_result <- eventReactive(input$predict_btn, {
    new_trip <- data.frame(
      fare_amount = input$pred_fare,
      Pickup_Zone = factor(input$pred_zone, levels = levels(test_data$Pickup_Zone)),
      tolls_amount = input$pred_tolls,
      extra = 1.0,
      congestion_surcharge = ifelse(input$pred_zone == "Midtown Center", 2.5, 0),
      trip_duration_min = input$pred_duration,
      time_of_day = factor(input$pred_time, levels = levels(test_data$time_of_day)),
      is_weekend = factor("Weekday", levels = levels(test_data$is_weekend)))
    est <- predict(lm_model, newdata = new_trip)
    sprintf("Estimated Tip: $%.2f (%.1f%% of $%.2f fare)",
            est, (est / input$pred_fare) * 100, input$pred_fare)}, 
    ignoreNULL = FALSE)
  
  output$tip_prediction_out <- renderText({ pred_result() })
  
  rag_response <- eventReactive(input$ask_btn, {
    generate_rag_answer(input$user_query, kb_chunks)}, 
    ignoreNULL = FALSE)
  
  output$rag_answer_out <- renderText({ rag_response()$answer })
  output$rag_source_out <- renderText({
    paste("Retrieved Knowledge Base Chunk:", rag_response()$sources)})}

shinyApp(ui = ui, server = server)