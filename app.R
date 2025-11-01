library(shiny)
library(rebird)
library(dplyr)
library(httr)
library(jsonlite)
library(shinyjs)


get_macaulay_image_api <- function(species_code, random = TRUE) {
  # Macaulay has an undocumented JSON endpoint
  # Get multiple images if random is TRUE
  count <- ifelse(random, 10, 1)
  
  api_url <- paste0(
    "https://search.macaulaylibrary.org/api/v1/search?",
    "taxonCode=", species_code,
    "&mediaType=photo",
    "&sort=rating_rank_desc",
    "&count=", count
  )
  
  response <- GET(api_url)
  
  if (status_code(response) != 200) {
    return(NA)
  }
  
  data <- content(response, "parsed")
  
  if (length(data$results$content) > 0) {
    # Randomly select one image if random is TRUE
    if (random && length(data$results$content) > 1) {
      selected_idx <- sample(1:length(data$results$content), 1)
    } else {
      selected_idx <- 1
    }
    
    asset_id <- data$results$content[[selected_idx]]$assetId
    
    # Construct image URL
    img_url <- paste0("https://cdn.download.ams.birds.cornell.edu/api/v1/asset/", 
                      asset_id, "/1200")
    
    return(img_url)
  }
  
  return(NA)
}

get_taxonomy_data <- function() {
  taxonomy <- rebird:::tax
  taxonomy_select <- taxonomy %>% 
    select(speciesCode, order, familyCode, familyComName, familySciName)
  return(taxonomy_select)
}

historical_birds <- function(location_input, date_input) {
  taxonomy_data <- get_taxonomy_data() %>%
    select(speciesCode, order, familyComName)
  
  bird_list <- rebird::ebirdhistorical(loc = location_input, date = date_input) %>%
    select(speciesCode, comName)
  
  bird_taxonomy <- bird_list %>%
    left_join(taxonomy_data, by = "speciesCode")
  
  return(bird_taxonomy)
}

recent_birds <- function(location_input, days_back = 14) {
  taxonomy_data <- get_taxonomy_data() %>%
    select(speciesCode, order, familyComName)
  
  bird_list <- ebirdregion(loc = location_input, back = days_back) %>%
    select(speciesCode, comName)
  
  bird_taxonomy <- bird_list %>%
    left_join(taxonomy_data, by = "speciesCode")
  
  return(bird_taxonomy)
}

# UI
ui <- fluidPage(
  useShinyjs(),
  
  tags$head(
    tags$style(HTML("
      .flashcard-container {
        perspective: 1000px;
        margin: 30px auto;
        width: 600px;
        height: 500px;
      }
      
      .quiz-image-container {
        margin: 20px auto;
        width: 100%;
        max-width: 500px;
        height: 300px;
        background: white;
        border: 2px solid #ddd;
        border-radius: 10px;
        padding: 10px;
        box-sizing: border-box;
        display: flex;
        align-items: center;
        justify-content: center;
        overflow: hidden;
      }
      
      .flashcard {
        position: relative;
        width: 100%;
        height: 100%;
        transition: transform 0.6s;
        transform-style: preserve-3d;
        cursor: pointer;
        box-shadow: 0 4px 8px rgba(0,0,0,0.2);
      }
      
      .flashcard.flipped {
        transform: rotateY(180deg);
      }
      
      .flashcard-face {
        position: absolute;
        width: 100%;
        height: 100%;
        backface-visibility: hidden;
        border-radius: 10px;
        display: flex;
        align-items: center;
        justify-content: center;
        background: white;
        border: 2px solid #ddd;
        overflow: hidden;
        padding: 15px;
        box-sizing: border-box;
      }
      
      .flashcard-front {
        background: #f8f9fa;
      }
      
      .flashcard-back {
        background: #e9ecef;
        transform: rotateY(180deg);
      }
      
      .bird-image {
        max-width: 100%;
        max-height: 100%;
        width: auto;
        height: auto;
        object-fit: contain;
        border-radius: 8px;
        display: block;
      }
      
      .bird-info {
        text-align: center;
        padding: 20px;
      }
      
      .bird-name {
        font-size: 28px;
        font-weight: bold;
        margin-bottom: 10px;
        color: #2c3e50;
      }
      
      .bird-family {
        font-size: 18px;
        color: #7f8c8d;
        margin-bottom: 5px;
      }
      
      .bird-order {
        font-size: 16px;
        color: #95a5a6;
      }
      
      .nav-buttons {
        text-align: center;
        margin-top: 20px;
      }
      
      .counter {
        text-align: center;
        font-size: 18px;
        margin: 10px 0;
        color: #34495e;
      }
      
      .loading-message {
        text-align: center;
        font-size: 18px;
        color: #3498db;
        margin: 50px;
      }
      
      .quiz-option {
        width: 100%;
        margin: 5px 0;
        padding: 12px;
        font-size: 16px;
        text-align: left;
        background: white;
        border: 2px solid #ddd;
        border-radius: 8px;
        cursor: pointer;
        transition: all 0.3s;
      }
      
      .quiz-option:hover {
        background: #f8f9fa;
        border-color: #3498db;
      }
      
      .quiz-option.correct {
        background: #d4edda;
        border-color: #28a745;
        color: #155724;
      }
      
      .quiz-option.incorrect {
        background: #f8d7da;
        border-color: #dc3545;
        color: #721c24;
      }
      
      .quiz-option.disabled {
        cursor: not-allowed;
        opacity: 0.7;
      }
      
      .feedback-message {
        padding: 10px;
        margin: 10px 0;
        border-radius: 8px;
        font-size: 16px;
        font-weight: bold;
        text-align: center;
      }
      
      .feedback-correct {
        background: #d4edda;
        color: #155724;
        border: 2px solid #28a745;
      }
      
      .feedback-incorrect {
        background: #f8d7da;
        color: #721c24;
        border: 2px solid #dc3545;
      }
      
      /* Responsive adjustments for mobile */
      @media (max-width: 768px) {
        .quiz-image-container {
          height: 250px;
          max-width: 100%;
        }
        
        .flashcard-container {
          width: 100%;
          max-width: 95%;
        }
        
        .counter {
          font-size: 14px;
        }
        
        h4 {
          font-size: 18px;
        }
      }
    ")),
    
    tags$script(HTML("
      // Force mobile Safari to recognize Shiny reactive updates
      $(document).on('shiny:value', function(event) {
        // Handle quiz updates
        if (event.name === 'quiz_image' || event.name === 'quiz_trigger_text') {
          setTimeout(function() {
            var container = document.querySelector('.quiz-image-container');
            if (container) {
              container.style.display = 'none';
              container.offsetHeight; // Force reflow
              container.style.display = 'flex';
            }
          }, 10);
        }
        
        // Handle flashcard updates
        if (event.name === 'card_front' || event.name === 'card_back' || event.name === 'card_trigger_text') {
          setTimeout(function() {
            var flashcard = document.getElementById('flashcard');
            if (flashcard) {
              flashcard.style.display = 'none';
              flashcard.offsetHeight; // Force reflow
              flashcard.style.display = 'block';
            }
          }, 10);
        }
      });
    "))
  ),
  
  titlePanel("🐦 Bird Flashcards"),
  
  sidebarLayout(
    sidebarPanel(
      width = 3,
      
      radioButtons(
        "data_type",
        "Choose Data Type:",
        choices = c("Recent Birds" = "recent", "Historical Birds" = "historical"),
        selected = "recent"
      ),
      
      textInput("location", "Location Code:", value = "US-CA"),
      helpText("Examples: US (country), US-CA (state), L485043 (hotspot)"),
      helpText(
        tags$a(href = "https://ebird.org/explore", target = "_blank", 
               "🔍 Find location codes on eBird"),
        style = "margin-top: -10px;"
      ),
      
      conditionalPanel(
        condition = "input.data_type == 'recent'",
        sliderInput("days_back", "Days Back:", min = 1, max = 30, value = 14)
      ),
      
      conditionalPanel(
        condition = "input.data_type == 'historical'",
        dateInput("historical_date", "Date:", value = Sys.Date() - 7)
      ),
      
      actionButton("generate_cards", "Generate Flashcards", class = "btn-primary"),
      
      hr(),
      
      conditionalPanel(
        condition = "output.cards_generated",
        
        selectInput("filter_type", "Filter By:",
                    choices = c("All Birds" = "all", "Order" = "order", "Family" = "family"),
                    selected = "all"),
        
        conditionalPanel(
          condition = "input.filter_type == 'order'",
          uiOutput("order_selector")
        ),
        
        conditionalPanel(
          condition = "input.filter_type == 'family'",
          uiOutput("family_selector")
        ),
        
        actionButton("apply_filter", "Apply Filter", class = "btn-info")
      )
    ),
    
    mainPanel(
      width = 9,
      
      conditionalPanel(
        condition = "!output.cards_generated",
        div(class = "loading-message",
            h4("Welcome! Configure your settings and click 'Generate Flashcards' to begin."))
      ),
      
      conditionalPanel(
        condition = "output.cards_generated",
        
        tabsetPanel(
          id = "main_tabs",
          
          # Flashcards Tab
          tabPanel(
            "📚 Flashcards",
            br(),
            
            div(class = "counter",
                textOutput("card_counter")
            ),
            
            div(class = "flashcard-container",
                # Hidden div that forces DOM update on mobile Safari
                div(id = "card_trigger", style = "display: none;", 
                    textOutput("card_trigger_text")),
                div(id = "flashcard", class = "flashcard",
                    div(class = "flashcard-face flashcard-front",
                        uiOutput("card_front")
                    ),
                    div(class = "flashcard-face flashcard-back",
                        uiOutput("card_back")
                    )
                )
            ),
            
            div(class = "nav-buttons",
                actionButton("prev_card", "← Previous", class = "btn-secondary"),
                actionButton("flip_card", "Flip Card", class = "btn-success"),
                actionButton("next_card", "Next →", class = "btn-secondary")
            ),
            
            br(),
            div(style = "text-align: center;",
                checkboxInput("auto_advance", "Auto-advance after flip", value = FALSE)
            )
          ),
          
          # Quiz Tab
          tabPanel(
            "🎯 Quiz",
            br(),
            
            conditionalPanel(
              condition = "!output.quiz_started",
              div(style = "text-align: center; padding: 50px;",
                  h3("Bird Identification Quiz"),
                  p("Test your knowledge by identifying birds from their photos!"),
                  br(),
                  sliderInput("num_questions", "Number of Questions:", 
                              min = 5, max = 50, value = 10, step = 5,
                              width = "300px"),
                  br(),
                  actionButton("start_quiz", "Start Quiz", class = "btn-primary btn-lg")
              )
            ),
            
            conditionalPanel(
              condition = "output.quiz_started && !output.quiz_finished",
              
              div(style = "max-width: 800px; margin: 0 auto; padding: 10px;",
                  
                  # Progress and score in one row
                  fluidRow(
                    column(6, 
                           div(class = "counter", style = "text-align: left;",
                               textOutput("quiz_progress"))
                    ),
                    column(6,
                           div(class = "counter", style = "color: #27ae60; font-weight: bold; text-align: right;",
                               textOutput("quiz_score"))
                    )
                  ),
                  
                  # Compact image container
                  div(class = "quiz-image-container",
                      # Hidden div that forces DOM update on mobile Safari
                      div(id = "quiz_trigger", style = "display: none;", 
                          textOutput("quiz_trigger_text")),
                      uiOutput("quiz_image")
                  ),
                  
                  # Question and options - all compact
                  div(style = "margin-top: 15px;",
                      h4(style = "margin-bottom: 10px; text-align: center;", "What bird is this?"),
                      uiOutput("quiz_options"),
                      
                      conditionalPanel(
                        condition = "!output.quiz_answered",
                        div(style = "text-align: center; margin-top: 8px;",
                            actionButton("skip_question", "Skip (poor image)", 
                                         class = "btn-warning btn-sm")
                        )
                      ),
                      
                      div(style = "margin-top: 10px;",
                          uiOutput("quiz_feedback")
                      )
                  )
              )
            ),
            
            conditionalPanel(
              condition = "output.quiz_finished",
              div(style = "text-align: center; padding: 50px;",
                  h2("Quiz Complete! 🎉"),
                  br(),
                  h3(textOutput("final_score")),
                  br(),
                  h4(textOutput("score_percentage")),
                  br(),
                  actionButton("restart_quiz", "Take Another Quiz", class = "btn-primary"),
                  actionButton("back_to_setup", "Change Settings", class = "btn-secondary")
              )
            )
          )
        )
      )
    )
  )
)

# Server
server <- function(input, output, session) {
  
  # Reactive values
  rv <- reactiveValues(
    birds = NULL,
    filtered_birds = NULL,
    current_card = 1,
    cards_generated = FALSE,
    card_images = list(),
    # Quiz values
    quiz_started = FALSE,
    quiz_finished = FALSE,
    quiz_questions = NULL,
    current_question = 1,
    quiz_score = 0,
    quiz_skipped = 0,
    answered = FALSE,
    selected_answer = NULL,
    quiz_images = list(),
    quiz_image_trigger = 0  # Add trigger to force image refresh
  )
  
  # Generate flashcards
  observeEvent(input$generate_cards, {
    
    withProgress(message = 'Loading bird data...', value = 0, {
      
      tryCatch({
        if (input$data_type == "recent") {
          rv$birds <- recent_birds(input$location, input$days_back)
        } else {
          rv$birds <- historical_birds(input$location, as.character(input$historical_date))
        }
        
        if (nrow(rv$birds) == 0) {
          showNotification("No birds found for this location/date.", type = "warning")
          return()
        }
        
        rv$filtered_birds <- rv$birds
        rv$current_card <- 1
        rv$cards_generated <- TRUE
        rv$card_images <- list()
        
        # Pre-load first image
        incProgress(0.5, detail = "Loading first bird image...")
        if (nrow(rv$filtered_birds) > 0) {
          img_url <- get_macaulay_image_api(rv$filtered_birds$speciesCode[1], random = FALSE)
          rv$card_images[[rv$filtered_birds$speciesCode[1]]] <- img_url
        }
        
        incProgress(1, detail = "Done!")
        showNotification(paste("Loaded", nrow(rv$birds), "birds!"), type = "message")
        
      }, error = function(e) {
        showNotification(paste("Error:", e$message), type = "error")
      })
    })
  })
  
  # Apply filters
  observeEvent(input$apply_filter, {
    req(rv$birds)
    
    if (input$filter_type == "all") {
      rv$filtered_birds <- rv$birds
    } else if (input$filter_type == "order") {
      req(input$order_filter)
      rv$filtered_birds <- rv$birds %>% filter(order == input$order_filter)
    } else if (input$filter_type == "family") {
      req(input$family_filter)
      rv$filtered_birds <- rv$birds %>% filter(familyComName == input$family_filter)
    }
    
    rv$current_card <- 1
    rv$card_images <- list()
    
    if (nrow(rv$filtered_birds) == 0) {
      showNotification("No birds match this filter.", type = "warning")
    } else {
      showNotification(paste("Showing", nrow(rv$filtered_birds), "birds"), type = "message")
    }
  })
  
  # Dynamic UI for order selector
  output$order_selector <- renderUI({
    req(rv$birds)
    orders <- unique(rv$birds$order)
    orders <- orders[!is.na(orders)]
    selectInput("order_filter", "Select Order:", choices = sort(orders))
  })
  
  # Dynamic UI for family selector
  output$family_selector <- renderUI({
    req(rv$birds)
    families <- unique(rv$birds$familyComName)
    families <- families[!is.na(families)]
    selectInput("family_filter", "Select Family:", choices = sort(families))
  })
  
  # Card counter
  output$card_counter <- renderText({
    req(rv$filtered_birds)
    paste("Card", rv$current_card, "of", nrow(rv$filtered_birds))
  })
  
  # Get current bird image
  get_current_image <- reactive({
    req(rv$filtered_birds)
    req(rv$current_card <= nrow(rv$filtered_birds))
    
    species_code <- rv$filtered_birds$speciesCode[rv$current_card]
    
    # Check if image is already cached
    if (!is.null(rv$card_images[[species_code]])) {
      return(rv$card_images[[species_code]])
    }
    
    # Otherwise fetch it (use consistent top-rated image for flashcards)
    img_url <- get_macaulay_image_api(species_code, random = FALSE)
    rv$card_images[[species_code]] <- img_url
    return(img_url)
  })
  
  # Card front (image)
  output$card_front <- renderUI({
    req(rv$filtered_birds)
    req(rv$current_card <= nrow(rv$filtered_birds))
    
    img_url <- get_current_image()
    
    if (is.na(img_url)) {
      div(style = "padding: 20px; text-align: center;",
          h3("No image available"),
          p("Click 'Flip Card' to see bird info")
      )
    } else {
      tags$img(
        key = paste0("card_", rv$current_card),
        src = img_url, 
        class = "bird-image", 
        alt = "Bird image"
      )
    }
  })
  outputOptions(output, "card_front", suspendWhenHidden = FALSE, priority = 1000)
  
  # Card back (info)
  output$card_back <- renderUI({
    req(rv$filtered_birds)
    req(rv$current_card <= nrow(rv$filtered_birds))
    
    bird <- rv$filtered_birds[rv$current_card, ]
    
    div(class = "bird-info",
        div(class = "bird-name", bird$comName),
        div(class = "bird-family", paste("Family:", bird$familyComName)),
        div(class = "bird-order", paste("Order:", bird$order))
    )
  })
  outputOptions(output, "card_back", suspendWhenHidden = FALSE, priority = 1000)
  
  # Hidden output that forces DOM update on mobile for flashcards
  output$card_trigger_text <- renderText({
    rv$current_card
  })
  
  # Flip card
  observeEvent(input$flip_card, {
    runjs("$('#flashcard').toggleClass('flipped');")
    
    if (input$auto_advance) {
      # Wait a moment then advance
      delay(1500, {
        if (rv$current_card < nrow(rv$filtered_birds)) {
          rv$current_card <- rv$current_card + 1
          runjs("$('#flashcard').removeClass('flipped');")
        }
      })
    }
  })
  
  # Previous card
  observeEvent(input$prev_card, {
    if (rv$current_card > 1) {
      rv$current_card <- rv$current_card - 1
      runjs("$('#flashcard').removeClass('flipped');")
      
      # Force Safari to recognize the update
      shinyjs::runjs("
        setTimeout(function() {
          var flashcard = document.getElementById('flashcard');
          if (flashcard) {
            flashcard.style.opacity = '0.99';
            setTimeout(function() { flashcard.style.opacity = '1'; }, 10);
          }
        }, 50);
      ")
    }
  })
  
  # Next card
  observeEvent(input$next_card, {
    req(rv$filtered_birds)
    if (rv$current_card < nrow(rv$filtered_birds)) {
      rv$current_card <- rv$current_card + 1
      runjs("$('#flashcard').removeClass('flipped');")
      
      # Force Safari to recognize the update
      shinyjs::runjs("
        setTimeout(function() {
          var flashcard = document.getElementById('flashcard');
          if (flashcard) {
            flashcard.style.opacity = '0.99';
            setTimeout(function() { flashcard.style.opacity = '1'; }, 10);
          }
        }, 50);
      ")
    }
  })
  
  # Output for conditional panels
  output$cards_generated <- reactive({
    rv$cards_generated
  })
  outputOptions(output, "cards_generated", suspendWhenHidden = FALSE)
  
  # Quiz outputs for conditional panels
  output$quiz_started <- reactive({
    rv$quiz_started
  })
  outputOptions(output, "quiz_started", suspendWhenHidden = FALSE)
  
  output$quiz_finished <- reactive({
    rv$quiz_finished
  })
  outputOptions(output, "quiz_finished", suspendWhenHidden = FALSE)
  
  output$quiz_answered <- reactive({
    rv$answered
  })
  outputOptions(output, "quiz_answered", suspendWhenHidden = FALSE)
  
  # Start quiz
  observeEvent(input$start_quiz, {
    req(rv$filtered_birds)
    
    if (nrow(rv$filtered_birds) < 4) {
      showNotification("Need at least 4 birds to create a quiz!", type = "warning")
      return()
    }
    
    num_q <- min(input$num_questions, nrow(rv$filtered_birds))
    
    withProgress(message = 'Generating quiz...', value = 0, {
      
      # Randomly select birds for quiz
      quiz_birds <- rv$filtered_birds[sample(1:nrow(rv$filtered_birds), num_q), ]
      
      # Generate questions with multiple choice options
      quiz_questions <- list()
      
      for (i in 1:num_q) {
        incProgress(1/num_q, detail = paste("Question", i, "of", num_q))
        
        correct_bird <- quiz_birds[i, ]
        
        # Get 3 incorrect options from the same filtered group
        other_birds <- rv$filtered_birds %>%
          filter(speciesCode != correct_bird$speciesCode)
        
        if (nrow(other_birds) >= 3) {
          wrong_options <- other_birds[sample(1:nrow(other_birds), 3), ]
        } else {
          # If not enough birds in filtered group, pad with any birds
          wrong_options <- other_birds
        }
        
        # Combine and shuffle options
        all_options <- rbind(correct_bird, wrong_options)
        all_options <- all_options[sample(1:nrow(all_options)), ]
        
        # Get random image for this bird
        img_url <- get_macaulay_image_api(correct_bird$speciesCode, random = TRUE)
        
        quiz_questions[[i]] <- list(
          correct_answer = correct_bird$comName,
          correct_code = correct_bird$speciesCode,
          options = all_options$comName,
          image_url = img_url
        )
      }
      
      rv$quiz_questions <- quiz_questions
      rv$current_question <- 1
      rv$quiz_score <- 0
      rv$quiz_skipped <- 0
      rv$quiz_started <- TRUE
      rv$quiz_finished <- FALSE
      rv$answered <- FALSE
      rv$selected_answer <- NULL
      rv$quiz_image_trigger <- 1  # Initialize trigger
    })
  })
  
  # Quiz progress
  output$quiz_progress <- renderText({
    req(rv$quiz_questions)
    # Explicit dependency on trigger
    rv$quiz_image_trigger
    paste("Question", rv$current_question, "of", length(rv$quiz_questions))
  })
  
  # Quiz score
  output$quiz_score <- renderText({
    # Explicit dependency on trigger
    rv$quiz_image_trigger
    
    attempted <- rv$current_question - 1 - rv$quiz_skipped
    if (rv$quiz_skipped > 0) {
      paste0("Score: ", rv$quiz_score, "/", attempted, " (", rv$quiz_skipped, " skipped)")
    } else {
      paste("Score:", rv$quiz_score, "/", attempted)
    }
  })
  
  # Quiz image
  output$quiz_image <- renderUI({
    req(rv$quiz_questions)
    req(rv$current_question <= length(rv$quiz_questions))
    
    # Force dependency on trigger
    trigger_val <- rv$quiz_image_trigger
    current_q <- rv$current_question
    
    question <- rv$quiz_questions[[current_q]]
    img_url <- question$image_url
    
    if (is.na(img_url)) {
      return(div(
        style = "padding: 20px; text-align: center;",
        h3("No image available for this bird"),
        p("Use your knowledge to identify it!")
      ))
    }
    
    #  unique key forces complete re-render
    # Use both question number and trigger to ensure uniqueness
    unique_key <- paste0("q", current_q, "_t", trigger_val)
    
    tags$img(
      key = unique_key,
      src = img_url, 
      class = "bird-image", 
      alt = "Bird image",
      style = "max-width: 100%; max-height: 100%; width: auto; height: auto; display: block;"
    )
  })
  outputOptions(output, "quiz_image", suspendWhenHidden = FALSE, priority = 1000)
  
  # Hidden output that forces DOM update on mobile
  output$quiz_trigger_text <- renderText({
    paste(rv$current_question, rv$quiz_image_trigger)
  })
  
  
  # Force image refresh when quiz tab is shown (helps mobile)
  
  # Quiz options (multiple choice buttons)
  output$quiz_options <- renderUI({
    req(rv$quiz_questions)
    req(rv$current_question <= length(rv$quiz_questions))
    
    # Explicit dependency on trigger
    rv$quiz_image_trigger
    
    question <- rv$quiz_questions[[rv$current_question]]
    
    lapply(1:length(question$options), function(i) {
      option_name <- question$options[i]
      btn_id <- paste0("quiz_answer_", i)
      
      # Determine button class based on answer state
      btn_class <- "quiz-option"
      if (rv$answered) {
        btn_class <- paste(btn_class, "disabled")
        if (option_name == question$correct_answer) {
          btn_class <- paste(btn_class, "correct")
        } else if (option_name == rv$selected_answer) {
          btn_class <- paste(btn_class, "incorrect")
        }
      }
      
      actionButton(
        btn_id,
        label = option_name,
        class = btn_class,
        style = "width: 100%; margin: 5px 0; padding: 12px; font-size: 16px; text-align: left;"
      )
    })
  })
  outputOptions(output, "quiz_options", suspendWhenHidden = FALSE)
  
  # Handle answer selection
  observeEvent(input$quiz_answer_1, { handle_quiz_answer(1) })
  observeEvent(input$quiz_answer_2, { handle_quiz_answer(2) })
  observeEvent(input$quiz_answer_3, { handle_quiz_answer(3) })
  observeEvent(input$quiz_answer_4, { handle_quiz_answer(4) })
  
  handle_quiz_answer <- function(answer_num) {
    if (rv$answered) return()
    
    req(rv$quiz_questions)
    question <- rv$quiz_questions[[rv$current_question]]
    
    selected <- question$options[answer_num]
    rv$selected_answer <- selected
    rv$answered <- TRUE
    
    if (selected == question$correct_answer) {
      rv$quiz_score <- rv$quiz_score + 1
    }
  }
  
  # Skip question
  observeEvent(input$skip_question, {
    if (rv$answered) return()
    
    rv$answered <- TRUE
    rv$selected_answer <- "SKIPPED"
    rv$quiz_skipped <- rv$quiz_skipped + 1
  })
  
  # Quiz feedback
  output$quiz_feedback <- renderUI({
    if (!rv$answered) return(NULL)
    
    question <- rv$quiz_questions[[rv$current_question]]
    
    # Check if question was skipped
    if (!is.null(rv$selected_answer) && rv$selected_answer == "SKIPPED") {
      tagList(
        div(class = "feedback-message",
            style = "background: #fff3cd; color: #856404; border: 2px solid #ffc107;",
            "⊘ Skipped - The correct answer is: ", question$correct_answer
        ),
        div(style = "text-align: center; margin-top: 10px;",
            if (rv$current_question < length(rv$quiz_questions)) {
              actionButton("next_question", "Next Question →", class = "btn-primary")
            } else {
              actionButton("finish_quiz", "See Results", class = "btn-success")
            }
        )
      )
    } else {
      # Normal answer feedback
      is_correct <- rv$selected_answer == question$correct_answer
      
      feedback_class <- ifelse(is_correct, "feedback-correct", "feedback-incorrect")
      feedback_text <- ifelse(is_correct, "✓ Correct!", "✗ Incorrect")
      
      if (!is_correct) {
        feedback_text <- paste0(feedback_text, " The correct answer is: ", question$correct_answer)
      }
      
      tagList(
        div(class = paste("feedback-message", feedback_class),
            feedback_text
        ),
        div(style = "text-align: center; margin-top: 10px;",
            if (rv$current_question < length(rv$quiz_questions)) {
              actionButton("next_question", "Next Question →", class = "btn-primary")
            } else {
              actionButton("finish_quiz", "See Results", class = "btn-success")
            }
        )
      )
    }
  })
  outputOptions(output, "quiz_feedback", suspendWhenHidden = FALSE)
  
  # Next question
  observeEvent(input$next_question, {
    rv$current_question <- rv$current_question + 1
    rv$answered <- FALSE
    rv$selected_answer <- NULL
    rv$quiz_image_trigger <- rv$quiz_image_trigger + 1
    
    # Force Safari to recognize the update by triggering a small scroll
    shinyjs::runjs("
      setTimeout(function() {
        var container = document.querySelector('.quiz-image-container');
        if (container) {
          // Force Safari to repaint by briefly hiding/showing
          container.style.opacity = '0.99';
          setTimeout(function() { container.style.opacity = '1'; }, 10);
          
          // Scroll container slightly to trigger repaint
          container.scrollTop = container.scrollTop + 0.1;
        }
      }, 50);
    ")
  })
  
  # Finish quiz
  observeEvent(input$finish_quiz, {
    rv$quiz_finished <- TRUE
  })
  
  # Final score
  output$final_score <- renderText({
    total_questions <- length(rv$quiz_questions)
    attempted <- total_questions - rv$quiz_skipped
    
    if (rv$quiz_skipped > 0) {
      paste0("You scored ", rv$quiz_score, " out of ", attempted, 
             " attempted (", rv$quiz_skipped, " skipped)")
    } else {
      paste("You scored", rv$quiz_score, "out of", total_questions)
    }
  })
  
  output$score_percentage <- renderText({
    attempted <- length(rv$quiz_questions) - rv$quiz_skipped
    
    if (attempted > 0) {
      percentage <- round((rv$quiz_score / attempted) * 100, 1)
      emoji <- if (percentage >= 90) "🌟" else if (percentage >= 70) "👍" else "📚"
      paste0(emoji, " ", percentage, "%")
    } else {
      "No questions attempted"
    }
  })
  
  # Restart quiz
  observeEvent(input$restart_quiz, {
    rv$quiz_started <- FALSE
    rv$quiz_finished <- FALSE
    rv$quiz_questions <- NULL
    rv$current_question <- 1
    rv$quiz_score <- 0
    rv$quiz_skipped <- 0
    rv$answered <- FALSE
    rv$selected_answer <- NULL
    rv$quiz_image_trigger <- 0
  })
  
  # Back to setup
  observeEvent(input$back_to_setup, {
    rv$quiz_started <- FALSE
    rv$quiz_finished <- FALSE
    rv$cards_generated <- FALSE
  })
  
  # Click on card to flip
  onclick("flashcard", {
    runjs("$('#flashcard').toggleClass('flipped');")
  })
}

# Run the app
shinyApp(ui = ui, server = server)