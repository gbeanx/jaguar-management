# Create the template structure
r4np::create_project_folder()
#
# This is a Shiny web application. You can run the application by clicking
# the 'Run App' button above.
#
# Find out more about building applications with Shiny here:
#
#    https://shiny.posit.co/
#

library(shiny)
library(wordcloud)
library(RColorBrewer)
library(tm)
library(DBI)
library(RSQLite)
library(qrcode)

# Initialize SQLite database
init_db <- function() {
    conn <- dbConnect(SQLite(), "poll_responses.db")
    
    # Create table if it doesn't exist
    if (!dbExistsTable(conn, "responses")) {
        dbExecute(conn, "
      CREATE TABLE responses (
        id INTEGER PRIMARY KEY AUTOINCREMENT,
        timestamp TEXT,
        response TEXT,
        user_id TEXT
      )
    ")
    }
    
    dbDisconnect(conn)
}

# Initialize database on app start
init_db()

# Get the app URL for QR code
get_submission_url <- function(session) {
    # Get the base URL from session
    base_url <- session$clientData$url_hostname
    port <- session$clientData$url_port
    
    if (port != "") {
        full_url <- paste0("http://", base_url, ":", port, "/?page=submit")
    } else {
        full_url <- paste0("http://", base_url, "/?page=submit")
    }
    
    return(full_url)
}

ui <- function(request) {
    fluidPage(
        tags$head(
            tags$style(HTML("
        .qr-container {
          text-align: center;
          padding: 20px;
          background-color: #f8f9fa;
          border-radius: 10px;
          margin: 20px 0;
        }
        .qr-code {
          display: inline-block;
          padding: 20px;
          background: white;
          border-radius: 10px;
          box-shadow: 0 2px 10px rgba(0,0,0,0.1);
        }
        .stats-box {
          background-color: #e9ecef;
          padding: 15px;
          border-radius: 5px;
          margin: 10px 0;
        }
      "))
        ),
        
        titlePanel("Live Polling Dashboard"),
        
        # Check URL parameter to show submission form or dashboard
        uiOutput("page_content")
    )
}

server <- function(input, output, session) {
    
    # Reactive value to trigger updates - this ensures updates propagate
    rv <- reactiveValues(
        update_counter = 0,
        last_update = Sys.time()
    )
    
    # Determine which page to show
    output$page_content <- renderUI({
        query <- parseQueryString(session$clientData$url_search)
        
        if (!is.null(query$page) && query$page == "submit") {
            # Submission form page
            fluidRow(
                column(12,
                       div(style = "max-width: 600px; margin: 50px auto;",
                           h2("Submit Your Feedback", style = "text-align: center;"),
                           wellPanel(
                               textAreaInput("response_text", 
                                             "Enter your feedback:", 
                                             placeholder = "Type your response here...",
                                             rows = 6,
                                             width = "100%"),
                               actionButton("submit_btn", "Submit Response", 
                                            class = "btn-primary btn-lg btn-block",
                                            style = "margin-top: 10px;"),
                               hr(),
                               div(id = "submit_message", style = "text-align: center; margin-top: 15px;")
                           ),
                           div(style = "text-align: center; margin-top: 20px;",
                               actionLink("back_to_dashboard", "← Back to Dashboard", 
                                          style = "font-size: 16px;")
                           )
                       )
                )
            )
        } else {
            # Dashboard page
            fluidRow(
                column(4,
                       wellPanel(
                           h3("Scan to Submit Feedback"),
                           div(class = "qr-container",
                               plotOutput("qr_code", height = "250px", width = "250px"),
                               h5("Scan with your phone to submit feedback", 
                                  style = "margin-top: 15px; color: #666;")
                           ),
                           hr(),
                           div(class = "stats-box",
                               h4("Poll Statistics"),
                               verbatimTextOutput("stats")
                           ),
                           hr(),
                           actionButton("refresh_btn", "🔄 Refresh Now", 
                                        class = "btn-info btn-block"),
                           p(style = "text-align: center; color: #666; margin-top: 10px; font-size: 12px;",
                             "Auto-refreshes every 10 seconds")
                       )
                ),
                
                column(8,
                       h3("Live Word Cloud"),
                       plotOutput("wordcloud_plot", height = "450px"),
                       hr(),
                       h4("Recent Responses"),
                       tableOutput("recent_responses"),
                       hr(),
                       downloadButton("download_data", "Download All Responses (CSV)", 
                                      class = "btn-success")
                )
            )
        }
    })
    
    # Generate QR Code
    output$qr_code <- renderPlot({
        # Create QR code with submission URL
        submission_url <- get_submission_url(session)
        qr <- qr_code(submission_url)
        plot(qr)
    })
    
    # Function to get all responses from database
    get_responses <- reactive({
        # This dependency ensures the function re-runs when triggered
        rv$update_counter
        
        conn <- dbConnect(SQLite(), "poll_responses.db")
        responses <- tryCatch({
            dbGetQuery(conn, "SELECT * FROM responses ORDER BY timestamp DESC")
        }, error = function(e) {
            data.frame()
        })
        dbDisconnect(conn)
        
        return(responses)
    })
    
    # Submit response to database with proper reactivity
    observeEvent(input$submit_btn, {
        req(input$response_text)
        
        if (nchar(trimws(input$response_text)) > 0) {
            conn <- dbConnect(SQLite(), "poll_responses.db")
            
            # Insert response
            dbExecute(conn, 
                      "INSERT INTO responses (timestamp, response, user_id) VALUES (?, ?, ?)",
                      params = list(
                          as.character(Sys.time()),
                          input$response_text,
                          paste0("user_", format(Sys.time(), "%Y%m%d%H%M%OS3"))
                      ))
            
            dbDisconnect(conn)
            
            # Force update by incrementing counter
            isolate({
                rv$update_counter <- rv$update_counter + 1
                rv$last_update <- Sys.time()
            })
            
            # Clear input
            updateTextAreaInput(session, "response_text", value = "")
            
            # Show success message
            showNotification("✓ Response submitted successfully!", 
                             type = "message", 
                             duration = 3)
            
            # Insert success message into UI
            insertUI(
                selector = "#submit_message",
                where = "beforeEnd",
                ui = div(
                    style = "color: green; font-weight: bold; padding: 10px;",
                    "✓ Thank you! Your response has been recorded."
                )
            )
            
            # Clear success message after 3 seconds
            shinyjs::delay(3000, {
                removeUI(selector = "#submit_message div")
            })
            
        } else {
            showNotification("Please enter a response before submitting.", 
                             type = "warning")
        }
    })
    
    # Back to dashboard link
    observeEvent(input$back_to_dashboard, {
        updateQueryString("?page=dashboard", mode = "replace", session = session)
    })
    
    # Manual refresh button
    observeEvent(input$refresh_btn, {
        isolate({
            rv$update_counter <- rv$update_counter + 1
            rv$last_update <- Sys.time()
        })
        showNotification("🔄 Data refreshed!", type = "message", duration = 2)
    })
    
    # Generate word cloud with proper reactivity
    output$wordcloud_plot <- renderPlot({
        responses <- get_responses()
        
        if (nrow(responses) == 0 || all(is.na(responses$response))) {
            plot.new()
            text(0.5, 0.5, "No responses yet.\nScan QR code to submit feedback!", 
                 cex = 1.5, col = "gray50", font = 2)
            return()
        }
        
        # Combine all responses
        text_data <- paste(responses$response, collapse = " ")
        
        # Create corpus and clean text
        corpus <- Corpus(VectorSource(text_data))
        corpus <- tm_map(corpus, content_transformer(tolower))
        corpus <- tm_map(corpus, removePunctuation)
        corpus <- tm_map(corpus, removeNumbers)
        corpus <- tm_map(corpus, removeWords, stopwords("english"))
        corpus <- tm_map(corpus, stripWhitespace)
        
        # Create term document matrix
        tdm <- TermDocumentMatrix(corpus)
        m <- as.matrix(tdm)
        word_freqs <- sort(rowSums(m), decreasing = TRUE)
        
        if (length(word_freqs) == 0) {
            plot.new()
            text(0.5, 0.5, "No valid words found after processing.", 
                 cex = 1.5, col = "gray50")
            return()
        }
        
        # Generate word cloud
        set.seed(1234)  # For reproducible layout
        wordcloud(words = names(word_freqs), 
                  freq = word_freqs,
                  min.freq = 1,
                  max.words = 100,
                  random.order = FALSE,
                  rot.per = 0.35,
                  colors = brewer.pal(8, "Dark2"),
                  scale = c(4, 0.5))
    })
    
    # Display statistics with proper reactivity
    output$stats <- renderText({
        responses <- get_responses()
        
        total_responses <- nrow(responses)
        
        if (total_responses > 0) {
            text_data <- paste(responses$response, collapse = " ")
            word_count <- length(unlist(strsplit(text_data, "\\s+")))
            avg_words <- round(word_count / total_responses, 1)
            
            paste0(
                "Total Responses: ", total_responses, "\n",
                "Total Words: ", word_count, "\n",
                "Avg Words/Response: ", avg_words, "\n\n",
                "Last Updated:\n", format(rv$last_update, "%H:%M:%S")
            )
        } else {
            "No responses yet.\n\nWaiting for submissions..."
        }
    })
    
    # Display recent responses with proper reactivity
    output$recent_responses <- renderTable({
        responses <- get_responses()
        
        if (nrow(responses) > 0) {
            recent <- head(responses[, c("timestamp", "response")], 10)
            recent$timestamp <- format(as.POSIXct(recent$timestamp), "%Y-%m-%d %H:%M:%S")
            colnames(recent) <- c("Time", "Response")
            recent
        } else {
            data.frame(Message = "No responses yet. Scan QR code to submit!")
        }
    }, striped = TRUE, hover = TRUE, width = "100%")
    
    # Download handler
    output$download_data <- downloadHandler(
        filename = function() {
            paste0("poll_responses_", format(Sys.time(), "%Y%m%d_%H%M%S"), ".csv")
        },
        content = function(file) {
            responses <- get_responses()
            write.csv(responses, file, row.names = FALSE)
        }
    )
    
    # Auto-refresh every 10 seconds
    observe({
        invalidateLater(10000, session)
        isolate({
            rv$update_counter <- rv$update_counter + 1
            rv$last_update <- Sys.time()
        })
    })
}

shinyApp(ui = ui, server = server)