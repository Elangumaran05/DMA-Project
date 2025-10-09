# install.packages(c("shiny", "httr", "jsonlite", "dplyr", "ggplot2", "prophet", "plotly"))
library(shiny)
library(httr)
library(jsonlite)
library(dplyr)
library(ggplot2)
library(prophet)
library(plotly)

# --- UI ---
# ... (UI is unchanged)
ui <- fluidPage(
  tags$head(
    tags$style(HTML("
      body {
        background-color: #0d1b2a; 
        color: #e0e1dd;
        font-family: 'Segoe UI', sans-serif;
      }
      .sidebar {
        background-color: #1b263b;
        padding: 15px;
        border-radius: 10px;
        margin-bottom: 15px; 
      }
      .btn-success {
        background-color: #00aaff;
        border: none;
        width: 100%; 
      }
      .btn-success:hover {
        background-color: #0088cc;
      }
      #downloadData {
        background-color: #ff4d4d; color: white; border: none; font-weight: bold;
        border-radius: 8px; padding: 8px 16px;
      }
      #downloadData:hover {
        background-color: #cc0000;
      }
      h2, h3, h4 {
        color: #00aaff;
      }
      .tab-content {
        background-color: #1b263b;
        padding: 15px;
        border-radius: 10px;
      }
      .value-bar {
        background-color: #1b263b;
        border-left: 5px solid #00aaff;
        padding: 15px;
        margin-bottom: 20px;
        border-radius: 10px;
        text-align: center;
      }
      .value-bar h3 {
        margin-top: 0;
        font-size: 18px;
        color: #e0e1dd;
      }
      .value-bar p {
        font-size: 28px;
        font-weight: bold;
        color: #00aaff;
        margin-bottom: 0;
      }
    "))
  ),
  
  titlePanel("💰 Cryptocurrency Price Forecast Dashboard"),
  
  sidebarLayout(
    sidebarPanel(
      div(class = "sidebar",
          tags$h4("⚙️ Forecast Controls"),
          selectInput("coin", "Select Cryptocurrency:",
                      choices = c("bitcoin", "ethereum", "dogecoin", "cardano", "litecoin"),
                      selected = "bitcoin"),
          numericInput("days", "History (days):", value = 365, min = 30, max = 2000),
          numericInput("horizon", "Forecast horizon (days):", value = 30, min = 7, max = 180),
          actionButton("go", "🚀 Run Analysis", class = "btn btn-success")
      ),
      div(class = "sidebar",
          tags$h4("🔎 Specific Date Prediction"),
          dateInput("predictionDate", "Select a future date:", value = Sys.Date() + 1),
          h5("Predicted Price (USD):"),
          verbatimTextOutput("specificPredictionText")
      ),
      width = 3
    ),
    
    mainPanel(
      uiOutput("valueBar"),
      
      tabsetPanel(
        tabPanel("📈 Historical Price", plotlyOutput("pricePlot", height = "400px")),
        tabPanel("🔮 Forecast",
                 plotlyOutput("forecastPlot", height = "400px"),
                 br(),
                 downloadButton("downloadData", "⬇️ Download Forecast CSV")
        ),
        tabPanel("📊 Metrics", verbatimTextOutput("metrics"))
      )
    )
  )
)

# --- Server ---
server <- function(input, output, session) {
  
  pricesData   <- reactiveVal(NULL)
  forecastData <- reactiveVal(NULL)
  
  observeEvent(input$go, {
    # ... (Data fetching logic is unchanged)
    withProgress(message = 'Running analysis...', value = 0, {
      incProgress(0.2, detail = "Fetching data...")
      url <- paste0("https://api.coingecko.com/api/v3/coins/", input$coin, "/market_chart")
      resp <- GET(url, query = list(vs_currency = "usd", days = input$days))
      stop_for_status(resp)
      raw_text <- content(resp, as = "text", encoding = "UTF-8")
      js <- fromJSON(raw_text)
      
      prices <- as.data.frame(js$prices)
      colnames(prices) <- c("timestamp", "price")
      prices <- prices %>%
        mutate(date = as.Date(as.POSIXct(timestamp/1000, origin = "1970-01-01", tz = "UTC"))) %>%
        group_by(date) %>%
        summarise(price = mean(price, na.rm = TRUE)) %>%
        arrange(date)
      
      pricesData(prices)
      
      incProgress(0.6, detail = "Building forecast model...")
      df_prophet <- prices %>% select(ds = date, y = price)
      m <- prophet(df_prophet, verbose = FALSE)
      future <- make_future_dataframe(m, periods = input$horizon)
      fc <- predict(m, future)
      
      forecastData(fc)
      incProgress(1, detail = "Done!")
    })
  })
  
  ## <<< MODIFIED: Simplified to be more robust. Removed 'text' and added 'group'. >>>
  output$pricePlot <- renderPlotly({
    req(pricesData())
    prices <- pricesData()
    
    # Create the ggplot object, mapping group=1 to ensure it's a single line
    p <- ggplot(prices, aes(x = date, y = price, group = 1)) +
      geom_line(color = "#00aaff", size = 1) + # No mapping needed here
      labs(title = paste("Historical price of", input$coin, "(USD)"),
           x = "Date", y = "Price (USD)") +
      theme_minimal(base_size = 14) +
      theme(
        plot.background = element_rect(fill = "#1b263b"),
        panel.background = element_rect(fill = "#1b263b"),
        text = element_text(color = "white"),
        axis.text = element_text(color = "white"),
        axis.title = element_text(color = "#00aaff"),
        plot.title = element_text(color = "#00aaff", size = 16, face = "bold")
      )
    
    # Let ggplotly create the default tooltips
    ggplotly(p)
  })
  
  # ... (The rest of the server code is unchanged)
  output$forecastPlot <- renderPlotly({
    req(forecastData(), pricesData())
    fc <- forecastData()
    prices <- pricesData()
    df_prophet <- prices %>% select(ds = date, y = price)
    
    p <- ggplot() +
      geom_line(data = df_prophet, aes(x = ds, y = y), color = "#e0e1dd", size = 0.8) +
      geom_line(data = fc, aes(x = ds, y = yhat, 
                               text = paste("Date:", ds, "<br>Predicted Price: $", round(yhat, 2))), 
                color = "#00aaff", size = 1.2) +
      geom_ribbon(data = fc, aes(x = ds, ymin = yhat_lower, ymax = yhat_upper), 
                  fill = "#00aaff", alpha = 0.18) +
      labs(title = paste("🔮 Forecast for", input$coin),
           x = "Date", y = "Price (USD)") +
      theme_minimal(base_size = 14) +
      theme(
        plot.background = element_rect(fill = "#1b263b"),
        panel.background = element_rect(fill = "#1b263b"),
        text = element_text(color = "white"),
        axis.text = element_text(color = "white"),
        axis.title = element_text(color = "#00aaff"),
        plot.title = element_text(color = "#00aaff", size = 16, face = "bold")
      )
    
    ggplotly(p, tooltip = "text")
  })
  
  output$valueBar <- renderUI({
    req(pricesData())
    prices <- pricesData()
    latest_price_data <- tail(prices, 1) 
    
    latest_date <- format(latest_price_data$date, "%B %d, %Y")
    latest_price <- paste0("$", format(round(latest_price_data$price, 2), nsmall = 2, big.mark = ","))
    
    div(class = "value-bar",
        h3(paste("Latest Price (as of", latest_date, ")")),
        p(latest_price)
    )
  })
  
  observeEvent(forecastData(), {
    req(forecastData())
    fc <- forecastData()
    future_dates <- tail(fc, input$horizon)
    
    updateDateInput(session, "predictionDate",
                    min = min(future_dates$ds),
                    max = max(future_dates$ds),
                    value = min(future_dates$ds))
  })
  
  output$specificPredictionText <- renderText({
    req(forecastData(), input$predictionDate)
    fc <- forecastData()
    
    prediction <- fc %>%
      filter(as.Date(ds) == input$predictionDate)
    
    if (nrow(prediction) > 0) {
      paste0("$", format(round(prediction$yhat, 2), nsmall = 2, big.mark = ","))
    } else {
      "Select a date within the forecast range."
    }
  })
  
  output$metrics <- renderPrint({
    req(pricesData(), forecastData())
    prices <- pricesData()
    if (nrow(prices) <= input$horizon + 50) {
      cat("Not enough data to perform evaluation (need horizon + 50 days of history).\n")
      return()
    }
    
    df_prophet <- prices %>% select(ds = date, y = price)
    train <- head(df_prophet, -input$horizon)
    test  <- tail(df_prophet, input$horizon)
    m_train <- prophet(train, verbose = FALSE)
    fut_train <- make_future_dataframe(m_train, periods = input$horizon)
    pred <- predict(m_train, fut_train)
    preds <- tail(pred$yhat, input$horizon)
    actuals <- test$y
    
    rmse <- sqrt(mean((preds - actuals)^2, na.rm = TRUE))
    mape <- mean(abs((actuals - preds)/actuals), na.rm = TRUE) * 100
    
    cat("📊 Evaluation on last", input$horizon, "days:\n",
        "✅ RMSE =", round(rmse, 2), "\n",
        "✅ MAPE =", round(mape, 2), "%\n")
  })
  
  output$downloadData <- downloadHandler(
    filename = function() {
      paste0(input$coin, "_forecast.csv")
    },
    content = function(file) {
      fc <- forecastData()
      req(fc)
      write.csv(fc, file, row.names = FALSE)
    }
  )
}

# Run app
shinyApp(ui = ui, server = server)