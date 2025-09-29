# app.R (corrected with red download button)

# install.packages(c("shiny","httr","jsonlite","dplyr","ggplot2","prophet"))
library(shiny)
library(httr)
library(jsonlite)
library(dplyr)
library(ggplot2)
library(prophet)

# --- UI ---
ui <- fluidPage(
  # Custom CSS for blue digital look
  tags$head(
    tags$style(HTML("
      body {
        background-color: #0d1b2a;   /* deep digital blue */
        color: #e0e1dd;             /* soft white text */
        font-family: 'Segoe UI', sans-serif;
      }
      .sidebar {
        background-color: #1b263b;
        padding: 15px;
        border-radius: 10px;
      }
      .btn-success {
        background-color: #00aaff;
        border: none;
      }
      .btn-success:hover {
        background-color: #0088cc;
      }
      /* 🔴 Custom red style for download button */
      #downloadData {
        background-color: #ff4d4d;
        color: white;
        border: none;
        font-weight: bold;
        border-radius: 8px;
        padding: 8px 16px;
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
    "))
  ),
  
  titlePanel("💰 Cryptocurrency Price Forecast Dashboard"),
  
  sidebarLayout(
    sidebarPanel(
      div(class = "sidebar",
          tags$h4("⚙️ Price Calculator "),
          selectInput("coin", "Select Cryptocurrency:",
                      choices = c("bitcoin", "ethereum", "dogecoin", "cardano", "litecoin"),
                      selected = "bitcoin"),
          numericInput("days", "History (days):", value = 365, min = 30, max = 2000),
          numericInput("horizon", "Forecast horizon (days):", value = 30, min = 7, max = 180),
          actionButton("go", "🚀 Run Analysis", class = "btn btn-success")
      ),
      width = 3
    ),
    
    mainPanel(
      tabsetPanel(
        tabPanel("📈 Historical Price", plotOutput("pricePlot", height = "400px")),
        tabPanel("🔮 Forecast",
                 plotOutput("forecastPlot", height = "400px"),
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
  
  # reactive containers for data so multiple outputs can access them
  pricesData  <- reactiveVal(NULL)
  forecastData <- reactiveVal(NULL)
  
  observeEvent(input$go, {
    # Fetch historical price data from CoinGecko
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
    
    # store prices in reactiveVal
    pricesData(prices)
    
    # Prophet forecast
    df_prophet <- prices %>% select(ds = date, y = price)
    m <- prophet(df_prophet, verbose = FALSE)
    future <- make_future_dataframe(m, periods = input$horizon)
    fc <- predict(m, future)
    
    # store forecast
    forecastData(fc)
  })
  
  # Historical price plot
  output$pricePlot <- renderPlot({
    req(pricesData())
    prices <- pricesData()
    ggplot(prices, aes(date, price)) +
      geom_line(color = "#00aaff", size = 1.2) +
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
  })
  
  # Forecast plot
  output$forecastPlot <- renderPlot({
    req(forecastData(), pricesData())
    fc <- forecastData()
    prices <- pricesData()
    df_prophet <- prices %>% select(ds = date, y = price)
    
    ggplot() +
      geom_line(data = fc, aes(x = ds, y = yhat), color = "#00aaff", size = 1.2) +
      geom_ribbon(data = fc, aes(x = ds, ymin = yhat_lower, ymax = yhat_upper), fill = "#00aaff", alpha = 0.18) +
      geom_line(data = df_prophet, aes(x = ds, y = y), color = "#e0e1dd", size = 0.8) +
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
  })
  
  # Metrics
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
  
  # Download handler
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
