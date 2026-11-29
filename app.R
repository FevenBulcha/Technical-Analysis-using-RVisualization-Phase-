###################################################
# BDA400 Assignment 6
# Technical Analysis Dashboard using R Shiny

###################################################

##############################
# Load Packages
##############################

library(shiny)
library(quantmod)
library(TTR)
library(ggplot2)
library(dplyr)
library(xts)

##############################
# User Interface
##############################

ui <- fluidPage(
  
  titlePanel("Stock Portfolio Dashboard"),
  
  sidebarLayout(
    
    sidebarPanel(
      
      textInput(
        "symbol",
        "Stock Symbol",
        value = "AAPL"
      ),
      
      dateRangeInput(
        "date_range",
        "Select Date Range",
        start = "2023-01-01",
        end   = Sys.Date()
      ),
      
      checkboxGroupInput(
        "technical_indicators",
        "Technical Indicators",
        choices = c(
          "Moving Averages",
          "RSI",
          "MACD"
        ),
        selected = c("Moving Averages")
      )
      
    ),
    
    mainPanel(
      
      plotOutput("stock_chart", height = "600px"),
      
      br(),
      
      tableOutput("signal_table")
      
    )
    
  )
  
)

##############################
# Server
##############################

server <- function(input, output) {
  
  #################################
  # Download Stock Data
  #################################
  
  stock_data <- reactive({
    
    getSymbols(
      input$symbol,
      src = "yahoo",
      from = input$date_range[1],
      to   = input$date_range[2],
      auto.assign = FALSE
    )
    
  })
  
  #################################
  # Prepare Data
  #################################
  
  processed_data <- reactive({
    
    data <- stock_data()
    
    close_price <- Cl(data)
    
    df <- data.frame(
      Date = index(data),
      Close = as.numeric(close_price)
    )
    
    #################################
    # Technical Indicators
    #################################
    
    df$SMA20 <- SMA(close_price, n = 20)
    df$SMA50 <- SMA(close_price, n = 50)
    
    rsi_values <- RSI(close_price, n = 14)
    df$RSI <- as.numeric(rsi_values)
    
    macd_values <- MACD(close_price)
    
    df$MACD <- macd_values[,1]
    df$SignalLine <- macd_values[,2]
    
    #################################
    # Trading Signals
    #################################
    
    df$Signal <- "Hold"
    
    df$Signal[df$SMA20 > df$SMA50] <- "Buy"
    
    df$Signal[df$SMA20 < df$SMA50] <- "Sell"
    
    df
    
  })
  
  #################################
  # Stock Chart
  #################################
  
  output$stock_chart <- renderPlot({
    
    df <- processed_data()
    
    p <- ggplot(df,
                aes(x = Date,
                    y = Close)) +
      
      geom_line(
        color = "black",
        linewidth = 1
      ) +
      
      labs(
        title = paste(
          input$symbol,
          "Stock Price Analysis"
        ),
        x = "Date",
        y = "Closing Price"
      ) +
      
      theme_minimal()
    
    ###############################
    # Moving Averages
    ###############################
    
    if("Moving Averages" %in%
       input$technical_indicators){
      
      p <- p +
        geom_line(
          aes(y = SMA20,
              color = "SMA 20"),
          linewidth = 1
        ) +
        
        geom_line(
          aes(y = SMA50,
              color = "SMA 50"),
          linewidth = 1
        )
      
    }
    
    ###############################
    # Buy Signals
    ###############################
    
    buy_df <- df %>%
      filter(Signal == "Buy")
    
    p <- p +
      geom_point(
        data = buy_df,
        aes(Date, Close),
        color = "green",
        size = 2
      )
    
    ###############################
    # Sell Signals
    ###############################
    
    sell_df <- df %>%
      filter(Signal == "Sell")
    
    p <- p +
      geom_point(
        data = sell_df,
        aes(Date, Close),
        color = "red",
        size = 2
      )
    
    ###############################
    # Signal Labels
    ###############################
    
    label_df <- df %>%
      filter(
        Signal != "Hold"
      )
    
    p <- p +
      geom_text(
        data = label_df,
        aes(
          label = Signal
        ),
        size = 3,
        vjust = -0.8
      )
    
    print(p)
    
  })
  
  #################################
  # Signal Table
  #################################
  
  output$signal_table <- renderTable({
    
    processed_data() %>%
      select(
        Date,
        Close,
        SMA20,
        SMA50,
        Signal
      ) %>%
      tail(15)
    
  })
  
}

##############################
# Run Application
##############################

shinyApp(ui, server)