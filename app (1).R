library(shiny)
library(tidyverse)
library(xts)
library(zoo)
library(PerformanceAnalytics)
library(PortfolioAnalytics)
library(ROI)
library(ROI.plugin.quadprog)
library(corrplot)
# UI
ui <- fluidPage(
  
  titlePanel("📈 Portfolio Optimization & Visualization"),
  
  sidebarLayout(
    sidebarPanel(
      fileInput("file", "Upload Portfolio CSV File", accept = ".csv"),
      helpText("Format: Date | Stock1 | Stock2 | ... | Benchmark"),
      actionButton("run", "Run Analysis", class = "btn-primary")
    ),
    
    mainPanel(
      tabsetPanel(
        tabPanel("Cumulative Returns", plotOutput("cumReturns")),
        tabPanel("Correlation Heatmap", plotOutput("corrPlot")),
        tabPanel("Risk–Return", plotOutput("riskReturn")),
        tabPanel("Optimized Weights", plotOutput("weights")),
        tabPanel("Rolling Volatility", plotOutput("rollingVol")),
        tabPanel("Drawdown", plotOutput("drawdown")),
        tabPanel("Portfolio vs Benchmark", plotOutput("relative")),
        tabPanel("Annualized Returns", plotOutput("annualReturns")),
        tabPanel("Before vs After Optimization", plotOutput("beforeAfter")),
        tabPanel("Best vs Worst Drawdown", plotOutput("bestWorstDD")),
        tabPanel("1Y vs 3Y vs 5Y Returns", plotOutput("multiYear"))
      )
    )
  )
)

# SERVER
server <- function(input, output) {
  
  observeEvent(input$run, {
    
    req(input$file)
    # LOAD DATA
    data <- read.csv(input$file$datapath)
    data$Date <- as.Date(data$Date)
    
    returns <- xts(data[,-1], order.by = data$Date)
    
    stocks    <- returns[,1:(ncol(returns)-1)]
    benchmark <- returns[,ncol(returns)]
    
    # -------------------------------
    # EQUAL WEIGHT PORTFOLIO
    # -------------------------------
    eq_weights <- rep(1/ncol(stocks), ncol(stocks))
    portfolio_eq <- Return.portfolio(stocks, weights = eq_weights)
    
    # -------------------------------
    # PORTFOLIO SPEC (FIXED)
    # -------------------------------
    port_spec <- portfolio.spec(colnames(stocks))
    port_spec <- add.constraint(port_spec, type = "full_investment")
    port_spec <- add.constraint(port_spec, type = "long_only")
    port_spec <- add.objective(port_spec, type = "risk", name = "StdDev")
    
    opt_port <- optimize.portfolio(
      R = stocks,
      portfolio = port_spec,
      optimize_method = "ROI"
    )
    
    opt_weights <- extractWeights(opt_port)
    portfolio_opt <- Return.portfolio(stocks, weights = opt_weights)
    
    # -------------------------------
    # OUTPUTS
    # -------------------------------
    
    output$cumReturns <- renderPlot({
      chart.CumReturns(cbind(portfolio_eq, benchmark),
                       legend.loc = "topleft",
                       main = "Portfolio vs Benchmark")
    })
    
    output$corrPlot <- renderPlot({
      corrplot(cor(stocks),
               method = "color",
               type = "upper",
               tl.col = "black",
               addCoef.col = "black")
    })
    
    output$riskReturn <- renderPlot({
      rr <- data.frame(
        Stock = colnames(stocks),
        Return = apply(stocks, 2, Return.annualized),
        Risk = apply(stocks, 2, StdDev.annualized)
      )
      
      ggplot(rr, aes(Risk, Return, label = Stock)) +
        geom_point(size = 3, color = "blue") +
        geom_text(vjust = -0.5) +
        theme_minimal()
    })
    
    output$weights <- renderPlot({
      barplot(opt_weights,
              col = "steelblue",
              main = "Optimized Weights",
              las = 2)
    })
    
    output$rollingVol <- renderPlot({
      chart.RollingPerformance(portfolio_opt,
                               width = 30,
                               FUN = "sd",
                               main = "Rolling Volatility")
    })
    
    output$drawdown <- renderPlot({
      chart.Drawdown(portfolio_opt, main = "Portfolio Drawdown")
    })
    
    output$relative <- renderPlot({
      chart.RelativePerformance(portfolio_opt, benchmark,
                                main = "Portfolio vs Benchmark")
    })
    
    # ANNUALIZED RETURNS
    annual_returns <- apply(stocks, 2, Return.annualized)
    
    output$annualReturns <- renderPlot({
      barplot(sort(annual_returns),
              col = "darkgreen",
              main = "Annualized Returns",
              las = 2)
    })
    
    # BEFORE vs AFTER
    output$beforeAfter <- renderPlot({
      chart.CumReturns(cbind(portfolio_eq, portfolio_opt),
                       legend.loc = "topleft",
                       main = "Before vs After Optimization")
    })
    
    # BEST vs WORST DRAWDOWN
    output$bestWorstDD <- renderPlot({
      best  <- stocks[, which.max(annual_returns)]
      worst <- stocks[, which.min(annual_returns)]
      
      chart.Drawdown(cbind(best, worst),
                     legend.loc = "bottomleft",
                     main = "Best vs Worst Stock Drawdown")
    })
    
    # 1Y vs 3Y vs 5Y COMPARISON
    output$multiYear <- renderPlot({
      
      oneY  <- apply(last(stocks, 252), 2, Return.annualized)
      threeY <- apply(last(stocks, 252*3), 2, Return.annualized)
      fiveY <- apply(last(stocks, 252*5), 2, Return.annualized)
      
      mat <- rbind(`1 Year` = oneY,
                   `3 Year` = threeY,
                   `5 Year` = fiveY)
      
      barplot(mat,
              beside = TRUE,
              col = c("orange", "skyblue", "darkgreen"),
              legend = TRUE,
              main = "Annualized Returns: 1Y vs 3Y vs 5Y",
              las = 2)
    })
    
  })
}

# RUN APP
shinyApp(ui = ui, server = server)

