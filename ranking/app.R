# Packages needed (run once):
# install.packages(c("shiny", "dplyr", "tsibble", "fable", "fabletools",
#                    "feasts", "ggplot2", "ggtime", "urca"))

library(shiny)
library(dplyr)
library(tsibble)
library(fabletools)
library(fable)
library(feasts)
library(ggplot2)
library(urca)      # needed by ARIMA()
if (requireNamespace("ggtime", quietly = TRUE)) library(ggtime)  # newer home of autoplot()

default_series <- c(
  0.429795, 0.400906, 0.432159, 0.492543, 0.502369, 0.602652, 0.660119, 0.33622, 0.351348, 0.379808,
  0.361801, 0.410534, 0.48338867, 0.47546342, 0.53476104, 0.56860613, 0.59522329, 0.77125778, 0.7515028, 0.38755434,
  0.42728322, 0.41389018, 0.42885882, 0.47012642, 0.50920969, 0.558443, 0.60151406, 0.6329471, 0.69960539, 0.96308051,
  0.81932534, 0.4376698, 0.50612127, 0.47049117, 0.51069626, 0.54051379, 0.55811892, 0.67285206, 0.68589738, 0.68969198,
  0.74130358, 0.81330763, 0.80311257, 0.47525824, 0.5525723, 0.52710782, 0.56124982, 0.58897764, 0.62313362, 0.74083723,
  0.72537176, 0.81580302, 0.81400947, 0.92665305, 0.93727594, 0.52876165, 0.55933994, 0.57787166, 0.61492741, 0.59418877,
  0.70775844, 0.71950195, 0.74432369, 0.80485511, 0.78854235, 0.9710894, 0.84683354, 0.46382252, 0.48527317, 0.5280586,
  0.56233647, 0.5885704, 0.66948036, 0.67799365, 0.76299549, 0.79972374, 0.77052192, 0.99438934, 0.80054443, 0.49055721,
  0.52440799, 0.53664948, 0.55209054, 0.60336564, 0.68124538, 0.67807535, 0.79489265, 0.7846239, 0.8130087, 0.9777323,
  0.89308148, 0.51269597, 0.65299589, 0.5739764, 0.63923842, 0.70387188, 0.77064824, 0.84618588, 0.89272889, 0.89789988,
  0.94728069, 1.05070727, 0.96965567, 0.57329151, 0.61850684, 0.61899573, 0.66520922, 0.72652015, 0.85586494, 0.86598429,
  0.82524883, 0.95542102, 0.93859596, 1.01302442, 1.04380535, 0.51064725, 0.67256901, 0.64847006, 0.70411469, 0.69943075,
  0.85192587, 0.9077052, 0.86744447, 1.02429281, 1.10959022, 1.01231323, 1.14586761, 0.57558438, 0.64116459, 0.67986207,
  0.7679384, 0.75209591, 0.91806359, 0.92436753, 1.01319767, 1.02697609, 1.00679597, 1.10277568, 1.07814487, 0.57829619,
  0.64333332, 0.66336735, 0.750516, 0.80074564, 0.91636103, 0.91688682, 1.08465893, 1.15064822, 1.05083821, 1.22323454,
  1.13012521, 0.66798867, 0.74901428, 0.73998602, 0.79512863, 0.85680282, 1.00159317, 0.99486433, 1.134432, 1.181011,
  1.216037, 1.257238, 1.17069, 0.597639, 0.65259, 0.670505, 0.695248, 0.842263, 0.874336, 1.006497,
  1.094736, 1.027043, 1.149232, 1.160712, 1.230691, 0.587135, 0.706959, 0.639641, 0.807405, 0.79797,
  0.884312, 1.049648, 0.995709, 1.168253, 1.108038, 1.120053, 1.223319, 0.597753, 0.704398, 0.56176,
  0.745258, 0.837934, 0.954144, 1.07821949, 1.11098161, 1.10997914, 1.1635343, 1.176589, 1.219941, 0.761822,
  0.649435, 0.827887, 0.816255, 0.762137
)
default_series[52] <- 3   # deliberate outlier

ui <- fluidPage(
  
  titlePanel("Time series part 2: Choose your model"),
  
  sidebarLayout(
    
    sidebarPanel(
      fileInput("file1", "CSV file with univariate time series (no header)",
                multiple = FALSE,
                accept = c("text/csv", "text/comma-separated-values,text/plain", ".csv")),
      selectInput("freq", "Choose a frequency:",
                  c("Monthly" = "month", "Quarterly" = "quarter", "Yearly" = "year"),
                  selected = "month"),
      textInput("startdate", "Enter start date of the series in form dd/mm/yyyy", "01/07/1991"),
      checkboxInput("seasonal", "Seasonality", value = TRUE),
      numericInput("testperiod", "Number of most recent observations to make as test observations",
                   value = 12, min = 1, max = 10000),
      numericInput("plotperiods", "Number of periods in plot", value = 3, min = 1, max = 10000),
      checkboxInput("outliers1", "Adjust for outliers", value = TRUE)
    ),
    
    mainPanel(
      plotOutput("distPlot"),
      h4("Point accuracy"),
      tableOutput("pointTable"),
      h4("Interval accuracy (95%)"),
      tableOutput("intervalTable"),
      h4("Distribution accuracy"),
      tableOutput("distributionTable"),
      p("Outliers adjusted by default, see outliers app."),
    )
  )
)

server <- function(input, output) {
  
  raw_values <- reactive({
    if (is.null(input$file1)) {
      default_series
    } else {
      read.csv(input$file1$datapath, header = FALSE)[, 1]
    }
  })
  
  # Observations per year for the chosen frequency
  freq <- reactive({
    switch(input$freq, month = 12, quarter = 4, year = 1)
  })
  
  # Everything is fitted once here, then shared by the plot and the tables
  results <- reactive({
    
    values <- raw_values()
    freq <- freq()
    n <- length(values)
    testperiod <- input$testperiod
    startdate <- as.Date(input$startdate, format = "%d/%m/%Y")
    seasonal <- input$seasonal && freq > 1   # yearly data has no seasonality
    
    validate(
      need(is.numeric(values) && !anyNA(values),
           "The first column of the CSV must contain only numbers, with no header or blanks."),
      need(!is.na(startdate), "Enter the start date as dd/mm/yyyy."),
      need(isTRUE(testperiod >= 1), "Enter at least 1 test observation.")
    )
    validate(
      need(n - testperiod > max(2 * freq, 10),
           "The series is too short for this frequency and number of test observations.")
    )
    
    withProgress(message = "Fitting models, this can take a while...", value = 0.2, {
      
      months_per_step <- 12 / freq
      series <- tsibble(
        Time = yearmonth(startdate) + months_per_step * (seq_len(n) - 1),
        Value = as.numeric(values),
        index = Time
      )
      
      # Replace outliers (more than 3 IQRs outside the middle 50% of remainders)
      if (input$outliers1) {
        stl_period <- if (seasonal) freq else 1
        decomp <- series %>%
          model(stl = STL(Value ~ season(period = stl_period), robust = TRUE)) %>%
          components()
        r <- decomp$remainder
        is_outlier <- r < quantile(r, 0.25) - 3 * IQR(r) |
          r > quantile(r, 0.75) + 3 * IQR(r)
        is_outlier[n] <- FALSE   # the final value can't be interpolated
        
        if (any(is_outlier)) {
          series_miss <- series %>%
            mutate(Value = replace(Value, is_outlier, NA_real_))
          series <- series_miss %>%
            model(ARIMA(Value)) %>%
            interpolate(series_miss)
        }
      }
      
      incProgress(0.2)
      
      lambda.series <- series %>%
        features(Value, guerrero) %>%
        pull(lambda_guerrero)
      
      series.training <- series[1:(n - testperiod), ]
      series.test <- series[(n - testperiod + 1):n, ]
      
      STLF <- decomposition_model(
        STL(box_cox(Value, lambda.series) ~ season(window = Inf)),
        ETS(season_adjust ~ season("N"))
      )
      STLF2 <- decomposition_model(
        STL(Value ~ season(window = Inf)),
        ETS(season_adjust ~ season("N"))
      )
      STLF3 <- decomposition_model(
        STL(box_cox(Value, lambda.series) ~ season(window = Inf)),
        ETS(season_adjust ~ season("N")),
        SNAIVE(season_year)
      )
      
      if (seasonal) {
        series_fit <- series.training %>%
          model(
            arima = ARIMA(box_cox(Value, lambda.series)),
            stlf = STLF,
            stlf2 = STLF2,
            stlf3 = STLF3,
            ets = ETS(Value),
            snaive = SNAIVE(Value)
          )
      } else if (freq > 1) {
        series_fit <- series.training %>%
          model(
            arima = ARIMA(box_cox(Value, lambda.series)),
            stlf = STLF,
            stlf2 = STLF2,
            stlf3 = STLF3,
            ets = ETS(Value),
            naive = NAIVE(Value)
          )
      } else {
        # STLF3 needs a season_year component, which yearly data doesn't have
        series_fit <- series.training %>%
          model(
            arima = ARIMA(box_cox(Value, lambda.series)),
            stlf = STLF,
            stlf2 = STLF2,
            ets = ETS(Value),
            naive = NAIVE(Value)
          )
      }
      
      series_fc <- series_fit %>%
        mutate(arimaets = (arima + ets) / 2) %>%
        forecast(new_data = series.test)
    })
    
    list(series = series, fc = series_fc)
  })
  
  output$distPlot <- renderPlot({
    res <- results()
    validate(need(isTRUE(input$plotperiods >= 1), "Enter at least 1 period to plot."))
    
    n <- nrow(res$series)
    first <- max(1, n - input$plotperiods * freq())   # never start before row 1
    
    res$fc %>%
      autoplot(res$series[first:n, ], level = NULL) +
      labs(x = "Time", y = "Value", title = "") +
      guides(colour = guide_legend(title = "Forecast"))
  })
  
  output$pointTable <- renderTable({
    res <- results()
    res$fc %>%
      accuracy(res$series, measures = point_accuracy_measures) %>%
      select(.model, RMSE, MAE, MAPE, MASE) %>%
      arrange(RMSE)
  }, digits = 4)
  
  output$intervalTable <- renderTable({
    res <- results()
    res$fc %>%
      accuracy(res$series, measures = interval_accuracy_measures, level = 95) %>%
      select(-.type) %>%
      arrange(winkler)
  }, digits = 4)
  
  output$distributionTable <- renderTable({
    res <- results()
    res$fc %>%
      accuracy(res$series, measures = distribution_accuracy_measures) %>%
      select(-.type) %>%
      arrange(CRPS)
  }, digits = 4)
}

shinyApp(ui = ui, server = server)