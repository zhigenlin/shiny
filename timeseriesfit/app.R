library(shiny)
library(tibble)
library(tsibble)
library(dplyr)
library(feasts)
library(lubridate)
library(fable)     # also attaches fabletools
library(ggplot2)
library(urca)      # needed by ARIMA() for its unit root tests

# Recent versions of feasts/fabletools have moved their plots to ggtime
if (requireNamespace("ggtime", quietly = TRUE)) library(ggtime)

default_series <- c(
  0.429795, 0.400906, 0.432159, 0.492543, 0.502369, 0.602652, 0.660119, 0.33622, 0.351348, 0.379808, 0.361801, 0.410534,
  0.48338867, 0.47546342, 0.53476104, 0.56860613, 0.59522329, 0.77125778, 0.7515028, 0.38755434, 0.42728322, 0.41389018, 0.42885882, 0.47012642,
  0.50920969, 0.558443, 0.60151406, 0.6329471, 0.69960539, 0.96308051, 0.81932534, 0.4376698, 0.50612127, 0.47049117, 0.51069626, 0.54051379,
  0.55811892, 0.67285206, 0.68589738, 0.68969198, 0.74130358, 0.81330763, 0.80311257, 0.47525824, 0.5525723, 0.52710782, 0.56124982, 0.58897764,
  0.62313362, 0.74083723, 0.72537176, 0.81580302, 0.81400947, 0.92665305, 0.93727594, 0.52876165, 0.55933994, 0.57787166, 0.61492741, 0.59418877,
  0.70775844, 0.71950195, 0.74432369, 0.80485511, 0.78854235, 0.9710894, 0.84683354, 0.46382252, 0.48527317, 0.5280586, 0.56233647, 0.5885704,
  0.66948036, 0.67799365, 0.76299549, 0.79972374, 0.77052192, 0.99438934, 0.80054443, 0.49055721, 0.52440799, 0.53664948, 0.55209054, 0.60336564,
  0.68124538, 0.67807535, 0.79489265, 0.7846239, 0.8130087, 0.9777323, 0.89308148, 0.51269597, 0.65299589, 0.5739764, 0.63923842, 0.70387188,
  0.77064824, 0.84618588, 0.89272889, 0.89789988, 0.94728069, 1.05070727, 0.96965567, 0.57329151, 0.61850684, 0.61899573, 0.66520922, 0.72652015,
  0.85586494, 0.86598429, 0.82524883, 0.95542102, 0.93859596, 1.01302442, 1.04380535, 0.51064725, 0.67256901, 0.64847006, 0.70411469, 0.69943075,
  0.85192587, 0.9077052, 0.86744447, 1.02429281, 1.10959022, 1.01231323, 1.14586761, 0.57558438, 0.64116459, 0.67986207, 0.7679384, 0.75209591,
  0.91806359, 0.92436753, 1.01319767, 1.02697609, 1.00679597, 1.10277568, 1.07814487, 0.57829619, 0.64333332, 0.66336735, 0.750516, 0.80074564,
  0.91636103, 0.91688682, 1.08465893, 1.15064822, 1.05083821, 1.22323454, 1.13012521, 0.66798867, 0.74901428, 0.73998602, 0.79512863, 0.85680282,
  1.00159317, 0.99486433, 1.134432, 1.181011, 1.216037, 1.257238, 1.17069, 0.597639, 0.65259, 0.670505, 0.695248, 0.842263,
  0.874336, 1.006497, 1.094736, 1.027043, 1.149232, 1.160712, 1.230691, 0.587135, 0.706959, 0.639641, 0.807405, 0.79797,
  0.884312, 1.049648, 0.995709, 1.168253, 1.108038, 1.120053, 1.223319, 0.597753, 0.704398, 0.56176, 0.745258, 0.837934,
  0.954144, 1.07821949, 1.11098161, 1.10997914, 1.1635343, 1.176589, 1.219941, 0.761822, 0.649435, 0.827887, 0.816255, 0.762137
)
default_series[52] <- 3   # deliberate outlier

# ======================================================================
# All of the modelling, in one plain function.
# Testable directly in the console:
#
#   res <- run_analysis(default_series, "month", as.Date("1991-07-01"),
#                       seasonal = TRUE, adjust = TRUE, testperiod = 12,
#                       weights = c(1, 1, 1) / 3)
#   res$scores
#   res$chosen
# ======================================================================
run_analysis <- function(values, freq_name, startdate, seasonal, adjust,
                         testperiod, weights) {
  
  freq <- switch(freq_name, month = 12, quarter = 4, year = 1)
  use_season <- seasonal && freq > 1
  testperiod <- as.integer(round(testperiod))
  n_obs <- length(values)
  
  # Build the index in whole periods so start dates on the 29th-31st never skip/repeat
  steps <- seq_len(n_obs) - 1L
  time_index <- switch(
    freq_name,
    month   = yearmonth(startdate) + steps,
    quarter = yearquarter(startdate) + steps,
    year    = year(startdate) + steps
  )
  series_raw <- tsibble(Time = time_index, Value = values, index = Time)
  
  # Split before outlier adjustment and Box-Cox estimation to prevent train/test leakage
  series.training <- series_raw[seq_len(n_obs - testperiod), ]
  series.test <- series_raw[(n_obs - testperiod + 1):n_obs, ]
  
  # ==============================
  # 1. Outlier adjustment (training set only)
  # ==============================
  if (adjust) {
    n_train <- nrow(series.training)
    stl_period <- if (use_season) freq else 1
    stl_parts <- series.training %>%
      model(stl = STL(Value ~ season(period = stl_period), robust = TRUE)) %>%
      components() %>%
      as_tibble()
    
    r <- stl_parts$remainder
    limits <- quantile(r, c(0.25, 0.75)) + c(-3, 3) * IQR(r)
    is_outlier <- r < limits[1] | r > limits[2]
    is_outlier[n_train] <- FALSE   # can't interpolate the final training point
    
    if (any(is_outlier)) {
      series_miss <- series.training %>%
        mutate(Value = replace(Value, is_outlier, NA_real_))
      interp_model <- if (use_season) {
        series_miss %>% model(ARIMA(Value))
      } else {
        series_miss %>% model(ARIMA(Value ~ PDQ(0, 0, 0)))
      }
      series_fill <- interp_model %>%
        interpolate(series_miss) %>%
        as_tibble()
      # coalesce() keeps the original value if ARIMA cannot fill a leading NA
      series.training <- series.training %>%
        mutate(Value = coalesce(series_fill$Value, Value))
    }
  }
  
  # ==============================
  # 2. Box-Cox lambda (training set only; skip transform if non-positive values exist)
  # ==============================
  lambda.series <- if (all(series.training$Value > 0)) {
    series.training %>%
      features(Value, guerrero) %>%
      pull(lambda_guerrero)
  } else {
    NA_real_
  }
  use_boxcox <- isTRUE(length(lambda.series) == 1 && is.finite(lambda.series))
  
  # ==============================
  # 3. Candidate models
  # ==============================
  if (use_season) {
    if (use_boxcox) {
      series_fit <- series.training %>%
        model(
          arima  = ARIMA(box_cox(Value, lambda.series)),
          stlf   = decomposition_model(
            STL(box_cox(Value, lambda.series) ~ season(window = Inf)),
            ETS(season_adjust ~ season("N"))
          ),
          stlf2  = decomposition_model(
            STL(Value ~ season(window = Inf)),
            ETS(season_adjust ~ season("N"))
          ),
          ets    = ETS(Value),
          snaive = SNAIVE(Value)
        )
    } else {
      series_fit <- series.training %>%
        model(
          arima  = ARIMA(Value),
          stlf2  = decomposition_model(
            STL(Value ~ season(window = Inf)),
            ETS(season_adjust ~ season("N"))
          ),
          ets    = ETS(Value),
          snaive = SNAIVE(Value)
        )
    }
  } else {
    if (use_boxcox) {
      series_fit <- series.training %>%
        model(
          arima = ARIMA(box_cox(Value, lambda.series) ~ PDQ(0, 0, 0)),
          ets   = ETS(Value ~ season("N")),
          naive = NAIVE(Value)
        )
    } else {
      series_fit <- series.training %>%
        model(
          arima = ARIMA(Value ~ PDQ(0, 0, 0)),
          ets   = ETS(Value ~ season("N")),
          naive = NAIVE(Value)
        )
    }
  }
  
  # ==============================
  # 4. Rank models on the unadjusted test set
  # ==============================
  series_fc <- series_fit %>% forecast(series.test)
  
  a1 <- series_fc %>%
    accuracy(series_raw, measures = point_accuracy_measures) %>%
    arrange(RMSE)
  a2 <- series_fc %>%
    accuracy(series_raw, measures = interval_accuracy_measures, level = 95) %>%
    arrange(winkler)
  a3 <- series_fc %>%
    accuracy(series_raw, measures = distribution_accuracy_measures) %>%
    arrange(CRPS)
  
  # Keep only models with finite scores across all three metrics
  models <- a1$.model[is.finite(a1$RMSE)]
  models <- models[
    is.finite(a2$winkler[match(models, a2$.model)]) &
      is.finite(a3$CRPS[match(models, a3$.model)])
  ]
  if (length(models) == 0) stop("None of the models could be fitted.")
  
  score <- weights[1] * match(models, a1$.model) +
    weights[2] * match(models, a2$.model) +
    weights[3] * match(models, a3$.model)
  
  # which.min() returns a single model; ties break toward lowest RMSE
  chosen <- models[which.min(round(score, 8))]
  best <- series_fit %>% select(all_of(chosen))
  
  # ==============================
  # 5. Ljung-Box test (guarded against lag <= dof on short series)
  # ==============================
  lag.series <- if (use_season) 2 * freq else 10
  lag.series <- max(1L, min(lag.series, floor(nrow(series.training) / 5)))
  dof1 <- if (chosen %in% c("arima", "ets")) {
    n_coef <- tryCatch(nrow(coef(best)), error = function(e) 0L)
    if (length(n_coef) == 0 || is.na(n_coef)) 0L else as.integer(n_coef)
  } else {
    0L
  }
  
  lb_pvalue <- if (lag.series > dof1) {
    augment(best) %>%
      features(.innov, ljung_box, lag = lag.series, dof = dof1) %>%
      pull(lb_pvalue)
  } else {
    NA_real_
  }
  
  list(
    chosen = chosen,
    best = best,
    scores = tibble(.model = models, score = score) %>% arrange(score),
    training = series.training,
    lambda = lambda.series,
    used_boxcox = use_boxcox,
    lb_pvalue = lb_pvalue,
    freq = freq,
    testperiod = testperiod
  )
}

# ======================================================================
# UI
# ======================================================================
ui <- fluidPage(
  
  titlePanel("Time Series Model Fitting"),
  
  sidebarLayout(
    
    sidebarPanel(
      fileInput("file1", "CSV file with univariate time series (no header)", multiple = FALSE,
                accept = c("text/csv", "text/comma-separated-values,text/plain", ".csv")),
      selectInput("freq", "Choose a frequency:",
                  c("Monthly" = "month", "Quarterly" = "quarter", "Yearly" = "year"), selected = "month"),
      textInput("startdate", "Enter start date of the series in form dd/mm/yyyy", "01/07/1991"),
      checkboxInput("seasonal", "Seasonality", value = TRUE, width = NULL),
      numericInput("testperiod", "Number of most recent observations to make as test observations", value = 12, min = 1, max = 10000),
      numericInput("plotperiods", "Number of periods in plot", value = 3, min = 1, max = 10000),
      checkboxInput("outliers1", "Adjust for outliers", value = TRUE, width = NULL),
      numericInput("bootstraps", "Bootstrap replications for prediction interval", value = 100, min = 2, max = 10^8),
      numericInput("weight1", "Weight on point accuracy", value = 1/3, min = 0, max = 1),
      numericInput("weight2", "Weight on interval accuracy", value = 1/3, min = 0, max = 1),
      numericInput("weight3", "Weight on distribution accuracy", value = 1/3, min = 0, max = 1)
    ),
    
    mainPanel(
      plotOutput(outputId = "distPlot"),
      plotOutput(outputId = "distPlot2"),
      p("Hyndman and Athanasopoulos (2021) give a warning in their book: [Start quote] As with most prediction interval calculations, ARIMA-based intervals tend to be too narrow. This occurs because only the variation in the errors has been accounted for. There is also variation in the parameter estimates, and in the model order, that has not been included in the calculation. In addition, the calculation assumes that the historical patterns that have been modelled will continue into the forecast period. [End quote]"),
      p("General note: Large Ljung-Box p-value indicates the residuals are similar to white noise"),
      
    )
  )
)

# ======================================================================
# Server
# ======================================================================
server <- function(input, output, session) {
  
  values <- reactive({
    if (is.null(input$file1)) return(default_series)
    df <- tryCatch(
      read.csv(input$file1$datapath, header = FALSE),
      error = function(e) NULL
    )
    validate(need(!is.null(df) && nrow(df) > 0 && ncol(df) > 0,
                  "The uploaded CSV is empty or could not be read."))
    # Support both a single column and a single horizontal row of values
    x <- if (nrow(df) == 1 && ncol(df) > 1) {
      suppressWarnings(as.numeric(unlist(df[1, ], use.names = FALSE)))
    } else {
      df[, 1]
    }
    validate(need(is.numeric(x) && length(x) > 0 && all(is.finite(x)),
                  "The CSV must contain numeric values only, with no header, blanks, or non-finite values."))
    x
  })
  
  # Fitted once and shared by both plots
  analysis <- reactive({
    x <- values()
    startdate <- as.Date(input$startdate, "%d/%m/%Y")
    freq <- switch(input$freq, month = 12, quarter = 4, year = 1)
    testperiod <- as.integer(round(input$testperiod))
    weights <- c(input$weight1, input$weight2, input$weight3)
    
    validate(
      need(!is.na(startdate), "Enter the start date as dd/mm/yyyy."),
      need(isTRUE(length(input$testperiod) == 1 && is.finite(input$testperiod) && testperiod >= 1),
           "Enter at least 1 test observation."),
      need(isTRUE(length(x) - testperiod > max(2 * freq, 10)),
           "Not enough observations are left for training. Use a longer series or fewer test observations."),
      need(length(weights) == 3 && all(is.finite(weights)) && all(weights >= 0) && sum(weights) > 0,
           "Enter non-negative weights (with at least one greater than 0).")
    )
    
    withProgress(message = "Fitting models...", value = 0.5, {
      run_analysis(
        values = x,
        freq_name = input$freq,
        startdate = startdate,
        seasonal = input$seasonal,
        adjust = input$outliers1,
        testperiod = testperiod,
        weights = weights
      )
    })
  })
  
  output$distPlot <- renderPlot({
    bootstraps <- as.integer(round(input$bootstraps))
    plotperiods <- as.integer(round(input$plotperiods))
    validate(
      need(isTRUE(length(input$bootstraps) == 1 && is.finite(input$bootstraps) && bootstraps >= 2),
           "Enter at least 2 bootstrap replications."),
      need(isTRUE(length(input$plotperiods) == 1 && is.finite(input$plotperiods) && plotperiods >= 1),
           "Enter at least 1 period to plot.")
    )
    res <- analysis()
    
    # Bootstrapping an STL model drops its distribution in fabletools, so use analytical intervals
    is_stl <- res$chosen %in% c("stlf", "stlf2")
    fc <- if (is_stl) {
      res$best %>% forecast(h = res$testperiod)
    } else {
      res$best %>% forecast(h = res$testperiod, bootstrap = TRUE, times = bootstraps)
    }
    
    first_row <- max(1, nrow(res$training) - plotperiods * res$freq)
    history <- res$training[first_row:nrow(res$training), ]
    
    y_label <- if (res$used_boxcox && res$chosen %in% c("arima", "stlf")) {
      paste0("Box-Cox adjustment factor is ", round(res$lambda, 2), ".")
    } else {
      ""
    }
    
    lb_label <- if (is.na(res$lb_pvalue)) {
      "Ljung-Box p-value: N/A (too few training observations)"
    } else {
      paste0("Ljung-Box p-value: ", signif(res$lb_pvalue, 3))
    }
    
    fc %>%
      autoplot(history, level = 95) +
      ggtitle(paste0("95% ", if (is_stl) "" else "bootstrapped ",
                     "prediction intervals under ", res$chosen, " model.")) +
      xlab(lb_label) +
      ylab(y_label)
  })
  
  output$distPlot2 <- renderPlot({
    analysis()$best %>% gg_tsresiduals()
  })
}

shinyApp(ui = ui, server = server)