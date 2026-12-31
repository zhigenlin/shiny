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

is_valid_count <- function(x, min_val, max_val = .Machine$integer.max) {
  length(x) == 1L && is.numeric(x) && is.finite(x) &&
    x == floor(x) && x >= min_val && x <= max_val
}

with_local_seed <- function(seed, expr) {
  has_seed <- exists(".Random.seed", envir = globalenv(), inherits = FALSE)
  if (has_seed) {
    old_seed <- get(".Random.seed", envir = globalenv(), inherits = FALSE)
  }
  on.exit({
    if (has_seed) {
      assign(".Random.seed", old_seed, envir = globalenv())
    } else if (exists(".Random.seed", envir = globalenv(), inherits = FALSE)) {
      rm(".Random.seed", envir = globalenv())
    }
  }, add = TRUE)
  set.seed(seed)
  force(expr)
}

# ======================================================================
# The modelling, in two plain functions.
# fit_models() is the slow part. choose_model() only applies the weights, so
# changing a weight in the app doesn't refit anything.
#
# Testable directly in the console:
#
#   fits <- fit_models(default_series, "month", as.Date("1991-07-01"),
#                      seasonal = TRUE, adjust = TRUE, testperiod = 12)
#   res <- choose_model(fits, weights = c(1, 1, 1) / 3)
#   res$scores
#   res$chosen
# ======================================================================
fit_models <- function(values, freq_name, startdate, seasonal, adjust,
                       testperiod) {
  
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
  raw_training <- series_raw[seq_len(n_obs - testperiod), ]
  series.training <- raw_training
  series.test <- series_raw[(n_obs - testperiod + 1):n_obs, ]
  # Include the final training observation so the dashed test line connects seamlessly
  test_plot <- series_raw[(n_obs - testperiod):n_obs, ]
  
  # ==============================
  # 1. Outlier adjustment (training set only)
  # ==============================
  outliers_tbl <- tibble(
    Time = series.training$Time[0],
    Original = numeric(),
    Adjusted = numeric()
  )
  outliers_skipped <- FALSE
  
  if (adjust) {
    n_train <- nrow(series.training)
    stl_period <- if (use_season) freq else 1
    stl_parts <- series.training %>%
      model(stl = STL(Value ~ season(period = stl_period), robust = TRUE)) %>%
      components() %>%
      as_tibble()
    
    r <- stl_parts$remainder
    limits <- quantile(r, c(0.25, 0.75), na.rm = TRUE) + c(-3, 3) * IQR(r, na.rm = TRUE)
    is_outlier <- !is.na(r) & (r < limits[1] | r > limits[2])
    # The final training point can be adjusted too. Forecasts start from it, so an
    # outlier there would shift all of them. The catch: a genuine jump at the very
    # end is smoothed away as well. To protect it, add: is_outlier[n_train] <- FALSE
    
    if (any(is_outlier)) {
      series_miss <- series.training %>%
        mutate(Value = replace(Value, is_outlier, NA_real_))
      interp_fill <- tryCatch({
        interp_model <- if (use_season) {
          series_miss %>% model(ARIMA(Value))
        } else {
          series_miss %>% model(ARIMA(Value ~ PDQ(0, 0, 0)))
        }
        interp_model %>% interpolate(series_miss) %>% as_tibble()
      }, error = function(e) NULL)
      
      if (!is.null(interp_fill) && nrow(interp_fill) == n_train) {
        # coalesce() keeps the original value if ARIMA cannot fill a leading NA
        new_vals <- coalesce(interp_fill$Value, series.training$Value)
        replaced <- is_outlier & is.finite(interp_fill$Value)
        if (any(replaced)) {
          outliers_tbl <- tibble(
            Time = series.training$Time[replaced],
            Original = series.training$Value[replaced],
            Adjusted = new_vals[replaced]
          )
          series.training <- series.training %>%
            mutate(Value = new_vals)
        }
      } else {
        # Interpolation failed (e.g., too many consecutive outliers for ARIMA); keep raw values
        outliers_skipped <- TRUE
      }
    }
  }
  
  # ==============================
  # 2. Box-Cox lambda (training set only; skip if non-positive or guerrero fails)
  # ==============================
  lambda.series <- if (all(series.training$Value > 0)) {
    tryCatch(
      series.training %>%
        features(Value, guerrero) %>%
        pull(lambda_guerrero),
      error = function(e) NA_real_
    )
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
  # 4. Accuracy on the unadjusted test set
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
  
  list(
    fit = series_fit,
    point = a1,
    interval = a2,
    distribution = a3,
    raw_training = raw_training,
    training = series.training,
    test = series.test,
    test_plot = test_plot,
    outliers = outliers_tbl,
    outliers_skipped = outliers_skipped,
    lambda = lambda.series,
    used_boxcox = use_boxcox,
    use_season = use_season,
    freq = freq,
    testperiod = testperiod
  )
}

choose_model <- function(fits, weights) {
  
  a1 <- fits$point
  a2 <- fits$interval
  a3 <- fits$distribution
  
  # Keep only models with finite scores across all three metrics before ranking
  models <- a1$.model[is.finite(a1$RMSE)]
  models <- models[
    is.finite(a2$winkler[match(models, a2$.model)]) &
      is.finite(a3$CRPS[match(models, a3$.model)])
  ]
  if (length(models) == 0) stop("None of the models could be fitted.")
  
  a1_sub <- a1[match(models, a1$.model), ]
  a2_sub <- a2[match(models, a2$.model), ]
  a3_sub <- a3[match(models, a3$.model), ]
  
  r1 <- rank(a1_sub$RMSE, ties.method = "average")
  r2 <- rank(a2_sub$winkler, ties.method = "average")
  r3 <- rank(a3_sub$CRPS, ties.method = "average")
  
  score <- weights[1] * r1 + weights[2] * r2 + weights[3] * r3
  
  # which.min() returns a single model; ties break toward lowest RMSE
  # (models is already ordered by ascending RMSE from a1)
  chosen <- models[which.min(round(score, 8))]
  best <- fits$fit %>% select(all_of(chosen))
  
  # ==============================
  # Ljung-Box test
  # ==============================
  lag.series <- if (fits$use_season) 2 * fits$freq else 10
  lag.series <- max(1L, min(lag.series, floor(nrow(fits$training) / 5)))
  
  # Degrees of freedom to subtract, following the simulations in
  # https://robjhyndman.com/hyndsight/ljung_box_df.html
  #   ARIMA (seasonal or not): p + q, ignoring seasonal terms and the constant
  #   Non-seasonal ETS:        the number of smoothing parameters
  #   Seasonal ETS, others:    0
  terms <- if (chosen %in% c("arima", "ets")) {
    tryCatch(coef(best)$term, error = function(e) character())
  } else {
    character()
  }
  dof1 <- if (chosen == "arima") {
    sum(grepl("^(ar|ma)[0-9]+$", terms))
  } else if (chosen == "ets" && !("gamma" %in% terms)) {
    sum(terms %in% c("alpha", "beta", "phi"))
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
    lb_pvalue = lb_pvalue
  )
}

# ======================================================================
# UI
# ======================================================================
ui <- fluidPage(
  
  titlePanel("Time series part 3: Check model diagnostics"),
  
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
      numericInput("bootstraps", "Bootstrap replications for prediction interval", value = 1000, min = 2, max = 10000),
      numericInput("weight1", "Weight on point accuracy", value = 1/3, min = 0, max = 1),
      numericInput("weight2", "Weight on interval accuracy", value = 1/3, min = 0, max = 1),
      numericInput("weight3", "Weight on distribution accuracy", value = 1/3, min = 0, max = 1)
    ),
    
    mainPanel(
      plotOutput(outputId = "distPlot"),
      plotOutput(outputId = "distPlot2"),
      p("General note 1: Hyndman and Athanasopoulos give a warning in FPP3: [Start quote] As with most prediction interval calculations, ARIMA-based intervals tend to be too narrow. This occurs because only the variation in the errors has been accounted for. There is also variation in the parameter estimates, and in the model order, that has not been included in the calculation. In addition, the calculation assumes that the historical patterns that have been modelled will continue into the forecast period. [End quote]"),
      p("General note 2: Large Ljung-Box p-value indicates the residuals are similar to white noise")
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
  
  # The slow part: only reruns when the data or model settings change
  model_fits <- reactive({
    x <- values()
    startdate <- tryCatch(as.Date(input$startdate, "%d/%m/%Y"), error = function(e) as.Date(NA))
    freq <- switch(input$freq, month = 12, quarter = 4, year = 1)
    
    validate(
      need(isTRUE(length(startdate) == 1L && !is.na(startdate) && year(startdate) >= 1700),
           "Enter the start date as dd/mm/yyyy, with a four-digit year."),
      need(is_valid_count(input$testperiod, min_val = 1),
           "Enter a valid integer of at least 1 test observation.")
    )
    testperiod <- as.integer(input$testperiod)
    
    validate(
      need(isTRUE(length(x) - testperiod > max(2 * freq, 10)),
           "Not enough observations are left for training. Use a longer series or fewer test observations.")
    )
    
    withProgress(message = "Fitting models...", value = 0.5, {
      fit_models(
        values = x,
        freq_name = input$freq,
        startdate = startdate,
        seasonal = input$seasonal,
        adjust = input$outliers1,
        testperiod = testperiod
      )
    })
  })
  
  # The quick part: reruns when a weight changes. Shared by both plots.
  selected <- reactive({
    weights <- c(input$weight1, input$weight2, input$weight3)
    validate(
      need(is.numeric(weights) && length(weights) == 3 &&
             all(is.finite(weights)) && all(weights >= 0) && sum(weights) > 0,
           "Enter non-negative weights (with at least one greater than 0).")
    )
    choose_model(model_fits(), weights)
  })
  
  output$distPlot <- renderPlot({
    validate(
      need(is_valid_count(input$bootstraps, min_val = 2, max_val = 10000),
           "Enter a valid integer between 2 and 10,000 bootstrap replications."),
      need(is_valid_count(input$plotperiods, min_val = 1),
           "Enter a valid integer of at least 1 period to plot.")
    )
    bootstraps <- as.integer(input$bootstraps)
    plotperiods <- as.integer(input$plotperiods)
    
    fits <- model_fits()
    res <- selected()
    
    # Bootstrapping an STL model drops its distribution in fabletools, so use analytical intervals
    is_stl <- res$chosen %in% c("stlf", "stlf2")
    fc <- if (is_stl) {
      res$best %>% forecast(h = fits$testperiod)
    } else {
      # Keeps the interval reproducible without altering global RNG state
      with_local_seed(1, {
        res$best %>% forecast(h = fits$testperiod, bootstrap = TRUE, times = bootstraps)
      })
    }
    
    first_row <- max(1L, nrow(fits$raw_training) - plotperiods * fits$freq)
    history <- fits$raw_training[first_row:nrow(fits$raw_training), ]
    
    y_label <- if (fits$used_boxcox && res$chosen %in% c("arima", "stlf")) {
      paste0("Box-Cox adjustment factor is ", round(fits$lambda, 2), ".")
    } else {
      ""
    }
    
    lb_label <- if (is.na(res$lb_pvalue)) {
      "Ljung-Box p-value: N/A (too few lags for this model)"
    } else {
      paste0("Ljung-Box p-value: ", signif(res$lb_pvalue, 3))
    }
    
    caption_parts <- "Dashed line: actual values in the test period"
    if (isTRUE(fits$outliers_skipped)) {
      caption_parts <- c(caption_parts, "outlier adjustment skipped (ARIMA interpolation failed)")
    }
    
    fc %>%
      autoplot(history, level = 95) +
      autolayer(fits$test_plot, Value, colour = "black", linetype = "dashed") +
      ggtitle(paste0("95% ", if (is_stl) "" else "bootstrapped ",
                     "prediction intervals under ", res$chosen, " model.")) +
      xlab(lb_label) +
      ylab(y_label) +
      labs(caption = paste(caption_parts, collapse = " | "))
  })
  
  output$distPlot2 <- renderPlot({
    selected()$best %>% gg_tsresiduals()
  })
}

shinyApp(ui = ui, server = server)