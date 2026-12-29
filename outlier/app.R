
# Note for outlier detection:
# Make sure the if statement with the different STL
# parameters is using the correct paramters for seaosnality
# vs non-seaonsality

# Note: according to Rob, more enhancements to outlier detection
# is coming

# publishing
# https://statsandr.com/blog/how-to-publish-shiny-app-example-with-shinyapps-io/
# key step:
# Step 1: Open RStudio and create a new Shiny app from the top left corner

library(shiny)
library(tibble)
library(tsibble)
library(dplyr)
library(tsibbledata)
library(tidyr)
library(feasts)
library(lubridate)
library(fable)
library(ggplot2)
library(urca)

ui <- fluidPage(
  
  titlePanel("Time Series Outlier Detection"),
  
  sidebarLayout(
    
    sidebarPanel(
      
      fileInput("file1", "CSV file with univariate time series (no header)",multiple = FALSE,accept = c("text/csv","text/comma-separated-values,text/plain",".csv")),
      selectInput("freq", "Choose a frequency:",
                  c("Monthly" = "month", "Quarterly" = "quarter","Yearly"="year"),selected = "month"),
      textInput("startdate", 'Enter start date of the series in form dd/mm/yyyy', "01/07/1991"),
      checkboxInput("seasonal", "Seasonality", value = TRUE, width = NULL)
      #numericInput("testperiod", "Number of most recent observations to make as test observations", value = 12, min = 1, max = 10000)
      #checkboxInput("outliers1", "Adjust for outliers (not used for this app)", value = TRUE, width = NULL),
      
    ),
    
    mainPanel(
      
      plotOutput(outputId = "distPlot"),
      tableOutput("table1"),
      p("The dates of outlier(s) are listed (see the Time column) along with potential replacement value(s) (see the Value column) based on STL (Seasonal and Trend decomposition using Loess) with seasonal ARIMA interpolation for the replacement values. Note that this is not the only way to try to detect outliers and more methods are planned for fable according to Rob Hyndman in August 2021."),
      p("Outliers defined here as 3 interquartile ranges from the central 50% of the observations (Hyndman & Athanasopolous, 2021). Note if the final value of the time series is an outlier, the method is unable to suggest an alternative value."),
      p("This app makes use of the packages shiny, tibble, tsibble, dplyr, tsibbledata, tidyr, feasts, lubridate, fable, ggplot2 and fpp3, though this does not imply that the authors of these packages endorse my work."),
      p("Reference: Hyndman, R.J., & Athanasopoulos, G. (2021) Forecasting: principles and practice, 3rd edition, OTexts: Melbourne, Australia. OTexts.com/fpp3. Accessed on 15/04/2022.")
      
      
    )
    
  )
)

server <- function(input, output) {
  
  filedefault <- reactive({
    if (is.null(input$file1)) {
      theseries1 = c(0.429795,0.400906,0.432159,0.492543,0.502369,0.602652,0.660119,0.33622,0.351348,0.379808,0.361801,0.410534,0.48338867,0.47546342,0.53476104,0.56860613,0.59522329,0.77125778,0.7515028,0.38755434,0.42728322,0.41389018,0.42885882,0.47012642,0.50920969,0.558443,0.60151406,0.6329471,0.69960539,0.96308051,0.81932534,0.4376698,0.50612127,0.47049117,0.51069626,0.54051379,0.55811892,0.67285206,0.68589738,0.68969198,0.74130358,0.81330763,0.80311257,0.47525824,0.5525723,0.52710782,0.56124982,0.58897764,0.62313362,0.74083723,0.72537176,0.81580302,0.81400947,0.92665305,0.93727594,0.52876165,0.55933994,0.57787166,0.61492741,0.59418877,0.70775844,0.71950195,0.74432369,0.80485511,0.78854235,0.9710894,0.84683354,0.46382252,0.48527317,0.5280586,0.56233647,0.5885704,0.66948036,0.67799365,0.76299549,0.79972374,0.77052192,0.99438934,0.80054443,0.49055721,0.52440799,0.53664948,0.55209054,0.60336564,0.68124538,0.67807535,0.79489265,0.7846239,0.8130087,0.9777323,0.89308148,0.51269597,0.65299589,0.5739764,0.63923842,0.70387188,0.77064824,0.84618588,0.89272889,0.89789988,0.94728069,1.05070727,0.96965567,0.57329151,0.61850684,0.61899573,0.66520922,0.72652015,0.85586494,0.86598429,0.82524883,0.95542102,0.93859596,1.01302442,1.04380535,0.51064725,0.67256901,0.64847006,0.70411469,0.69943075,0.85192587,0.9077052,0.86744447,1.02429281,1.10959022,1.01231323,1.14586761,0.57558438,0.64116459,0.67986207,0.7679384,0.75209591,0.91806359,0.92436753,1.01319767,1.02697609,1.00679597,1.10277568,1.07814487,0.57829619,0.64333332,0.66336735,0.750516,0.80074564,0.91636103,0.91688682,1.08465893,1.15064822,1.05083821,1.22323454,1.13012521,0.66798867,0.74901428,0.73998602,0.79512863,0.85680282,1.00159317,0.99486433,1.134432,1.181011,1.216037,1.257238,1.17069,0.597639,0.65259,0.670505,0.695248,0.842263,0.874336,1.006497,1.094736,1.027043,1.149232,1.160712,1.230691,0.587135,0.706959,0.639641,0.807405,0.79797,0.884312,1.049648,0.995709,1.168253,1.108038,1.120053,1.223319,0.597753,0.704398,0.56176,0.745258,0.837934,0.954144,1.07821949,1.11098161,1.10997914,1.1635343,1.176589,1.219941,0.761822,0.649435,0.827887,0.816255,0.762137)
      theseries1[52] = 3
      theseries1
    } else {
      read.csv(input$file1$datapath,header=F)[,1]
      #read.csv(input$file1$datapath,header=F)
    }
  })
  
  
  output$distPlot <- renderPlot({
    
    theseries =  filedefault()
    theseries = ts(theseries)
    
    thefreq=input$freq
    freq = 12
    if (thefreq=="day") {
      freq=0
    } else if (thefreq=="week") {
      freq=0
    } else if (thefreq=="quarter") {
      freq=4
    } else if (thefreq=="year") {
      freq=1
    }
    startdate = as.Date(input$startdate,c("%d/%m/%Y"))
    seasonal = input$seasonal
    #adjust = input$outliers1
    
    Time = seq.Date(startdate,length.out=length(theseries),by=thefreq)
    series = theseries %>% as_tsibble %>% index_by(Time=yearmonth(Time)) %>% summarise(value=sum(value))
    #series = theseries %>% as_tsibble(index = decimal_date(Time))
    series = series %>% mutate(Value=value) %>% select(Time,Value)
    series %>% autoplot()
  })
  
  output$table1 <- renderTable({ 
    
    theseries =  filedefault()
    theseries = ts(theseries)
    
    thefreq=input$freq
    freq = 12
    if (thefreq=="day") {
      freq=0
    } else if (thefreq=="week") {
      freq=0
    } else if (thefreq=="quarter") {
      freq=4
    } else if (thefreq=="year") {
      freq=1
    }
    startdate = as.Date(input$startdate,c("%d/%m/%Y"))
    seasonal = input$seasonal
    #adjust = input$outliers1
    Time = seq.Date(startdate,length.out=length(theseries),by=thefreq)
    series = theseries %>% as_tsibble %>% index_by(Time=yearmonth(Time)) %>% summarise(value=sum(value))
    #series = theseries %>% as_tsibble(index = decimal_date(Time))
    series = series %>% mutate(Value=value) %>% select(Time,Value)
    
    series.full=series
    autoplot(series.full)
    adjust=T
    if (adjust==T) {
      if (seasonal==F) {
        series_decomp <- series.full %>%
          # Fit a non-seasonal STL decomposition
          model(
            stl = STL(Value ~ season(period = 1), robust = TRUE)
          ) %>%
          components()
        series_decomp %>% autoplot()
        outliers1 <- series_decomp %>%
          filter(
            remainder < quantile(remainder, 0.25) - 3*IQR(remainder) |
              remainder > quantile(remainder, 0.75) + 3*IQR(remainder)
          )
      } else {
        series_decomp <- series.full %>%
          # Fit a non-seasonal STL decomposition
          model(
            stl = STL(Value ~ season(period = freq), robust = TRUE)
          ) %>%
          components()
        series_decomp %>% autoplot()
        outliers1 <- series_decomp %>%
          filter(
            remainder < quantile(remainder, 0.25) - 3*IQR(remainder) |
              remainder > quantile(remainder, 0.75) + 3*IQR(remainder)
          )
      }
      
      outliers1
      #outliers1 = outliers1[outliers1$Time!=series.full$Time[length(series.full$Time)],]
      
      series_miss <- series.full %>% anti_join(outliers1) %>% fill_gaps()
      series_fill <- series_miss %>% model(ARIMA(Value)) %>% interpolate(series_miss)
      table1a = series_fill %>% right_join(outliers1 %>% select(-Value))
      series = series_fill
    }
    
    
    #table1a$Time = format(table1a$Time,'%d/%m/%Y')
    table1a$Time = format(table1a$Time,'%Y %b')
    table1a
    
  })
  
  
}

shinyApp(ui = ui, server = server)