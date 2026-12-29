
# publishing
# https://statsandr.com/blog/how-to-publish-shiny-app-example-with-shinyapps-io/
# key step:
# Step 1: Open RStudio and create a new Shiny app from the top left corner

# * Two categorical variables: Pearson's chi-square test of independence.
# * Three or more categorical variables, with no designated dependent variable: Log-linear analysis.
# * Multiple explanatory variables and a designated categorical outcome variable: Logistic regression.


library(shiny)
# library(agricolae)
# library(nlme)

ui <- fluidPage(
  
  titlePanel("Poisson Log-Linear Regression example for a Contigency Table"),
  # titlePanel("What is random efrfects? - see tute video"),
  
  sidebarLayout(
    
    sidebarPanel(
      
      # input$ConditionOnVar1 = T
      # input$Inequality = "Less than"
      # input$ComparisonValue = 50
      
      #input$condition1 = "mean"#median
      
      fileInput("file1", "CSV data frame file with three columns and headers labelled ColumnVariable, RowVariable, and CountVariable respectively.",multiple = FALSE,accept = c("text/csv","text/comma-separated-values,text/plain",".csv")),
      numericInput("alpha", "Significance level", value = 0.05, min = 0, max = 1),
      # textInput("ResponseY", "Choose response", "Petal.Width"),
      
      textInput("rowlabel", "Row label", "Site"),
      # textInput("Variable3", "Choose variable 3", "Petal.Length"),
      # textInput("placelegend", "Place legend", "bottomright"),
      
      selectInput("row1", "Choose the nature of the row variable:",
                  c("Covariate" = "covariate", "Response" = "response"),selected = "covariate"),
      
      textInput("columnlabel", "Column Label", "Tumour"),
      
      selectInput("column1", "Choose the nature of the column variable:",
                  c("Covariate" = "covariate", "Response" = "response"),selected = "response"),
      # selectInput("blocking", "Experimental design:",
      #             c("Completely Randomised Design" = "completely", "Randomised Block Design" = "block", "Random Effects" = "random"),selected = "random"),
      # # checkboxInput("blocking","Randomised Block Design (i.e. experiment numbers matter) - NOT random effects", value = FALSE, width = NULL),
      
    ),
    
    mainPanel(
      
      h3("Data"),
      tableOutput("table1"),
      
      tags$div(style = "height:35px;"),
      
      h3("Conclusion"),
      textOutput("assumption1"),
      
      h3("Note"),
      p("A continency table is essentially a PivotTable in Excel where something has been inserted into the Columns field and the Values field are counts, i.e. cross-tabulation that aggregates only by counting. Poisson log-linear models apply to count data generally, with contingency tables being a common special case. In this particular scenario, Pearson's chi-square test of independence would also work. When there are three or more categorical variables of count data, the above Poisson log-linear test will have to be used."),
       
      # h3("Model assumptions - residuals vs fitted, check constant variance too"),
      # plotOutput(outputId = "assumption2"),
      # 
      # h3("Model assumptions - Q-Q plot (if errors not normal, might affect confidence intervals and hence conclusion); departures from the assumption of normally distributed errors, so the assumptions underlying an ANOVA analysis appear to be satisified"),
      # plotOutput(outputId = "assumption3"),
      # 
      # h3("Overall conclusion"),
      # textOutput("number1"),
      # 
      # h3("Fisher LSD conclusion"),
      # tableOutput("table2"),
      # 
      # h3("Results plot"),
      # plotOutput("agri1"),
      # 
      # h3("Table plot"),
      # tableOutput("agri2")
      
      
    )
    
  )
)

server <- function(input, output) {
  
  filedefault <- reactive({
    if (is.null(input$file1)) {
      # Tutorial and Computer Workshop 3 Q1
      # strength = c(23.46,23.59,23.51,23.28,23.29,23.48,23.46,23.64,23.40,23.46,23.56,23.42,23.46,23.37,23.37,23.39,23.49,23.52,23.46,23.32,23.40,23.50,23.49,23.39,23.38)
      # cottonnames = c("b1","b2","b3","b4","b5")
      # n.experiments = 5
      # cottonframe = data.frame(matrix(nrow=n.experiments,ncol=length(cottonnames)))
      # for (i in 1:n.experiments){
      #   cottonframe[,i]=strength[seq(i,(length(strength)),n.experiments)]
      # }
      # # cottonframe=t(cottonframe) # note: necessary here since we need control levels to be column labels
      # cottonframe=data.frame(cottonframe)
      # colnames(cottonframe)=cottonnames
      # cottonframe
      
      ColumnVariable=factor(c("Hutchinson's melanotic freckle","Superficial spreading melanoma","Nodular","Indeterminate","Hutchinson's melanotic freckle","Superficial spreading melanoma","Nodular","Indeterminate","Hutchinson's melanotic freckle","Superficial spreading melanoma","Nodular","Indeterminate"))
      RowVariable=factor(c("Head and neck","Head and neck","Head and neck","Head and neck","Trunk","Trunk","Trunk","Trunk","Extremities","Extremities","Extremities","Extremities"))
      CountVariable=as.integer(c(22,16,19,11,2,54,33,17,10,115,73,28))
      
      dfX = data.frame(ColumnVariable,RowVariable,CountVariable)
      dfX
      
    } else {
      read.csv(input$file1$datapath,header=T)
    }
  })
  
  output$table1 <- renderTable({ 
    
    # Check you can use at the end of rounds
    # length(picked)+ourpicknumbers[round]==totalpicks #check
    
    # Note: round 2 is different from round 1 in
    #  mychoices = c(mychoices,mychoice)
    
    column1=input$column1
    row1=input$row1
    columnlabel=input$columnlabel
    rowlabel=input$rowlabel
    alpha=input$alpha
    
    dfX =  filedefault()
    # nbalist = data.frame(nbalist)
    
    # blocking=input$blocking
    # 
    # # theparam = input$param
    # if (blocking=="block") {
    #   nbalist$Experiment=1:nrow(nbalist)
    #   nbalist=nbalist[,c(ncol(nbalist),(1:(ncol(nbalist)-1)))]
    # }
    # nbalist
    
    Tumour=factor(dfX$ColumnVariable)
    Site=factor(dfX$RowVariable)
    Count = as.integer(dfX$CountVariable)
    
    df1 = data.frame(matrix(Count,nrow=length(unique(Site)),ncol=length(unique(Tumour)),byrow=T))
    colnames(df1)=unique(Tumour)
    #rownames(df1)=unique(Site)
    #df1=cbind(rownames(df1),df1)
    df1=cbind(unique(Site),df1)
    colnames(df1)[1]=""
    df1
    
  })
  
  output$assumption1 <- renderText({
    
    column1=input$column1
    row1=input$row1
    columnlabel=input$columnlabel
    rowlabel=input$rowlabel
    alpha=input$alpha
    
    dfX =  filedefault()
    # nbalist = data.frame(nbalist)
    
    # blocking=input$blocking
    # 
    # # theparam = input$param
    # if (blocking=="block") {
    #   nbalist$Experiment=1:nrow(nbalist)
    #   nbalist=nbalist[,c(ncol(nbalist),(1:(ncol(nbalist)-1)))]
    # }
    # nbalist
    
    Tumour=factor(dfX$ColumnVariable)
    Site=factor(dfX$RowVariable)
    Count = as.integer(dfX$CountVariable)
    
    df1 = data.frame(matrix(Count,nrow=length(unique(Site)),ncol=length(unique(Tumour)),byrow=T))
    colnames(df1)=unique(Tumour)
    #rownames(df1)=unique(Site)
    #df1=cbind(rownames(df1),df1)
    df1=cbind(unique(Site),df1)
    colnames(df1)[1]=""
    
    out = glm(Count~Tumour+Site,family=poisson)
    #summary(out)
    pval = 1-pchisq(deviance(out),out$df.residual)
    
    if ((column1=="response")&(row1=="response")) {
      if (pval<alpha) {
        string1 = paste0("Multinomial sampling: ",rowlabel," and ",columnlabel," are not statistically independent. (p-value: ",pval,")")
      } else {
        string1 = paste0("Multinomial sampling: There is insufficient evidence to show that ",rowlabel," and ",columnlabel," are not statistically independent. (p-value: ",pval,")")
      }
    } else if ((column1=="response")&(row1=="covariate")) {
      if (pval<alpha) {
        string1 = paste0("Product multinomial sampling: Row distributions are not the same. (p-value: ",pval,")")
      } else {
        string1 = paste0("Product multinomial sampling: There is insufficient evidence to show that row distributions are not the same. (p-value: ",pval,")")
      }
    } else if ((column1=="covariate")&(row1=="response")) {
      if (pval<alpha) {
        string1 = paste0("Product multinomial sampling: Column distributions are not the same. (p-value: ",pval,")")
      } else {
        string1 = paste0("Product multinomial sampling: There is insufficient evidence to show that column distributions are not the same. (p-value: ",pval,")")
      }
    } else {
      string1 = paste0("No test for two covariates.")
    }
    
    string1
    
  })
  
  
}

shinyApp(ui = ui, server = server)

