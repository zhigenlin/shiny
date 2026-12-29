
# publishing
# https://statsandr.com/blog/how-to-publish-shiny-app-example-with-shinyapps-io/
# key step:
# Step 1: Open RStudio and create a new Shiny app from the top left corner

library(shiny)

ui <- fluidPage(
  
  titlePanel("Symbol, Pairs and Box Plots"),
  
  sidebarLayout(
    
    sidebarPanel(
      
      # input$ConditionOnVar1 = T
      # input$Inequality = "Less than"
      # input$ComparisonValue = 50
      
      #input$condition1 = "mean"#median
      
      fileInput("file1", "CSV file with header",multiple = FALSE,accept = c("text/csv","text/comma-separated-values,text/plain",".csv")),
      textInput("ResponseY", "Choose response", "Petal.Width"),
      textInput("Variable1", "Choose variable 1", "Sepal.Length"),
      textInput("Variable2", "Choose variable 2", "Sepal.Width"),
      textInput("Variable3", "Choose variable 3", "Petal.Length"),
      textInput("placelegend", "Place legend", "bottomright"),
      selectInput("condition1", "Choose a way to split variable 1:",
                  c("None" = "None", "Mean" = "mean", "Median" = "median"),selected = "mean"),
      #numericInput("fixedpicks", "How many of the first few picks to fix?", value = 7, min = 1, max = 400),
      #checkboxInput("robust", "Robust", value = TRUE, width = NULL),
      #input = list()
      #input$chosen = "3,4,5,6"
      #input$chosen = 
      
    ),
    
    mainPanel(
      
      textOutput("number1"),
      h3("Box plot"),
      # p("The idea of partial residual plots is to fit a model involving all variables and calculate residuals to which are added back a LINEAR term in the variable to be tested. Then, plot that variable against these so-called partial residuals."),
      # p("If the plot shows a linear pattern, then a linear term in that variable is reasonable. If the pattern is NOT linear, this suggests that a non-linear term in that variable is needed in the model."),
      plotOutput(outputId = "distCreatet"),
      h3("Pairs plot"),
      # p("Added variable plots are used to assess whether or not an additional explanatory variable should be added to a multiple regression model."),
      # p("Added variable plots are sensitive to multicollinearity."),
      # p(""),
      # p("We may also use them after an initial model has been fitted. For example, say we wanted to answer the question: Is age relevant when a short term loan company decides how much they are willing to lend? We would fit the best model we can without using age and then use an added variable plot to see if adding age to the model has significant explanatory power."),
      # p(""),
      # p("Three typical cases:"),
      # p("  "),
      # p("(a) No additional useful information by adding X1, to the model beyond a model containing X2"),
      # p("(b) Non zero slope indicating that adding X1 may be helpful"),
      # p("(c) Adding X1 and we can also try to infer the possible nature of curvature effect (but partial residuals plots are typically more useful to study such functional relationships)"),
      plotOutput(outputId = "distS"),
      
      h3("Symbol plot"),
      plotOutput(outputId = "distPlot"),
      # h3("Added Variable Plot Construction"),
      # p("Suppose you have a response (Y) and several explanatory variables (say X1, X2.X3.X4)."),
      # p("The added variable plot for X1 is constructed as follows:"),
      # p("  Step 1: Fit Y to X2,X3,X4 and obtain residuals from that fit (e1). These residuals represent that part of Y not explained by X2,X3,X4"),
      # p("Step 2: Fit X1 to X2,X3,X4 and obtain residuals from that fit (e2). These residuals represent that part of X1 not common with X2,X3,X4"),
      # p("Step 3: Plot e2 (horizontal axis) vs e1 (vertical axis)"),
      # p("This plot tries to related the unexplained part of Y with the capacity of X1 to explain beyond what is offered by X2,X3,X4."),
      # p("If a linear pattern is detected then this suggests that X1 is needed in the model even if X2,X3,X4 are already in the model."),
      # p("")
      
      
      
    )
    
  )
)

server <- function(input, output) {
  
  filedefault <- reactive({
    if (is.null(input$file1)) {
      # V1=c("Nikola Jokic","Bradley Beal","Luka Doncic","Damian Lillard","James Harden","Karl-Anthony Towns","Giannis Antetokounmpo","De'Aaron Fox","Trae Young","Paul George","Stephen Curry","Jayson Tatum","Kevin Durant","Donovan Mitchell","Nikola Vucevic","Bam Adebayo","Fred VanVleet","Zion Williamson","Shai Gilgeous-Alexander","Julius Randle","Devin Booker","Joel Embiid","Jrue Holiday","LeBron James","Collin Sexton","Domantas Sabonis","Ben Simmons","LaMelo Ball","Jimmy Butler","Dejounte Murray","Ja Morant","Khris Middleton","Deandre Ayton","DeMar DeRozan","Rudy Gobert","Zach LaVine","Brandon Ingram","Chris Paul","Tobias Harris","CJ McCollum","Kyrie Irving","Christian Wood","Terry Rozier","Jaylen Brown","Michael Porter","Montrezl Harrell","Anthony Edwards","Russell Westbrook","Caris LeVert","Buddy Hield","Anthony Davis","Tyrese Haliburton","Spencer Dinwiddie","Darius Garland","Lonzo Ball","Jalen Suggs","Kyle Lowry","Andrew Wiggins","RJ Barrett","Jakob Poeltl","Malcolm Brogdon","Cade Cunningham","Jarrett Allen","Derrick White","Clint Capela","Draymond Green","Pascal Siakam","Norman Powell","OG Anunoby","Jerami Grant","Harrison Barnes","D'Angelo Russell","Jusuf Nurkic","Devonte' Graham","Dennis Schroder","Jalen Green","Kemba Walker","Mikal Bridges","Eric Bledsoe","Reggie Jackson","Bojan Bogdanovic","Killian Hayes","Marcus Smart","Richaun Holmes","Nickeil Alexander-Walker","Joe Harris","Mike Conley","Tim Hardaway","Thaddeus Young","Myles Turner","Wendell Carter","Evan Fournier","Kristaps Porzingis","Isaac Okoro","Joe Ingles","P.J.Washington","Isaiah Stewart","Ivica Zubac","Robert Williams III","Jonathan Isaac","Saddiq Bey","Chris Boucher","Monte Morris","John Collins","Kevin Porter","Jonas Valanciunas","Robert Covington","Keldon Johnson","Brook Lopez","Daniel Theis","Jaren Jackson","Patrick Williams","Malik Beasley","Bogdan Bogdanovic","Seth Curry","Kyle Kuzma","Miles Bridges","Rui Hachimura","Scottie Barnes","Donte DiVincenzo","T.J.Warren","Steven Adams","Jordan Clarkson","Darius Bazley","Tyler Herro","Duncan Robinson","Gordon Hayward","Dillon Brooks","Kelly Olynyk","Doug McDermott","Brandon Clarke","Markelle Fultz","Ricky Rubio","Klay Thompson","Isaiah Roby","Thomas Bryant","Marcus Morris Sr.","Marvin Bagley III","Lauri Markkanen","Mitchell Robinson","T.J.McConnell","John Wall","Dorian Finney-Smith","Mason Plumlee","Aaron Gordon","Luguentz Dort","Derrick Rose","Cole Anthony","Kevin Huerter","Goran Dragic","Royce O'Neale","Aleksej Pokusevski","Alperen Sengun","Danny Green","Jalen Brunson","Talen Horton-Tucker","Otto Porter","Kelly Oubre","Reggie Bullock","Kyle Anderson","Terrence Ross","Jae Crowder","Bryn Forbes","Coby White","Bobby Portis","Chuma Okeke","Gary Trent","Tomas Satoransky","Cedi Osman","Nicolas Batum","Terance Mann")
      # V2=c("Den","Wsh","Dal","Por","Bkn","Min","Mil","Sac","Atl","LAC","GS","Bos","Bkn","Utah","Chi","Mia","Tor","NO","OKC","NY","Phx","Phi","Mil","LAL","Cle","Ind","Phi","Cha","Mia","SA","Mem","Mil","Phx","Chi","Utah","Chi","NO","Phx","Phi","Por","Bkn","Hou","Cha","Bos","Den","Wsh","Min","LAL","Ind","Sac","LAL","Sac","Wsh","Cle","Chi","Orl","Mia","GS","NY","SA","Ind","Det","Cle","SA","Atl","GS","Tor","Por","Tor","Det","Sac","Min","Por","NO","Bos","Hou","NY","Phx","Mem","LAC","Utah","Det","Bos","Sac","NO","Bkn","Utah","Dal","SA","Ind","Orl","NY","Dal","Cle","Utah","Cha","Det","LAC","Bos","Orl","Det","Tor","Den","Atl","Hou","NO","Por","SA","Mil","Hou","Mem","Chi","Min","Atl","Phi","Wsh","Cha","Wsh","Tor","Mil","Ind","Mem","Utah","OKC","Mia","Mia","Cha","Mem","Det","SA","Mem","Orl","Cle","GS","OKC","Wsh","LAC","Sac","Cle","NY","Ind","Hou","Dal","Cha","Den","OKC","NY","Orl","Atl","Tor","Utah","OKC","Hou","Phi","Dal","LAL","GS","Cha","Dal","Mem","Orl","Phx","SA","Chi","Mil","Orl","Tor","Chi","Cle","LAC","LAC")
      # V3=c("C","SG","PG","PG","PG/SG","C","PF","PG","PG","SG/SF","PG","SF/PF","SF/PF","PG/SG","C","PF/C","PG/SG","PF","PG/SG","PF","PG/SG","C","PG/SG","PG/SF/PF","PG/SG","PF","PG","PG","SG/SF","PG/SG","PG","SG/SF","C","SG/SF","C","SG","SF/PF","PG","SF/PF","SG","PG/SG","PF/C","PG/SG","SG/SF","SF/PF","PF/C","SG/SF","PG","SG/SF","SG/SF","PF","PG/SG","PG/SG","PG/SG","PG","PG/SG","PG","SG/SF","SG/SF","C","PG/SG","PG","C","PG/SG","C","PF","PF","SG/SF","SF/PF","SF/PF","SF/PF","PG/SG","C","PG/SG","PG","SG","PG","SF","PG/SG","PG","SF/PF","PG","PG/SG","PF/C","SG","SG/SF","PG","SG/SF","SF/PF/C","PF/C","C","SG/SF","PF/C","SF","SG/SF/PF","PF","PF/C","C","PF/C","SF/PF","SF","PF/C","PG","PF","PG/SG","C","SF/PF","SF/PF","C","PF/C","PF","SF/PF","SG/SF","SG/SF","PG/SG","SF/PF","SF/PF","SF/PF","SF/PF","PG/SG","SF","C","SG","SF/PF","PG/SG","SG/SF","SF","SG/SF","PF/C","SF/PF","PF/C","PG","PG","SG","PF","C","SF/PF","PF","PF","C","PG","PG","SF/PF","C","PF","SG/SF","PG","PG","SG/SF","PG","SF/PF","PF","C","SG/SF","PG","SG/SF","SF","SF/PF","SG/SF","SF/PF","SG/SF","SF/PF","PG/SG","PG","PF","PF","SG/SF","PG/SG","SF","SG/SF","SF")
      # V4=c("7126","6103","6036","6012","5996","5980","5929","5889","5755","5716","5691","5682","5619","5564","5559","5533","5531","5489","5406","5398","5359","5315","5284","5249","5216","5135","5132","5124","5122","5102","5089","5051","5020","5008","5007","5004","4991","4986","4928","4916","4908","4907","4888","4877","4855","4839","4831","4790","4757","4750","4722","4700","4687","4663","4640","4607","4601","4557","4535","4509","4502","4485","4475","4467","4466","4438","4431","4419","4355","4338","4316","4315","4293","4279","4273","4272","4271","4247","4223","4119","4100","4099","4085","4084","4083","4074","4072","4072","4054","4049","4048","4047","4046","4036","4030","4020","4015","3999","3998","3961","3925","3925","3922","3918","3910","3908","3906","3886","3869","3856","3854","3836","3829","3824","3820","3815","3793","3754","3747","3723","3707","3697","3678","3677","3676","3665","3644","3636","3628","3611","3572","3568","3543","3537","3528","3520","3509","3495","3444","3439","3437","3429","3422","3420","3413","3413","3384","3362","3348","3342","3315","3309","3296","3294","3273","3262","3260","3259","3259","3258","3253","3235","3216","3210","3195","3194","3172","3151","3142","3122","3122")
      # data.frame(V1,V2,V3,V4)
      iris
    } else {
      read.csv(input$file1$datapath,header=T)
    }
  })
  
  output$number1 <- renderText({ 
    data1 =  filedefault()
    colnames(data1)
  })
  
  output$distCreatet <- renderPlot({ 
    
    placelegend=input$placelegend
    data1 = filedefault()
    condition1=input$condition1
    whichfactor = split(colnames(data1),sapply(data1, function(x) paste(class(x), collapse=" ")))
    
    numericdata = data1[,whichfactor$numeric]
    boxplot(scale(numericdata,center=T,scale=T))
    
    
  })
  
  output$distS <- renderPlot({ 
    
    # =======================
    # Covar
    # =======================
    
    
    class(iris$Species)
    
    placelegend=input$placelegend
    data1 = filedefault()
    condition1=input$condition1
    whichfactor = split(colnames(data1),sapply(data1, function(x) paste(class(x), collapse=" ")))
    
    numericdata = data1[,whichfactor$numeric]
    boxplot(scale(numericdata,center=T,scale=T))
    
    # ========================================
    # 
    # ========================================
    
    
    # ====================
    # Early exploratory data analysis
    # ====================
    
    #==================================================
    # Pairs plot
    # Correlation matrix
    #==================================================
    
    pairs(data1,panel=function(x,y){points(x,y);lines(lowess(x,y))})
    #pairs(numericdata,panel=function(x,y){points(x,y);lines(lowess(x,y))})
    
    
    
    
  })
  
  output$distPlot <- renderPlot({ 
    
    # =======================
    # Covar
    # =======================
    
    
    placelegend=input$placelegend
    data1 = filedefault()
    condition1=input$condition1
    whichfactor = split(colnames(data1),sapply(data1, function(x) paste(class(x), collapse=" ")))
    
    numericdata = data1[,whichfactor$numeric]
    boxplot(scale(numericdata,center=T,scale=T))
    
    # ========================================
    # 
    # ========================================
    
    
    # ====================
    # Early exploratory data analysis
    # ====================
    
    #==================================================
    # Pairs plot
    # Correlation matrix
    #==================================================
    
    pairs(data1,panel=function(x,y){points(x,y);lines(lowess(x,y))})
    pairs(numericdata,panel=function(x,y){points(x,y);lines(lowess(x,y))})
    
    
    # ===============
    # Symbol Plots
    # ===============
    
    numericdata$Response = numericdata[,input$ResponseY]
    #numericdata$DivideVariable = numericdata[,input$Variable1]
    Response1 = input$ResponseY
    Variable1 = input$Variable1
    Variable2 = input$Variable2
    Variable3 = input$Variable3
    numericdata$Var1 = numericdata[,input$Variable1]
    numericdata$Var2 = numericdata[,input$Variable2]
    numericdata$Var3 = numericdata[,input$Variable3]
    
    covar=numericdata
    covari = as.matrix(covar)
    #covari = sweep(covari,2,apply(covari,2,mean)) 
    covarsc = covari %*% diag(1/sqrt(diag(crossprod(covari))))
    covarsc = data.frame(covarsc)
    colnames(covarsc)=colnames(covar)
    
    n.insure = numericdata
    
    # ====================
    # Co-plots
    # for separatign between different groups or your
    # manual choice of where to separate
    # ====================
    
    # ==========================
    # Race testing
    # ==========================
    
    # Idea: contrast 
    #condition = n.insure$Race>50
    #condition = n.insure$Race>mean(n.insure$Race)
    # because the difference is marked
    
    # ==========================
    # Full
    # ==========================
    
    if (condition1=="None") {
      # Idea: contrast 
      #condition = n.insure$DivideVariable>50
      #condition = n.insure$DivideVariable>mean(n.insure$DivideVariable)
      # because the difference is marked
      
      #condition = n.insure$Race>50
      #condition = n.insure$Race>mean(n.insure$Race)
      black = n.insure#[condition,]
      #notblack = n.insure[!condition,]
      
      # Can find group of 'zeros' and separate them
      # Find their average income, then colour based on that
      # e.g. plot Var3 vs theft
      # or majority black vs not black?
      # thermometers
      
      
      covar5 = black#[c(3,4,8)]
      #covar6 = notblack[c(3,4,8)]
      
      covar5sc = covarsc#[condition,]
      #covar6sc = covarsc[!condition,]
      
      Response = numericdata$Response 
      ResponseBlack = Response#[condition]
      #ResponseNotBlack = Response[!condition]
      
      # all relationships seem reasonable
      # plot(covar5$Var1,ResponseBlack)
      # plot(covar5$Var2,ResponseBlack)
      # plot(covar5$Var3,ResponseBlack)
      # plot(covar6$Var1,ResponseNotBlack)
      # plot(covar6$Var2,ResponseNotBlack)
      # plot(covar6$Var3,ResponseNotBlack)
      
      
      # Main variable: Var1
      # pre-scaled version
      plot(covar5$Var1,ResponseBlack,type="n",
           xlab=Variable1,
           ylab=Response1,
           main=paste0(Response1," vs ",Variable1),
           xlim=c(min(covar$Var1),max(covar$Var1)+0.5),
           ylim=c(min(Response),max(Response)+0.1))
      symbols(covar5$Var1,ResponseBlack,rectangles=cbind(covar5sc$Var2,covar5sc$Var3), add=T, inches=1/2)
      #symbols(covar6$Var1,ResponseNotBlack,rectangles=cbind(covar6sc$Var2,covar6sc$Var3), add=T, inches=1/2,fg='red')
      legend(placelegend,legend=c(paste0("Width=",Variable2),paste0("Height=",Variable3)),pch=c(NA,NA))
      #legend("bottomleft",legend=c("DivisionVariable","Width=Var2","Height=Var3"),pch=c(0,NA,NA),col=c("black"))
      # ResponseBlack vs Var1
      # Width: Var2
      # Height: Var3
    } else {
      # ==========================
      # Race testing>50
      # ==========================
      conditional = match.fun(condition1)
      condition = n.insure$Var1>conditional(n.insure$Var1)
      # because the difference is marked
      
      black = n.insure[condition,]
      notblack = n.insure[!condition,]
      
      # Can find group of 'zeros' and separate them
      # Find their average income, then colour based on that
      # e.g. plot Var3 vs theft
      # or majority black vs not black?
      # thermometers
      
      
      covar5 = black#[c(3,4,8)]
      covar6 = notblack#[c(3,4,8)]
      
      covar5sc = covarsc[condition,]
      covar6sc = covarsc[!condition,]
      
      Response = numericdata$Response 
      ResponseBlack = Response[condition]
      ResponseNotBlack = Response[!condition]
      
      # Main variable: Var1
      # pre-scaled version
      plot(covar5$Var1,ResponseBlack,type="n",
           xlab=c(Variable1,paste0(Variable1," > ",round(conditional(n.insure$Var1),2))),
           ylab=Response1,
           main=paste0(Response1," vs ",Variable1),
           xlim=c(min(covar$Var1),max(covar$Var1)+0.5),
           ylim=c(min(Response),max(Response)+0.1))
      symbols(covar5$Var1,ResponseBlack,rectangles=cbind(covar5sc$Var2,covar5sc$Var3), add=T, inches=1/2)
      symbols(covar6$Var1,ResponseNotBlack,rectangles=cbind(covar6sc$Var2,covar6sc$Var3), add=T, inches=1/2,fg='red')
      #legend(placelegend,legend=c(,),pch=c(NA,NA))
      legend(placelegend,legend=c(paste0(Variable1,">",condition1),paste0(Variable1,"<=",condition1),paste0("Width=",Variable2),paste0("Height=",Variable3)),pch=c(0,0,NA,NA),col=c("black","red"))
      # ResponseBlack vs Var1
      # Width: Var2
      # Height: Var3
    }
    
  })
  
}

shinyApp(ui = ui, server = server)

