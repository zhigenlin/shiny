
# publishing
# https://statsandr.com/blog/how-to-publish-shiny-app-example-with-shinyapps-io/
# key step:
# Step 1: Open RStudio and create a new Shiny app from the top left corner

library(MASS)
library(shiny)

ui <- fluidPage(
  
  titlePanel("Partial Residual and Added Variable Plots"),
  
  sidebarLayout(
    
    sidebarPanel(
      
      fileInput("file1", "CSV file with header",multiple = FALSE,accept = c("text/csv","text/comma-separated-values,text/plain",".csv")),
      textInput("choseny", "Choose response", "mpg"),
      textInput("chosen", "Choose covariates", "disp,hp,drat,wt"),
      #numericInput("fixedpicks", "How many of the first few picks to fix?", value = 7, min = 1, max = 400),
      checkboxInput("robust", "Robust", value = TRUE, width = NULL),
      #input = list()
      #input$chosen = "3,4,5,6"
      #input$chosen = 
      
    ),
    
    mainPanel(
      
      textOutput("number1"),
      h3("Partial Residual Plot"),
      p("The idea of partial residual plots is to fit a model involving all variables and calculate residuals to which are added back a LINEAR term in the variable to be tested. Then, plot that variable against these so-called partial residuals."),
      p("If the plot shows a linear pattern, then a linear term in that variable is reasonable. If the pattern is NOT linear, this suggests that a non-linear term in that variable is needed in the model."),
      plotOutput(outputId = "distCreatet"),
      h3("Added Variable Plot"),
      p("Added variable plots are used to assess whether or not an additional explanatory variable should be added to a multiple regression model."),
      p("Added variable plots are sensitive to multicollinearity."),
      p(""),
      p("We may also use them after an initial model has been fitted. For example, say we wanted to answer the question: Is age relevant when a short term loan company decides how much they are willing to lend? We would fit the best model we can without using age and then use an added variable plot to see if adding age to the model has significant explanatory power."),
      p(""),
      p("Three typical cases:"),
      p("  "),
      p("(a) No additional useful information by adding X1, to the model beyond a model containing X2"),
      p("(b) Non zero slope indicating that adding X1 may be helpful"),
      p("(c) Adding X1 and we can also try to infer the possible nature of curvature effect (but partial residuals plots are typically more useful to study such functional relationships)"),
      plotOutput(outputId = "distPlot"),
      h3("Added Variable Plot Construction"),
      p("Suppose you have a response (Y) and several explanatory variables (say X1, X2.X3.X4)."),
      p("The added variable plot for X1 is constructed as follows:"),
      p("  Step 1: Fit Y to X2,X3,X4 and obtain residuals from that fit (e1). These residuals represent that part of Y not explained by X2,X3,X4"),
      p("Step 2: Fit X1 to X2,X3,X4 and obtain residuals from that fit (e2). These residuals represent that part of X1 not common with X2,X3,X4"),
      p("Step 3: Plot e2 (horizontal axis) vs e1 (vertical axis)"),
      p("This plot tries to related the unexplained part of Y with the capacity of X1 to explain beyond what is offered by X2,X3,X4."),
      p("If a linear pattern is detected then this suggests that X1 is needed in the model even if X2,X3,X4 are already in the model."),
      p("")
      
      
      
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
      mtcars
    } else {
      read.csv(input$file1$datapath,header=T)
    }
  })
  
  output$number1 <- renderText({ 
    data1 =  filedefault()
    colnames(data1)
  })
  
  output$distCreatet <- renderPlot({ 
    
    #chosen = as.numeric(strsplit(input$chosen,",")[[1]])
    chosen = (strsplit(input$chosen,",")[[1]])
    data1 =  filedefault()
    robust=input$robust
    choseny=input$choseny
    
    x = data1[,chosen]
    x = as.matrix(x)
    y = data1[,choseny]
    
    # Partial Residual Plots
    # The idea of partial residual plots is to fit a model involving
    # all variables and calculate residuals to which are added
    # back a LINEAR term in the variable to be tested. Then,
    # plot that variable against these "partial" residuals - if
    # the plot shows a linear pattern, then a linear
    # term in that variable is reasonable. If the pattern is NOT
    # linear, this suggests that a non-linear term in that
    # variable is needed in the model.
    #par(mfcol=c(rowcol,rowcol),oma=c(2,0,3,0))
    
    closestfactor <- function(a) {
      num = as.integer(floor(sqrt(a)))
      while (a %% num != 0) {
        num=num-1
      }
      sort(c(num,a/num))
    }
    rowcolnum = sort(closestfactor(length(chosen)))
    
    j=1
    while (abs(rowcolnum[2]-rowcolnum[1])>1) {
      rowcolnum = sort(closestfactor((length(chosen)+j)))
      j=j+1
    }
    
    #par(mfcol=c(rowcol,rowcol),oma=c(0,0,0,0))
    par(mfrow=rowcolnum,oma = c(0,0,0,0))
    
    if (robust) {
      fit = rlm(y~x)
    } else{
      fit = lm(y~x)
    }
    
    for (i in (1:(length(chosen)))) {
      if (i==1) {
        plot(x[,i],fit$resid+x[,i]*fit$coef[i+1],
             ylab=paste(i,"st Partial Residual"),xlab=chosen[i])
        # I added the lowess bit
        lines(lowess(x[,i],fit$resid+x[,i]*fit$coef[i+1]),col="blue")
      } else if (i==2) {
        plot(x[,i],fit$resid+x[,i]*fit$coef[i+1],
             ylab=paste(i,"nd Partial Residual"),xlab=chosen[i])
        lines(lowess(x[,i],fit$resid+x[,i]*fit$coef[i+1]),col="blue")
      } else {
        plot(x[,i],fit$resid+x[,i]*fit$coef[i+1],
             ylab=paste(i,"th Partial Residual"),xlab=chosen[i])
        lines(lowess(x[,i],fit$resid+x[,i]*fit$coef[i+1]),col="blue")
      }
    }
    # mtext("Partial Residual Plots for Cement Data",3,1,outer=T)
    # mtext("Model includes all variables on raw scale",1,1,outer=T)
    # par(mfcol=c(1,1),oma=c(0,0,0,0))
    # Interpretation
    # Top left: Linear in X1 is appropriate
    # Top right: Less clear for X2, appears linear
    # Bottom left: Linear in X3 is appropriate
    # Bottom right: plot more or less random, so don't need X4
    
  })
  
  output$distPlot <- renderPlot({ 
    
    # =================================================
    # Added variable plots and Partial Residual Plots
    # (Master version)
    # =================================================
    
    # Added variable plots
    # Suppose you have a response (Y) and several explanatory
    # variables 
    # (say X1, X2.X3.X4).
    # The added variable plot for X1 is constructed as 
    # follows: 
    # Step 1: Fit Y to X2,X3,X4 and obtain residuals from that fit (e1)
    #       These residuals represent that part of Y not
    #       explained by X2,X3,X4
    # Step 2: Fit X1 to X2,X3,X4 and obtain residuals from that fit (e2)
    #       These residuals represent that part of X1 not "common with"
    #       X2,X3,X4
    # Step 3: Plot e2 (horizontal axis) vs e1 (vertical axis)
    # This plot tries to related the unexplained part of Y with the
    # capacity of X1 to explain beyond what is offered by X2,X3,X4.
    # If a linear pattern is detected then this suggests that X1 is
    # needed in the model even if X2,X3,X4 are already in the model.
    
    #par(mfrow=c(2,2),oma = c(6,0,6,0))
    
    
    # Note: x must be matrix not data frame
    
    # Note: added variable plots are sensitive to multicollinearity
    
    #chosen = as.numeric(strsplit(input$chosen,",")[[1]])
    chosen = (strsplit(input$chosen,",")[[1]])
    data1 =  filedefault()
    robust=input$robust
    choseny=input$choseny
    
    x = data1[,chosen]
    x = as.matrix(x)
    y = data1[,choseny]
    
    closestfactor <- function(a) {
      num = as.integer(floor(sqrt(a)))
      while (a %% num != 0) {
        num=num-1
      }
      sort(c(num,a/num))
    }
    rowcolnum = sort(closestfactor(length(chosen)))
    
    j=1
    while (abs(rowcolnum[2]-rowcolnum[1])>1) {
      rowcolnum = sort(closestfactor((length(chosen)+j)))
      j=j+1
    }
    
    par(mfrow=rowcolnum,oma = c(0,0,0,0))
    if (robust) {
      for (i in (1:(length(chosen)))) {
        plot(rlm(x[,i]~x[,-i])$resid,
             rlm(y~x[,-i])$resid,
             xlab=paste0("Adjusted ",chosen[i]),
             ylab=paste0("Adj y excl ",chosen[i]))
        # I added the lowess bit
        lines(lowess(rlm(x[,i]~x[,-i])$resid,
                     rlm(y~x[,-i])$resid),col="blue")
        # identify(rlm(x[,i]~x[,-i])$resid,
        #          rlm(y~x[,-i])$resid,c(1:13))
      }
    } else {
      for (i in (1:(length(chosen)))) {
        plot(lm(x[,i]~x[,-i])$resid,
             lm(y~x[,-i])$resid,
             xlab=paste0("Adjusted ",chosen[i]),
             ylab=paste0("Adj y excl ",chosen[i]))
        # I added the lowess bit
        lines(lowess(lm(x[,i]~x[,-i])$resid,
                     lm(y~x[,-i])$resid),col="blue")
        # identify(lm(x[,i]~x[,-i])$resid,
        #          lm(y~x[,-i])$resid,c(1:13))
      }
    }
    
    
    
    #mtext("Added Variable Plots for Cement Data",3,1,outer=T)
    #mtext("Model includes all variables on raw scale",1,1,outer=T)
    par(mfcol=c(1,1),oma=c(0,0,0,0))
    # Interpretation
    # Top left: given X2, X3 and X4, don't need X1
    # Top right: given X1, X3 and X4, don't need X2
    # Bottom left: given X1, X2 and X4, don't need X3
    # Bottom right: given X1, X2 and X3, don't need X4
    # not very informative in this case
    
  })
  
}

shinyApp(ui = ui, server = server)