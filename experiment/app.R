
# Some other notes I made ages ago
#========================================
# text1 may cause error on ifelse --> else, not sure

# remove the following?
# cottonframe=data.frame(cottonframe)

# is the following correct?
# n.groups = n.controls

# W4Q2 produces same plots as in the question but the observation
# label numbers are different


# publishing
# https://statsandr.com/blog/how-to-publish-shiny-app-example-with-shinyapps-io/
# key step:
# Step 1: Open RStudio and create a new Shiny app from the top left corner

library(shiny)
library(agricolae)
library(nlme)

ui <- fluidPage(
  
  titlePanel("Experimental Design"),
  # titlePanel("What is random efrfects? - see tute video"),
  
  sidebarLayout(
    
    sidebarPanel(
      
      # input$ConditionOnVar1 = T
      # input$Inequality = "Less than"
      # input$ComparisonValue = 50
      
      #input$condition1 = "mean"#median
      
      fileInput("file1", "CSV data frame file with header, different control levels (or batch numbers) are labels on the columns (and should be strings, not integers), experiment number (if applicable) are the rows but do not need to specifically be entered",multiple = FALSE,accept = c("text/csv","text/comma-separated-values,text/plain",".csv")),
      numericInput("alpha1", "Significance level", value = 0.05, min = 0, max = 1),
      # textInput("ResponseY", "Choose response", "Petal.Width"),
      # textInput("Variable1", "Choose variable 1", "Sepal.Length"),
      # textInput("Variable2", "Choose variable 2", "Sepal.Width"),
      # textInput("Variable3", "Choose variable 3", "Petal.Length"),
      # textInput("placelegend", "Place legend", "bottomright"),
      # selectInput("condition1", "Choose a way to split variable 1:",
      #             c("None" = "None", "Mean" = "mean", "Median" = "median"),selected = "mean"),
      selectInput("blocking", "Experimental design:",
                  c("Completely Randomised Design" = "completely", "Randomised Block Design" = "block", "Random Effects" = "random"),selected = "random"),
      # checkboxInput("blocking","Randomised Block Design (i.e. experiment numbers matter) - NOT random effects", value = FALSE, width = NULL),
      
    ),
    
    mainPanel(
      
      h3("Data"),
      tableOutput("table1"),
      
      h3("Model assumptions - constant variance"),
      textOutput("assumption1"),
      
      h3("Model assumptions - residuals vs fitted, check constant variance too"),
      plotOutput(outputId = "assumption2"),
      
      h3("Model assumptions - Q-Q plot (if errors not normal, might affect confidence intervals and hence conclusion); departures from the assumption of normally distributed errors, so the assumptions underlying an ANOVA analysis appear to be satisified"),
      plotOutput(outputId = "assumption3"),
      
      h3("Overall conclusion"),
      textOutput("number1"),
      
      h3("Fisher LSD conclusion"),
      tableOutput("table2"),
      
      h3("Results plot"),
      plotOutput("agri1"),
      
      h3("Table plot"),
      tableOutput("agri2")
      
      
      # h3("Box plot"),
      # plotOutput(outputId = "distCreatet").
      
      # h3("Pairs plot"),
      # plotOutput(outputId = "distS"),
      
      # h3("Symbol plot"),
      # plotOutput(outputId = "distPlot").
      
      
      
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
      
      #W4Q1
      # cells = c(1147,1169,1009,1273,1323,1260,1216,1276,1143,1046,1240,1099,1108,1432,1385,1265,1562,1164)
      # drugnames = c("Control","Drug1","Drug2")
      # n.experiments = 6
      # drugframe = data.frame(matrix(nrow=n.experiments,ncol=length(drugnames)))
      # drugframe[,1]=cells[seq(1,18,3)]
      # drugframe[,2]=cells[seq(2,19,3)]
      # drugframe[,3]=cells[seq(3,20,3)]
      # colnames(drugframe)=drugnames
      # drugframe
      
      # strength = c(7,7,15,11,9,12,17,12,18,18,14,19,19,18,18,19,25,22,19,23,7,10,11,15,11)
      # cottonnames = c("15","20","25","30","35")
      # n.experiments = 5
      # cottonframe = data.frame(matrix(nrow=n.experiments,ncol=length(cottonnames)))
      # for (i in 1:n.experiments){
      #   cottonframe[,i]=strength[seq(i,(length(strength)),n.experiments)]
      # }
      # cottonframe=t(cottonframe) # note: necessary here since we need control levels to be column labels
      # cottonframe=data.frame(cottonframe)
      # colnames(cottonframe)=cottonnames
      # cottonframe
      
      # W4 Example
      # strength = c(9.3,9.4,9.6,10.0,9.4,9.3,9.8,9.9,9.2,9.4,9.5,9.7,9.7,9.6,10.0,10.2)
      # cottonnames = c("1","2","3","4")
      # n.experiments = 4
      # cottonframe = data.frame(matrix(nrow=n.experiments,ncol=length(cottonnames)))
      # for (i in 1:n.experiments){
      #   cottonframe[,i]=strength[seq(i,(length(strength)),n.experiments)]
      # }
      # cottonframe=t(cottonframe) # note: necessary here since we need control levels to be column labels
      # cottonframe=data.frame(cottonframe)
      # colnames(cottonframe)=cottonnames
      # cottonframe
      
      # A1Q2
      # strength = c(177,176,198,206,193,192,197,161,188,188,207,210,206,200,189,205,185,207,201,197,203,187,189,178)
      # cottonnames = c("Current","Proposed")
      # n.experiments = 12
      # cottonframe = data.frame(matrix(nrow=n.experiments,ncol=length(cottonnames)))
      # # for (i in 1:n.experiments){
      # #   #cottonframe[,i]=strength[seq(i,(length(strength)),n.experiments)]
      # #   cottonframe[i,]=strength[seq(i,(length(strength)),n.experiments)]
      # # }
      # cottonframe[,1]=strength[c(1:3,7:9,13:15,19:21)]
      # cottonframe[,2]=strength[c(4:6,10:12,16:18,22:24)]
      # # setdiff(1:24,c(c(1:3,7:9,13:15,19:21),c(4:6,10:12,16:18,22:24)))
      # # setdiff(c(c(1:3,7:9,13:15,19:21),c(4:6,10:12,16:18,22:24)),1:24)
      # # cottonframe=t(cottonframe) # note: necessary here since we need control levels to be column labels
      # cottonframe=data.frame(cottonframe)
      # colnames(cottonframe)=cottonnames
      # cottonframe
      
      # A1Q3 Example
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
      
      # Tutorial and Computer Workshop 3 Q1
      strength = c(23.46,23.59,23.51,23.28,23.29,23.48,23.46,23.64,23.40,23.46,23.56,23.42,23.46,23.37,23.37,23.39,23.49,23.52,23.46,23.32,23.40,23.50,23.49,23.39,23.38)
      cottonnames = c("b1","b2","b3","b4","b5")
      n.experiments = 5
      cottonframe = data.frame(matrix(nrow=n.experiments,ncol=length(cottonnames)))
      for (i in 1:n.experiments){
        cottonframe[,i]=strength[seq(i,(length(strength)),n.experiments)]
      }
      # cottonframe=t(cottonframe) # note: necessary here since we need control levels to be column labels
      cottonframe=data.frame(cottonframe)
      colnames(cottonframe)=cottonnames
      cottonframe
      
    } else {
      read.csv(input$file1$datapath,header=T)
    }
  })
  
  output$table1 <- renderTable({ 
    
    # Check you can use at the end of rounds
    # length(picked)+ourpicknumbers[round]==totalpicks #check
    
    # Note: round 2 is different from round 1 in
    #  mychoices = c(mychoices,mychoice)
    
    nbalist =  filedefault()
    # nbalist = data.frame(nbalist)
    
    blocking=input$blocking
    
    # theparam = input$param
    if (blocking=="block") {
      nbalist$Experiment=1:nrow(nbalist)
      nbalist=nbalist[,c(ncol(nbalist),(1:(ncol(nbalist)-1)))]
    }
    nbalist
    
  })
  
  output$assumption1 <- renderText({
    
    alpha = input$alpha1
    
    drugframe =  filedefault()
    # drugframe = data.frame(drugframe)
    
    cells = as.numeric(as.matrix(t(drugframe)))
    drugnames = colnames(drugframe)#c("Control","Drug1","Drug2")
    n.experiments = nrow(drugframe)
    drug = factor(rep(drugnames,n.experiments))
    
    blocking = input$blocking
    
    n.controls=length(drugnames)
    
    # if (blocking %in% c("completely","random")) {
    model1 = lm(cells~drug)
    anovamodel1=anova(model1)
    pvalue1 = anovamodel1$`Pr(>F)`[1]
    # if pvalue is less than 0.05, then there is evidence to support the claim
    # that the control levels do produce a different output
    evidence1 = pvalue1<alpha
    
    
    # } else {
    expt=rep("Expt1",n.controls)
    for (i in 2:n.experiments){
      expt=c(expt,rep(paste0("Expt",i),n.controls))
    }
    expt = factor(expt)
    #expt = factor(c(rep("Expt1",n.controls),rep("Expt2",n.controls),rep("Expt3",n.controls),rep("Expt4",n.controls),rep("Expt5",n.controls),rep("Expt6",n.controls)))
    model2 = lm(cells~expt+drug); anova(model2)
    
    # }
    
    anovamodel2=anova(model2)
    pvalue2 = anovamodel2$`Pr(>F)`[1]
    # if pvalue is less than 0.05, then there is evidence to support the claim
    # that the control levels do produce a different output
    evidence2 = pvalue2<alpha
    
    treatment.groups = n.controls
    dferror = model1$df.residual
    tmt.n <- tapply(cells, drug, length)
    tmt.vars <- tapply(cells, drug, var)
    RMSE <- sigma(model1)
    (tmt.means <- tapply(cells, drug, mean))
    
    fishermatrix = data.frame(matrix(nrow=length(tmt.means),ncol=length(tmt.means)))
    
    if (blocking %in% c("completely","random")) {
      # Q1c - for first model
      (Fisher.LSD <- qt((1-(alpha/2)), dferror)*RMSE*sqrt(2/max(tmt.n)))
      # TRUE means not different
      # FALSE means different
      # for (i in 1:length(tmt.means)){
      #   for (j in 1:length(tmt.means)){
      #     difference = (Fisher.LSD > (abs(tmt.means[i]-tmt.means[j])))
      #     fishermatrix[i,j] = ifelse(difference==T,"Not different","Different")
      #   }
      # }
      
      # Fisher=Fisher.LSD
    } else {
      # Q1c - for second model
      RMSE <- sigma(model2)
      # tmt.means
      (Fisher.LSD <- qt((1-(alpha/2)), model2$df.residual)*RMSE*sqrt(2/max(tmt.n)))
      # for (i in 1:length(tmt.means)){
      #   for (j in 1:length(tmt.means)){
      #     difference = (Fisher.LSD > (abs(tmt.means[i]-tmt.means[j])))
      #     fishermatrix[i,j] = ifelse(difference==T,"Not different","Different")
      #   }
      # }
    }
    
    # # rownames(fishermatrix)=colnames(fishermatrix)
    # diag(fishermatrix)="-"
    # colnames(fishermatrix)=drugnames
    # fishermatrix=cbind(colnames(fishermatrix),fishermatrix)
    # colnames(fishermatrix)[1]="Control level"
    # fishermatrix
    
    # ===================================
    # Q1c
    # ===================================
    # discussion on variances
    var.ratio = max(tmt.vars)/min(tmt.vars)
    n.groups = n.controls
    text1 = ifelse((n.groups>var.ratio),paste0("Approximately, constant variance holds (number of groups: ",n.groups," > ratio of largest to smallest group variance: ",round(var.ratio,2),")."),paste0("Approximately, constant variance does not hold (number of groups: ",n.groups," > ratio of largest to smallest group variance: ",round(var.ratio,2),")."))
    #text1 = ifelse((n.groups>var.ratio),"Approximately, constant variance holds.","Approximately, constant variance does not hold.")
    text1
    # (heuristic) is that the ratio of the largest group
    # variance to the smallest group variance should be less
    # than the number of groups
    # if above is true, then constant variacne holds
    
  })
  
  output$assumption2 <- renderPlot({
    
    alpha = input$alpha1
    
    controlsframe =  filedefault()
    # controlsframe = data.frame(controlsframe)
    
    results = as.numeric(as.matrix(t(controlsframe)))
    controlsnames = colnames(controlsframe)#c("Control","Drug1","Drug2")
    n.experiments = nrow(controlsframe)
    controls = factor(rep(controlsnames,n.experiments))
    
    blocking = input$blocking
    
    n.controls=length(controlsnames)
    
    # if (blocking %in% c("completely","random")) {
    model1 = lm(results~controls)
    anovamodel1=anova(model1)
    pvalue1 = anovamodel1$`Pr(>F)`[1]
    # if pvalue is less than 0.05, then there is evidence to support the claim
    # that the control levels do produce a different output
    evidence1 = pvalue1<alpha
    
    
    # } else {
    expt=rep("Expt1",n.controls)
    for (i in 2:n.experiments){
      expt=c(expt,rep(paste0("Expt",i),n.controls))
    }
    expt = factor(expt)
    #expt = factor(c(rep("Expt1",n.controls),rep("Expt2",n.controls),rep("Expt3",n.controls),rep("Expt4",n.controls),rep("Expt5",n.controls),rep("Expt6",n.controls)))
    model2 = lm(results~expt+controls); anova(model2)
    
    # }
    
    anovamodel2=anova(model2)
    pvalue2 = anovamodel2$`Pr(>F)`[1]
    # if pvalue is less than 0.05, then there is evidence to support the claim
    # that the control levels do produce a different output
    evidence2 = pvalue2<alpha
    
    treatment.groups = n.controls
    dferror = model1$df.residual
    tmt.n <- tapply(results, controls, length)
    tmt.vars <- tapply(results, controls, var)
    RMSE <- sigma(model1)
    (tmt.means <- tapply(results, controls, mean))
    
    fishermatrix = data.frame(matrix(nrow=length(tmt.means),ncol=length(tmt.means)))
    
    if (blocking == "completely") {
      # Q1c - for first model
      (Fisher.LSD <- qt((1-(alpha/2)), dferror)*RMSE*sqrt(2/max(tmt.n)))
      # TRUE means not different
      # FALSE means different
      # for (i in 1:length(tmt.means)){
      #   for (j in 1:length(tmt.means)){
      #     difference = (Fisher.LSD > (abs(tmt.means[i]-tmt.means[j])))
      #     fishermatrix[i,j] = ifelse(difference==T,"Not different","Different")
      #   }
      # }
      
      plot(model1,which=1) #looks ok
      
      # Fisher=Fisher.LSD
    } else if (blocking=="random") {
      cal.lme <- lme(fixed=results~1,random=~1|controls,method="REML")
      plot(fitted(cal.lme,level=1),residuals(cal.lme,level=1,type="normalized"))
      title("Residual plot for random effects model")
    } else {
      # Q1c - for second model
      RMSE <- sigma(model2)
      # tmt.means
      (Fisher.LSD <- qt((1-(alpha/2)), model2$df.residual)*RMSE*sqrt(2/max(tmt.n)))
      # for (i in 1:length(tmt.means)){
      #   for (j in 1:length(tmt.means)){
      #     difference = (Fisher.LSD > (abs(tmt.means[i]-tmt.means[j])))
      #     fishermatrix[i,j] = ifelse(difference==T,"Not different","Different")
      #   }
      # }
      
      plot(model2,which=1) #looks ok
    }
    
    
  })
  
  output$assumption3 <- renderPlot({
    
    alpha = input$alpha1
    
    controlsframe =  filedefault()
    # controlsframe = data.frame(controlsframe)
    
    results = as.numeric(as.matrix(t(controlsframe)))
    controlsnames = colnames(controlsframe)#c("Control","Drug1","Drug2")
    n.experiments = nrow(controlsframe)
    controls = factor(rep(controlsnames,n.experiments))
    
    blocking = input$blocking
    
    n.controls=length(controlsnames)
    
    # if (blocking %in% c("completely","random")) {
    model1 = lm(results~controls)
    anovamodel1=anova(model1)
    pvalue1 = anovamodel1$`Pr(>F)`[1]
    # if pvalue is less than 0.05, then there is evidence to support the claim
    # that the control levels do produce a different output
    evidence1 = pvalue1<alpha
    
    
    # } else {
    expt=rep("Expt1",n.controls)
    for (i in 2:n.experiments){
      expt=c(expt,rep(paste0("Expt",i),n.controls))
    }
    expt = factor(expt)
    #expt = factor(c(rep("Expt1",n.controls),rep("Expt2",n.controls),rep("Expt3",n.controls),rep("Expt4",n.controls),rep("Expt5",n.controls),rep("Expt6",n.controls)))
    model2 = lm(results~expt+controls); anova(model2)
    
    # }
    
    anovamodel2=anova(model2)
    pvalue2 = anovamodel2$`Pr(>F)`[1]
    # if pvalue is less than 0.05, then there is evidence to support the claim
    # that the control levels do produce a different output
    evidence2 = pvalue2<alpha
    
    treatment.groups = n.controls
    dferror = model1$df.residual
    tmt.n <- tapply(results, controls, length)
    tmt.vars <- tapply(results, controls, var)
    RMSE <- sigma(model1)
    (tmt.means <- tapply(results, controls, mean))
    
    fishermatrix = data.frame(matrix(nrow=length(tmt.means),ncol=length(tmt.means)))
    
    if (blocking == "completely") {
      # Q1c - for first model
      (Fisher.LSD <- qt((1-(alpha/2)), dferror)*RMSE*sqrt(2/max(tmt.n)))
      # TRUE means not different
      # FALSE means different
      # for (i in 1:length(tmt.means)){
      #   for (j in 1:length(tmt.means)){
      #     difference = (Fisher.LSD > (abs(tmt.means[i]-tmt.means[j])))
      #     fishermatrix[i,j] = ifelse(difference==T,"Not different","Different")
      #   }
      # }
      
      plot(model1,which=2) #looks ok
      
      # Fisher=Fisher.LSD
    } else if (blocking == "random") {
      cal.lme <- lme(fixed=results~1,random=~1|controls,method="REML")
      qqnorm(residuals(cal.lme,level=1,type="normalized"))
      qqline(residuals(cal.lme,level=1,type="normalized"))
      intervals(cal.lme)
    } else {
      # Q1c - for second model
      RMSE <- sigma(model2)
      # tmt.means
      (Fisher.LSD <- qt((1-(alpha/2)), model2$df.residual)*RMSE*sqrt(2/max(tmt.n)))
      # for (i in 1:length(tmt.means)){
      #   for (j in 1:length(tmt.means)){
      #     difference = (Fisher.LSD > (abs(tmt.means[i]-tmt.means[j])))
      #     fishermatrix[i,j] = ifelse(difference==T,"Not different","Different")
      #   }
      # }
      
      plot(model2,which=2) #looks ok
    }
    
    
  })
  
  output$number1 <- renderText({
    
    alpha = input$alpha1
    
    drugframe =  filedefault()
    # drugframe = data.frame(drugframe)
    
    cells = as.numeric(as.matrix(t(drugframe)))
    drugnames = colnames(drugframe)#c("Control","Drug1","Drug2")
    n.experiments = nrow(drugframe)
    drug = factor(rep(drugnames,n.experiments))
    
    blocking = input$blocking
    
    n.controls=length(drugnames)
    
    # if (blocking %in% c("completely","random")) {
    model1 = lm(cells~drug)
    anovamodel1=anova(model1)
    pvalue1 = anovamodel1$`Pr(>F)`[1]
    # if pvalue is less than 0.05, then there is evidence to support the claim
    # that the control levels do produce a different output
    evidence1 = pvalue1<alpha
    
    
    # } else {
    expt=rep("Expt1",n.controls)
    for (i in 2:n.experiments){
      expt=c(expt,rep(paste0("Expt",i),n.controls))
    }
    expt = factor(expt)
    #expt = factor(c(rep("Expt1",n.controls),rep("Expt2",n.controls),rep("Expt3",n.controls),rep("Expt4",n.controls),rep("Expt5",n.controls),rep("Expt6",n.controls)))
    model2 = lm(cells~expt+drug); anova(model2)
    
    anovamodel2=anova(model2)
    pvalue2 = anovamodel2$`Pr(>F)`[1]
    # if pvalue is less than 0.05, then there is evidence to support the claim
    # that the control levels do produce a different output
    evidence2 = pvalue2<alpha
    
    # }
    
    # treatment.groups = n.controls
    # dferror = model1$df.residual
    # tmt.n <- tapply(cells, drug, length)
    # tmt.vars <- tapply(cells, drug, var)
    # RMSE <- sigma(model1)
    # (tmt.means <- tapply(cells, drug, mean))
    
    if (blocking %in% c("completely","random")) {
      # Q1c - for first model
      # (Fisher.LSD <- qt(0.975, dferror)*RMSE*sqrt(2/max(tmt.n)))
      # # TRUE means not different
      # # FALSE means different
      # Fisher.LSD > (tmt.means[2]-tmt.means[3])
      # Fisher.LSD > (tmt.means[2]-tmt.means[1])
      # Fisher=Fisher.LSD
      
      evidence=evidence1
      pvalue = pvalue1
    } else {
      # Q1c - for second model
      # RMSE <- sigma(model2)
      # # tmt.means
      # (Fisher.LSD2 <- qt(0.975, model2$df.residual)*RMSE*sqrt(2/max(tmt.n)))
      # Fisher.LSD2 > (tmt.means[2]-tmt.means[3])
      # Fisher.LSD2 > (tmt.means[2]-tmt.means[1])
      # Fisher=Fisher.LSD2
      
      evidence=evidence2
      pvalue = pvalue2
    }
    
    # Fisher
    
    if (evidence==T) {
      #conclusion = paste0("There is evidence at the ",alpha," level that the control levels affect the observations (p-value = ",round(pvalue1,3)," )")
      if (blocking=="random") {
        conclusion = paste0("There is evidence at the ",alpha," level, i.e. reject H0, and conclude that there is a significant variation between batches (p-value = ",pvalue,"). Note this is the same calculation/conclusion as the completely randomised design.")
        
      } else {
        conclusion = paste0("There is evidence at the ",alpha," level that the control levels affect the observations (p-value = ",pvalue,").")
      }
    } else {
      if (blocking=="random") {
        conclusion = paste0("There is insufficient evidence at the ",alpha," level, i.e. do not reject H0, and conclude that there is not a significant variation between batches (p-value = ",pvalue,"). Note this is the same calculation/conclusion as the completely randomised design.")
      } else {
        conclusion = paste0("There is insufficient evidence at the ",alpha," level to show that the control levels affect the observations (p-value = ",pvalue,").")
      }
    }
    
    # random effects
    if (blocking=="random") {
      #Calcium = as.vector(t(as.matrix(cottonframe,byrow = F)))
      #cal.lme <- lme(fixed=Calcium~1,random=~1|Batch,data=calbatches,method="REML")
      #drugframe10 = data.frame(cells,random)
      cal.lme <- lme(fixed=cells~1,random=~1|drug,method="REML")
      variation1 = summary(cal.lme)
      
      varwithin = variation1$sigma^2
      conclusion = paste0(conclusion," The residual variation within batches is ",varwithin," and the variation between batches is slightly smaller.")
      
      # The first way to construct the confidence interval
      lme.ci = intervals(cal.lme)
      REML.ci = c(lme.ci$sigma[1]^2,lme.ci$sigma[3]^2)
      REMLcentre = lme.ci$sigma[2]^2
      
      # conclusion = paste0(conclusion," The lower and upper confidence limits for sigma^2 based on the REML are [",REML.ci[1],",",REML.ci[2],"].")
      
      # conclusion = paste0(conclusion," This is a confidence interval around the REML estimate of sigma^2 ",REMLcentre,".")
      
      # The second way to construct the confidence interval
      df1 = length(cells)-length(unique(drugnames))
      chisq.ci = c(((REMLcentre)*(df1))/qchisq((1-(alpha/2)),df=df1),((REMLcentre)*(df1))/qchisq((alpha/2),df=df1))
      # chisq.ci=round(chisq.ci,7)
      
      conclusion = paste0(conclusion," The exact chi-square confidence interval for sigma^2 is [",chisq.ci[1],",",chisq.ci[2],"].")
      
      
    }
    
    conclusion
    
  })
  
  output$table2 <- renderTable({ 
    
    alpha = input$alpha1
    
    drugframe =  filedefault()
    # drugframe = data.frame(drugframe)
    
    cells = as.numeric(as.matrix(t(drugframe)))
    drugnames = colnames(drugframe)#c("Control","Drug1","Drug2")
    n.experiments = nrow(drugframe)
    drug = factor(rep(drugnames,n.experiments))
    
    blocking = input$blocking
    
    n.controls=length(drugnames)
    
    # if (blocking %in% c("completely","random")) {
    model1 = lm(cells~drug)
    anovamodel1=anova(model1)
    pvalue1 = anovamodel1$`Pr(>F)`[1]
    # if pvalue is less than 0.05, then there is evidence to support the claim
    # that the control levels do produce a different output
    evidence1 = pvalue1<alpha
    
    
    # } else {
    expt=rep("Expt1",n.controls)
    for (i in 2:n.experiments){
      expt=c(expt,rep(paste0("Expt",i),n.controls))
    }
    expt = factor(expt)
    #expt = factor(c(rep("Expt1",n.controls),rep("Expt2",n.controls),rep("Expt3",n.controls),rep("Expt4",n.controls),rep("Expt5",n.controls),rep("Expt6",n.controls)))
    model2 = lm(cells~expt+drug); anova(model2)
    
    # }
    
    anovamodel2=anova(model2)
    pvalue2 = anovamodel2$`Pr(>F)`[1]
    # if pvalue is less than 0.05, then there is evidence to support the claim
    # that the control levels do produce a different output
    evidence2 = pvalue2<alpha
    
    treatment.groups = n.controls
    dferror = model1$df.residual
    tmt.n <- tapply(cells, drug, length)
    tmt.vars <- tapply(cells, drug, var)
    RMSE <- sigma(model1)
    (tmt.means <- tapply(cells, drug, mean))
    
    fishermatrix = data.frame(matrix(nrow=length(tmt.means),ncol=length(tmt.means)))
    
    if (blocking %in% c("completely","random")) {
      # Q1c - for first model
      (Fisher.LSD <- qt((1-(alpha/2)), dferror)*RMSE*sqrt(2/max(tmt.n)))
      # TRUE means not different
      # FALSE means different
      # Fisher.LSD > (tmt.means[2]-tmt.means[3])
      # Fisher.LSD > (tmt.means[2]-tmt.means[1])
      for (i in 1:length(tmt.means)){
        for (j in 1:length(tmt.means)){
          difference = (Fisher.LSD > (abs(tmt.means[i]-tmt.means[j])))
          fishermatrix[i,j] = ifelse(difference==T,"Not different","Different")
        }
      }
      
      # Fisher=Fisher.LSD
    } else {
      # Q1c - for second model
      RMSE <- sigma(model2)
      # tmt.means
      (Fisher.LSD <- qt((1-(alpha/2)), model2$df.residual)*RMSE*sqrt(2/max(tmt.n)))
      # Fisher.LSD2 > (tmt.means[2]-tmt.means[3])
      # Fisher.LSD2 > (tmt.means[2]-tmt.means[1])
      # Fisher=Fisher.LSD2
      for (i in 1:length(tmt.means)){
        for (j in 1:length(tmt.means)){
          difference = (Fisher.LSD > (abs(tmt.means[i]-tmt.means[j])))
          fishermatrix[i,j] = ifelse(difference==T,"Not different","Different")
        }
      }
    }
    
    # rownames(fishermatrix)=colnames(fishermatrix)
    diag(fishermatrix)="-"
    colnames(fishermatrix)=drugnames
    fishermatrix=cbind(colnames(fishermatrix),fishermatrix)
    colnames(fishermatrix)[1]="Control level"
    fishermatrix
    
  })
  
  output$agri1 <- renderPlot({
    
    alpha = input$alpha1
    
    drugframe =  filedefault()
    # drugframe = data.frame(drugframe)
    
    cells = as.numeric(as.matrix(t(drugframe)))
    drugnames = colnames(drugframe)#c("Control","Drug1","Drug2")
    n.experiments = nrow(drugframe)
    drug = factor(rep(drugnames,n.experiments))
    
    blocking = input$blocking
    
    n.controls=length(drugnames)
    
    # if (blocking %in% c("completely","random")) {
    model1 = lm(cells~drug)
    anovamodel1=anova(model1)
    pvalue1 = anovamodel1$`Pr(>F)`[1]
    # if pvalue is less than 0.05, then there is evidence to support the claim
    # that the control levels do produce a different output
    evidence1 = pvalue1<alpha
    
    
    # } else {
    expt=rep("Expt1",n.controls)
    for (i in 2:n.experiments){
      expt=c(expt,rep(paste0("Expt",i),n.controls))
    }
    expt = factor(expt)
    #expt = factor(c(rep("Expt1",n.controls),rep("Expt2",n.controls),rep("Expt3",n.controls),rep("Expt4",n.controls),rep("Expt5",n.controls),rep("Expt6",n.controls)))
    model2 = lm(cells~expt+drug); anova(model2)
    
    # }
    
    anovamodel2=anova(model2)
    pvalue2 = anovamodel2$`Pr(>F)`[1]
    # if pvalue is less than 0.05, then there is evidence to support the claim
    # that the control levels do produce a different output
    evidence2 = pvalue2<alpha
    
    treatment.groups = n.controls
    dferror = model1$df.residual
    tmt.n <- tapply(cells, drug, length)
    tmt.vars <- tapply(cells, drug, var)
    RMSE <- sigma(model1)
    (tmt.means <- tapply(cells, drug, mean))
    
    fishermatrix = data.frame(matrix(nrow=length(tmt.means),ncol=length(tmt.means)))
    
    if (blocking %in% c("completely")) {
      # Q1c - for first model
      (Fisher.LSD <- qt((1-(alpha/2)), dferror)*RMSE*sqrt(2/max(tmt.n)))
      
      plot(LSD.test(model1,"drug"))
      
      # Fisher=Fisher.LSD
    } else {
      # Q1c - for second model
      RMSE <- sigma(model2)
      
      (Fisher.LSD <- qt((1-(alpha/2)), model2$df.residual)*RMSE*sqrt(2/max(tmt.n)))
      
      # plot(LSD.test(model2))#,"cottonwgt"))
      plot(1,1,main="N/A")
      
    }
    
    
  })
  
  output$agri2 <- renderTable({
    
    alpha = input$alpha1
    
    drugframe =  filedefault()
    # drugframe = data.frame(drugframe)
    
    cells = as.numeric(as.matrix(t(drugframe)))
    drugnames = colnames(drugframe)#c("Control","Drug1","Drug2")
    n.experiments = nrow(drugframe)
    drug = factor(rep(drugnames,n.experiments))
    
    blocking = input$blocking
    
    n.controls=length(drugnames)
    
    # if (blocking %in% c("completely","random")) {
    model1 = lm(cells~drug)
    anovamodel1=anova(model1)
    pvalue1 = anovamodel1$`Pr(>F)`[1]
    # if pvalue is less than 0.05, then there is evidence to support the claim
    # that the control levels do produce a different output
    evidence1 = pvalue1<alpha
    
    
    # } else {
    expt=rep("Expt1",n.controls)
    for (i in 2:n.experiments){
      expt=c(expt,rep(paste0("Expt",i),n.controls))
    }
    expt = factor(expt)
    #expt = factor(c(rep("Expt1",n.controls),rep("Expt2",n.controls),rep("Expt3",n.controls),rep("Expt4",n.controls),rep("Expt5",n.controls),rep("Expt6",n.controls)))
    model2 = lm(cells~expt+drug); anova(model2)
    
    # }
    
    anovamodel2=anova(model2)
    pvalue2 = anovamodel2$`Pr(>F)`[1]
    # if pvalue is less than 0.05, then there is evidence to support the claim
    # that the control levels do produce a different output
    evidence2 = pvalue2<alpha
    
    treatment.groups = n.controls
    dferror = model1$df.residual
    tmt.n <- tapply(cells, drug, length)
    tmt.vars <- tapply(cells, drug, var)
    RMSE <- sigma(model1)
    (tmt.means <- tapply(cells, drug, mean))
    
    fishermatrix = data.frame(matrix(nrow=length(tmt.means),ncol=length(tmt.means)))
    
    if (blocking %in% c("completely")) {
      # Q1c - for first model
      (Fisher.LSD <- qt((1-(alpha/2)), dferror)*RMSE*sqrt(2/max(tmt.n)))
      
      texta = LSD.test(model1,"drug")
      finaltext = data.frame(texta$means)
      # Fisher=Fisher.LSD
    } else {
      # Q1c - for second model
      RMSE <- sigma(model2)
      
      # tmt.means
      (Fisher.LSD <- qt((1-(alpha/2)), model2$df.residual)*RMSE*sqrt(2/max(tmt.n)))
      
      # texta = LSD.test(model2,"cottonwgt")
      # # plot(LSD.test(model2))#,"cottonwgt"))
      
      finaltext = data.frame(c(""))
      colnames(finaltext)[1]="N/A"
    }
    
    
    finaltext
    
  })
  
  # output$distCreatet <- renderPlot({ 
  #   
  #   placelegend=input$placelegend
  #   data1 = filedefault()
  #   condition1=input$condition1
  #   whichfactor = split(colnames(data1),sapply(data1, function(x) paste(class(x), collapse=" ")))
  #   
  #   numericdata = data1[,whichfactor$numeric]
  #   boxplot(scale(numericdata,center=T,scale=T))
  #   
  #   
  # })
  
}

shinyApp(ui = ui, server = server)

