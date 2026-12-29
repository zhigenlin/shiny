
# confidence interval in app given is mildly wider than in video
# which is potentially slightly worrying, but probably not because
# they use a look-up table
# https://www.youtube.com/watch?v=BRnToiWxLS0&ab_channel=statslectures

# test if p-value is consistent with conclusions of hyp test
# at least for the default case, it's quite accurate






# compare to power v1.2

# binomial test is done (I think); may be mistakes for delta != 0
# do the other two tests

# Note: for the second test, if n and m are not both large, then we have the Behrens-Fisher problem.
# (i.e. n and m have to be both large)

# add to this
# confidence intervals (including for binomal and one-sided)
# power function

#rm(list=ls())

# publishing
# https://statsandr.com/blog/how-to-publish-shiny-app-example-with-shinyapps-io/
# key step:
# Step 1: Open RStudio and create a new Shiny app from the top left corner with plus symbol

library(shiny)

ui <- fluidPage(
  
  titlePanel("Hypothesis tests for Difference Between Means"),
  
  sidebarLayout(
    
    sidebarPanel(
      
      #c(1.8,1.9,1.75,1.81,1.74,1.82)
      #c(1.61,1.79,1.78,1.83)
      
      # fileInput("file1", "CSV file for what you believe the true NBA Fantasy rankings are. column 1: names of players (ranked order); column 2: team name; column 3: position; column 4: estimated fantasy points [default used if no rankings supplied]",multiple = FALSE,accept = c("text/csv","text/comma-separated-values,text/plain",".csv")),
      # selectInput("dist1", "Choose a distribution for the number of total socks:",
      #             list(`finite support` = list("binomial","uniform","hypergeometric"),
      #                  `infinite support` = list("geometric","logarithmic","negative binomial","Poisson")),
      #                  selected = "negative binomial"
      # ),
      selectInput("dist1", "Choose a test:",
                  #c("Binomial" = "rbinom", "Discrete uniform" = "rdunif","Geometric"="rgeom","Negative binomial"="rnbinom","Poisson"="rpois", "Beta" = rbeta, "Cauchy" = "rcauchy", "Chi-square" = "rchisq", "Exponential" = "rexp", "Gamma" = "rgamma", "Logistic" = "rlogis", "Lognormal" = "rlnorm", "Normal" = "rnorm", "Pareto" = "rpareto", "Uniform" = "runif", "Weibull" = "rweibull"),selected = "rnbinom"),
                  c("Z-test for difference between two binomial proportions" = "rbinom", "Z-test for difference between two means with variances unknown" = "rnorm", "t-test for the difference between two normal means with variances unknown but equal (exact HT)" = "rnorm2"),selected = "rbinom"),
      #"hypergeometric"="rhyper"
      selectInput("tails", "Tails:",
                  #c("Binomial" = "rbinom", "Discrete uniform" = "rdunif","Geometric"="rgeom","Negative binomial"="rnbinom","Poisson"="rpois", "Beta" = rbeta, "Cauchy" = "rcauchy", "Chi-square" = "rchisq", "Exponential" = "rexp", "Gamma" = "rgamma", "Logistic" = "rlogis", "Lognormal" = "rlnorm", "Normal" = "rnorm", "Pareto" = "rpareto", "Uniform" = "runif", "Weibull" = "rweibull"),selected = "rnbinom"),
                  c("Both" = "both", "Lower" = "lower", "Upper" = "upper"),selected = "both"),
      numericInput("n1", "Number of values in sample 1 (large)", value = 100, min = -10^6, max = 10^6),
      numericInput("X", "Binomial X value (sample 1), or mean of sample for t- or Z-test", value = 63, min = -10^6, max = 10^6),
      numericInput("s1", "Standard deviation of sample 1 (unused for Binomial)", value = 2.9, min = -10^6, max = 10^6),
      numericInput("n2", "Number of values in sample 2 (large)", value = 200, min = -10^6, max = 10^6),
      numericInput("Y", "Binomial Y value (sample 2), or mean of sample for t- or Z-test", value = 102, min = -10^6, max = 10^6),
      numericInput("s2", "Standard deviation of sample 2 (unused for Binomial)", value = 2.9, min = -10^6, max = 10^6),
      # numericInput("n1", "Number of values in sample 1 (large)", value = 450, min = -10^6, max = 10^6),
      # numericInput("X", "Binomial X value (sample 1), or mean of sample for t- or Z-test", value = 12054, min = -10^6, max = 10^6),
      # numericInput("s1", "Standard deviation of sample 1 (unused for Binomial)", value = 1501, min = -10^6, max = 10^6),
      # numericInput("n2", "Number of values in sample 2 (large)", value = 875, min = -10^6, max = 10^6),
      # numericInput("Y", "Binomial Y value (sample 2), or mean of sample for t- or Z-test", value = 9043, min = -10^6, max = 10^6),
      # numericInput("s2", "Standard deviation of sample 2 (unused for Binomial)", value = 989, min = -10^6, max = 10^6),
      # Sydney $2000 more than people from Melbourne
      numericInput("h0", "Equality value (delta)", value = 0, min = -10^6, max = 10^6),
      numericInput("alpha1", "Significance level", value = 0.05, min = 0, max = 1),
      numericInput("power1", "Power level", value = 0.8, min = 0, max = 1),
      selectInput("pooling", "Pooling method for standard deviations (for power):",
                  #c("Binomial" = "rbinom", "Discrete uniform" = "rdunif","Geometric"="rgeom","Negative binomial"="rnbinom","Poisson"="rpois", "Beta" = rbeta, "Cauchy" = "rcauchy", "Chi-square" = "rchisq", "Exponential" = "rexp", "Gamma" = "rgamma", "Logistic" = "rlogis", "Lognormal" = "rlnorm", "Normal" = "rnorm", "Pareto" = "rpareto", "Uniform" = "runif", "Weibull" = "rweibull"),selected = "rnbinom"),
                  c("Sqrt of sum of squared standard deviations" = "sqrtsum", "Alternative" = "alternative"),selected = "sqrtsum"),
      numericInput("desiredpower", "Desired power", value = 0.8, min = 0, max = 1),
      # selectInput("sampletype", "Type of power test:",
      #             #c("Binomial" = "rbinom", "Discrete uniform" = "rdunif","Geometric"="rgeom","Negative binomial"="rnbinom","Poisson"="rpois", "Beta" = rbeta, "Cauchy" = "rcauchy", "Chi-square" = "rchisq", "Exponential" = "rexp", "Gamma" = "rgamma", "Logistic" = "rlogis", "Lognormal" = "rlnorm", "Normal" = "rnorm", "Pareto" = "rpareto", "Uniform" = "runif", "Weibull" = "rweibull"),selected = "rnbinom"),
      #             c("Two sample" = "two.sample", "MAYBENOT Paired" = "paired"),selected = "two.sample")
      # numericInput("beta1", "First beta parameter for probability of finding a pair", value = 15, min = 0.001, max = 10^6),
      # numericInput("beta2", "Second beta parameter for probability of finding a pair", value = 2, min = 0.001, max = 10^6),
      # numericInput("rep1", "Number of replications", value = 2500, min = 0, max = 10^11)
      
    ),
    
    mainPanel(
      
      #tableOutput("table1")
      #textOutput("number1")
      plotOutput(outputId = "distPlot")
      
    )
    
  )
)

server <- function(input, output) {
  
  # filedefault <- reactive({
  #   if (is.null(input$file1)) {
  #     V1=c("Nikola Jokic","Bradley Beal","Luka Doncic","Damian Lillard","James Harden","Karl-Anthony Towns","Giannis Antetokounmpo","De'Aaron Fox","Trae Young","Paul George","Stephen Curry","Jayson Tatum","Kevin Durant","Donovan Mitchell","Nikola Vucevic","Bam Adebayo","Fred VanVleet","Zion Williamson","Shai Gilgeous-Alexander","Julius Randle","Devin Booker","Joel Embiid","Jrue Holiday","LeBron James","Collin Sexton","Domantas Sabonis","Ben Simmons","LaMelo Ball","Jimmy Butler","Dejounte Murray","Ja Morant","Khris Middleton","Deandre Ayton","DeMar DeRozan","Rudy Gobert","Zach LaVine","Brandon Ingram","Chris Paul","Tobias Harris","CJ McCollum","Kyrie Irving","Christian Wood","Terry Rozier","Jaylen Brown","Michael Porter","Montrezl Harrell","Anthony Edwards","Russell Westbrook","Caris LeVert","Buddy Hield","Anthony Davis","Tyrese Haliburton","Spencer Dinwiddie","Darius Garland","Lonzo Ball","Jalen Suggs","Kyle Lowry","Andrew Wiggins","RJ Barrett","Jakob Poeltl","Malcolm Brogdon","Cade Cunningham","Jarrett Allen","Derrick White","Clint Capela","Draymond Green","Pascal Siakam","Norman Powell","OG Anunoby","Jerami Grant","Harrison Barnes","D'Angelo Russell","Jusuf Nurkic","Devonte' Graham","Dennis Schroder","Jalen Green","Kemba Walker","Mikal Bridges","Eric Bledsoe","Reggie Jackson","Bojan Bogdanovic","Killian Hayes","Marcus Smart","Richaun Holmes","Nickeil Alexander-Walker","Joe Harris","Mike Conley","Tim Hardaway","Thaddeus Young","Myles Turner","Wendell Carter","Evan Fournier","Kristaps Porzingis","Isaac Okoro","Joe Ingles","P.J.Washington","Isaiah Stewart","Ivica Zubac","Robert Williams III","Jonathan Isaac","Saddiq Bey","Chris Boucher","Monte Morris","John Collins","Kevin Porter","Jonas Valanciunas","Robert Covington","Keldon Johnson","Brook Lopez","Daniel Theis","Jaren Jackson","Patrick Williams","Malik Beasley","Bogdan Bogdanovic","Seth Curry","Kyle Kuzma","Miles Bridges","Rui Hachimura","Scottie Barnes","Donte DiVincenzo","T.J.Warren","Steven Adams","Jordan Clarkson","Darius Bazley","Tyler Herro","Duncan Robinson","Gordon Hayward","Dillon Brooks","Kelly Olynyk","Doug McDermott","Brandon Clarke","Markelle Fultz","Ricky Rubio","Klay Thompson","Isaiah Roby","Thomas Bryant","Marcus Morris Sr.","Marvin Bagley III","Lauri Markkanen","Mitchell Robinson","T.J.McConnell","John Wall","Dorian Finney-Smith","Mason Plumlee","Aaron Gordon","Luguentz Dort","Derrick Rose","Cole Anthony","Kevin Huerter","Goran Dragic","Royce O'Neale","Aleksej Pokusevski","Alperen Sengun","Danny Green","Jalen Brunson","Talen Horton-Tucker","Otto Porter","Kelly Oubre","Reggie Bullock","Kyle Anderson","Terrence Ross","Jae Crowder","Bryn Forbes","Coby White","Bobby Portis","Chuma Okeke","Gary Trent","Tomas Satoransky","Cedi Osman","Nicolas Batum","Terance Mann")
  #     V2=c("Den","Wsh","Dal","Por","Bkn","Min","Mil","Sac","Atl","LAC","GS","Bos","Bkn","Utah","Chi","Mia","Tor","NO","OKC","NY","Phx","Phi","Mil","LAL","Cle","Ind","Phi","Cha","Mia","SA","Mem","Mil","Phx","Chi","Utah","Chi","NO","Phx","Phi","Por","Bkn","Hou","Cha","Bos","Den","Wsh","Min","LAL","Ind","Sac","LAL","Sac","Wsh","Cle","Chi","Orl","Mia","GS","NY","SA","Ind","Det","Cle","SA","Atl","GS","Tor","Por","Tor","Det","Sac","Min","Por","NO","Bos","Hou","NY","Phx","Mem","LAC","Utah","Det","Bos","Sac","NO","Bkn","Utah","Dal","SA","Ind","Orl","NY","Dal","Cle","Utah","Cha","Det","LAC","Bos","Orl","Det","Tor","Den","Atl","Hou","NO","Por","SA","Mil","Hou","Mem","Chi","Min","Atl","Phi","Wsh","Cha","Wsh","Tor","Mil","Ind","Mem","Utah","OKC","Mia","Mia","Cha","Mem","Det","SA","Mem","Orl","Cle","GS","OKC","Wsh","LAC","Sac","Cle","NY","Ind","Hou","Dal","Cha","Den","OKC","NY","Orl","Atl","Tor","Utah","OKC","Hou","Phi","Dal","LAL","GS","Cha","Dal","Mem","Orl","Phx","SA","Chi","Mil","Orl","Tor","Chi","Cle","LAC","LAC")
  #     V3=c("C","SG","PG","PG","PG/SG","C","PF","PG","PG","SG/SF","PG","SF/PF","SF/PF","PG/SG","C","PF/C","PG/SG","PF","PG/SG","PF","PG/SG","C","PG/SG","PG/SF/PF","PG/SG","PF","PG","PG","SG/SF","PG/SG","PG","SG/SF","C","SG/SF","C","SG","SF/PF","PG","SF/PF","SG","PG/SG","PF/C","PG/SG","SG/SF","SF/PF","PF/C","SG/SF","PG","SG/SF","SG/SF","PF","PG/SG","PG/SG","PG/SG","PG","PG/SG","PG","SG/SF","SG/SF","C","PG/SG","PG","C","PG/SG","C","PF","PF","SG/SF","SF/PF","SF/PF","SF/PF","PG/SG","C","PG/SG","PG","SG","PG","SF","PG/SG","PG","SF/PF","PG","PG/SG","PF/C","SG","SG/SF","PG","SG/SF","SF/PF/C","PF/C","C","SG/SF","PF/C","SF","SG/SF/PF","PF","PF/C","C","PF/C","SF/PF","SF","PF/C","PG","PF","PG/SG","C","SF/PF","SF/PF","C","PF/C","PF","SF/PF","SG/SF","SG/SF","PG/SG","SF/PF","SF/PF","SF/PF","SF/PF","PG/SG","SF","C","SG","SF/PF","PG/SG","SG/SF","SF","SG/SF","PF/C","SF/PF","PF/C","PG","PG","SG","PF","C","SF/PF","PF","PF","C","PG","PG","SF/PF","C","PF","SG/SF","PG","PG","SG/SF","PG","SF/PF","PF","C","SG/SF","PG","SG/SF","SF","SF/PF","SG/SF","SF/PF","SG/SF","SF/PF","PG/SG","PG","PF","PF","SG/SF","PG/SG","SF","SG/SF","SF")
  #     V4=c("7126","6103","6036","6012","5996","5980","5929","5889","5755","5716","5691","5682","5619","5564","5559","5533","5531","5489","5406","5398","5359","5315","5284","5249","5216","5135","5132","5124","5122","5102","5089","5051","5020","5008","5007","5004","4991","4986","4928","4916","4908","4907","4888","4877","4855","4839","4831","4790","4757","4750","4722","4700","4687","4663","4640","4607","4601","4557","4535","4509","4502","4485","4475","4467","4466","4438","4431","4419","4355","4338","4316","4315","4293","4279","4273","4272","4271","4247","4223","4119","4100","4099","4085","4084","4083","4074","4072","4072","4054","4049","4048","4047","4046","4036","4030","4020","4015","3999","3998","3961","3925","3925","3922","3918","3910","3908","3906","3886","3869","3856","3854","3836","3829","3824","3820","3815","3793","3754","3747","3723","3707","3697","3678","3677","3676","3665","3644","3636","3628","3611","3572","3568","3543","3537","3528","3520","3509","3495","3444","3439","3437","3429","3422","3420","3413","3413","3384","3362","3348","3342","3315","3309","3296","3294","3273","3262","3260","3259","3259","3258","3253","3235","3216","3210","3195","3194","3172","3151","3142","3122","3122")
  #     data.frame(V1,V2,V3,V4)
  #   } else {
  #     read.csv(input$file1$datapath,header=F)
  #   }
  # })
  
  #output$table1 <- renderText({ 
  output$distPlot <- renderPlot({
    
    #n.socks.simulator = match.fun(input$dist1)
    
    # `finite support` = list("binomial","uniform","hypergeometric")
    n1 <- input$n1
    s1 = input$s1
    
    n2 <- input$n2
    s2 = input$s2 # standard dev
    X = input$X
    
    # First test
    # H0: p-q=delta
    # H1: p-q!=delta
    
    # 
    # #set.seed(1)
    # #if(input$dist1 %in% c("rpois","rgeom")) {
    # if(input$dist1 %in% c("rpois","rgeom","rexp")) {
    #   set = n.socks.simulator(replications,n1)#,s1)
    # } else {
    #   set = n.socks.simulator(replications,n1,s1)
    # }
    alpha = input$alpha1
    dist1 = input$dist1
    Y = input$Y
    h0 = input$h0
    p.hat = X/n1
    q.hat = Y/n2
    tails = input$tails
    
    # =========================================
    # Test statistic
    # =========================================
    if (dist1=="rnorm") {
      teststat = (X-Y-h0)/sqrt(s1^2/n1+s2^2/n2)
    } else if (dist1 == "rbinom") {
      #teststat = (p.hat-h0)/sqrt(h0*(1-h0)/n1)
      p.tilde = (X+Y)/(n1+n2)
      teststat = ifelse(h0==0,(p.hat-q.hat-h0)/sqrt((p.tilde)*(1-p.tilde)*(1/n1+1/n2)),(p.hat-q.hat-h0)/sqrt((p.hat)*(1-p.hat)/n1+(q.hat)*(1-q.hat)/n2))
      #teststat = (p.hat-q.hat-h0)/sqrt((p.hat)*(1-p.hat)/n1+(q.hat)*(1-q.hat)/n2)
    } else if (dist1 == "rnorm2") {
      # Commented out part is t-test for difference between two normal means with variances unknown but equal
      pooled.sample.var = ((n1-1)*s1^2+(n2-1)*s2^2)/(n1+n2-2)
      teststat = (X-Y-h0)/sqrt((pooled.sample.var)*(1/n1+1/n2))
    }
    
    
    
    # crit = c(quantile(set,alpha/2),quantile(set,1-alpha/2))
    # hist(set,main=paste0("Estimated mean is ",round(mean(set))," and sd is ",round(sd(set)),"."),xlab=paste0("95% interval is [",round(crit[1]),",",round(crit[2]),"]. Variance is ",round(var(set)),"."))#,breaks="FD")
    # abline(v=mean(set),lwd=2,col='red')
    set1 = rnorm(50000)
    
    #variable = ifelse(dist1=="rnorm","mean","p")
    if (dist1 %in% c("rnorm2","rnorm")) {variable="mean"} else {variable="p"}
    
    # =========================================
    # Critical value given tails
    # =========================================
    if (tails=="both"){
      test = paste0(variable," != ",h0)
      #criticalvalue = ifelse(dist1=="rnorm",qt((1-(alpha/2)),n1-1),qt((1-(alpha/2)))) # or abs(qt(alpha/2))
      if (dist1=="rnorm") {
        #criticalvalue = qt((1-(alpha/2)),n1-1)
        criticalvalue = qt((1-(alpha/2)),n1+n2-2)
      } else if (dist1 == "rbinom") {
        criticalvalue = qnorm((1-(alpha/2)))
      } else if (dist1 == "rnorm2") {
        criticalvalue = qt((1-(alpha/2)),n1+n2-2)
      }
      criticalregion = c(-1,1)*criticalvalue
      p.value = 2*(1-pt(abs(teststat),n1+n2-2)) # I think this is correct for two-sided; the one-sided ones should be correct
    } else if (tails=="lower") {
      test = paste0(variable," < ",h0)
      #criticalvalue = ifelse(dist1=="rnorm",qt((1-(alpha)),n1-1),qt((1-(alpha))))
      if (dist1=="rnorm") {
        #criticalvalue = qt((1-(alpha/2)),n1-1)
        criticalvalue = qt((1-(alpha/2)),n1+n2-2)
      } else if (dist1 == "rbinom") {
        criticalvalue = qnorm((1-(alpha)))
      } else if (dist1 == "rnorm2") {
        criticalvalue = qt((1-(alpha)),n1+n2-2)
      }
      criticalregion = -1*criticalvalue
      p.value = (1-pt(abs(teststat),n1+n2-2))
    } else {
      test = paste0(variable," > ",h0)
      #criticalvalue = ifelse(dist1=="rnorm",qt((1-(alpha)),n1-1),qt((1-(alpha))))
      if (dist1=="rnorm") {
        #criticalvalue = qt((1-(alpha/2)),n1-1)
        criticalvalue = qt((1-(alpha/2)),n1+n2-2)
      } else if (dist1 == "rbinom") {
        criticalvalue = qnorm((1-(alpha/2)))
      } else if (dist1 == "rnorm2") {
        criticalvalue = qt((1-(alpha/2)),n1+n2-2)
      }
      criticalregion = criticalvalue
      p.value = (1-pt(abs(teststat),n1+n2-2))
    }
    
    # =========================================
    # Decision rule
    # =========================================
    if (abs(teststat)<=criticalvalue) {
      decision=paste0("Do not reject null hypothesis as |",round(teststat,3),"| <= ",round(criticalvalue,3))
    } else{
      decision=paste0("Reject null hypothesis as |",round(teststat,3),"| > ",round(criticalvalue,3))
    }
    
    # =========================================
    # Power
    # =========================================
    power1 = input$power1
    
    pooledsdtest = input$pooling
    
    s1=input$s1
    s2=input$s2
    
    if (dist1 %in% c("rnorm2","rnorm")) {
      # normal case
      if (pooledsdtest=="sqrtsum"){
        pooledsd = sqrt((s1^2+s2^2)/2)
        effectsize = (X-Y)/pooledsd
        #effectsize = abs(mu_1-mu_2)/sigma
      } else if (pooledsdtest=="alternative") {
        pooledsd = sqrt((s1^2+s2^2)/2)
        effectsize = (X-Y)/pooledsd
        #effectsize = abs(mu_1-mu_2)/sigma
      }
    } else {
      # binomial case
      if (pooledsdtest=="sqrtsum"){
        #(n1*X/n1-n2*Y/n2)/sqrt((1/2)*(X*(1-X/n1)+Y*(1-Y/n2)))
        pooledsd = sqrt((1/2)*(X*(1-X/n1)+Y*(1-Y/n2)))
        effectsize = (X-Y)/pooledsd
        #effectsize = abs(p1-p2)/sqrt((p)*(1-p))
      } else if (pooledsdtest=="alternative") {
        pooledsd = sqrt(((n1-1)*s1^2+(n2-1)*s2^2)/(n1+n2-2))
        effectsize = (X-Y)/pooledsd
        #effectsize = abs(p1-p2)/sqrt((p)*(1-p))
        # np cancels out n and p=X/n (tick)
      }
    }
    
    # =========================================
    # Power: from one sample code
    # =========================================
    #library("pwr")
    desiredpower = input$desiredpower
    #sampletype=input$sampletype
    sampletype="two.sample"
    sides = ifelse(tails=="both","two.sided","one.sided")
    
    if (dist1 %in% c("rnorm","rnorm2")) {
      mean.t = input$Y
      mean.t2 = input$X
      sd.t = pooledsd #input$s1
      delta1 = abs(mean.t2-mean.t) # abs?
      #powerfn = power.t.test(n=n1,delta=delta1,sd=sd.t,sig.level=alpha,type=sampletype,alternative=sides)
      powerfn2 = power.t.test(delta=delta1,sd=sd.t,sig.level=alpha,power=desiredpower,type=sampletype,alternative=sides)
    } else if (dist1=="rbinom") {
      if (tails=="both") {
        sided="two.sided"
      } else if (tails=="upper") {
        sided="greater"
      } else {
        sided="less"
      }
      #effectsize = ES.h(p.hat,h0)
      #effectsize = ES.h(h0,p.hat)
      #powerfn = pwr.p.test(h = effectsize, n = n1, sig.level = alpha, alternative = sided)
      #powerfn2 = pwr.p.test(h = effectsize, sig.level = alpha, power = desiredpower, alternative = sided)
      #power2 = mean(c(1 - pbinom((qbinom((1-alpha), n1, h0)), n1, p.hat),1 - pbinom((qbinom((1-alpha), n1, h0)-1), n1, p.hat)))
      X1 = input$X
      n1 = input$n1
      Y1 = input$Y
      n2 = input$n2
      powerfn2 = power.prop.test(p1 = X1/n1, p2 = Y1/n2, sig.level = alpha, power = desiredpower, alternative = sides)
    }
    
    
    
    #https://www.youtube.com/watch?v=7xghHcmQC50&ab_channel=EdBoone
    #power.t.test(n=12,delta=0.23,sd=1.32,sig.level=0.01,type="one.sample",alternative="one.sided")
    #power.t.test(delta=0.23,sd=1.32,sig.level=0.01,power=0.8,type="one.sample",alternative="one.sided")
    
    # pwr.p.test(h = effectsize, n = n1, sig.level = alpha, alternative = sided)
    # pwr.p.test(h = effectsize, sig.level = alpha, power = desiredpower, alternative = sided)
    
    #1 - pbinom(qbinom(.95, 64, .5), 64, .6)
    #https://stats.stackexchange.com/questions/485577/power-analysis-for-binomial-test
    #https://stats.stackexchange.com/questions/38439/power-analysis-for-binomial-data-when-the-null-hypothesis-is-that-p-0
    # alpha=0.05;n1=64; h0=0.5
    # 1 - pbinom(qbinom((1-alpha), n1, h0), n1, .6)
    # sum(dbinom((qbinom((1-alpha), n1, h0)+1):n1, n1, 0.6))
    # 
    # 1 - pbinom((qbinom((1-alpha), n1, h0)-1), n1, .6)
    # sum(dbinom(qbinom((1-alpha), n1, h0):n1, n1, 0.6))
    
    # =========================================
    # these next few bits are for confidence intervals (optional)
    # for conf ints
    # if ((dist1=="rbinom")) {
    #   sqrtterm=(-4*n1*p.hat^2*criticalvalue^2+4*n1*p.hat*criticalvalue^2+criticalvalue^4)^(1/2)
    # }
    
    # n1 == n
    # note critical value is dynamic from the statements above
    # i.e. it's sometimes z_alpha and sometimes z_{alpha/2}
    if ((dist1 %in% c("rnorm","rnorm2"))&(tails=="both")) {
      ci=c((X-Y)-criticalvalue*sqrt((s1)^2/n1+(s2)^2/n2),(X-Y)+criticalvalue*sqrt((s1)^2/n1+(s2)^2/n2))
    } else if ((dist1 %in% c("rnorm","rnorm2"))&(tails=="upper")) {
      ci=c((X-Y)-criticalvalue*sqrt((s1)^2/n1+(s2)^2/n2),(X-Y)-criticalvalue*sqrt((s1)^2/n1+(s2)^2/n2)+100000)
    } else if ((dist1 %in% c("rnorm","rnorm2"))&(tails=="lower")) {
      ci=c((X-Y)+criticalvalue*sqrt((s1)^2/n1+(s2)^2/n2)-100000,(X-Y)+criticalvalue*sqrt((s1)^2/n1+(s2)^2/n2))
    } else if ((dist1=="rbinom")&(tails=="both")) {
      ci=c((p.hat-q.hat)-criticalvalue*sqrt((p.hat)*(1-p.hat)/n1+(q.hat)*(1-q.hat)/n2),(p.hat-q.hat)+criticalvalue*sqrt((p.hat)*(1-p.hat)/n1+(q.hat)*(1-q.hat)/n2))
    } else if ((dist1=="rbinom")&(tails=="upper")) {
      ci=c((p.hat-q.hat)+criticalvalue*sqrt((p.hat)*(1-p.hat)/n1+(q.hat)*(1-q.hat)/n2),(p.hat-q.hat)+criticalvalue*sqrt((p.hat)*(1-p.hat)/n1+(q.hat)*(1-q.hat)/n2)+100000)
    } else if ((dist1=="rbinom")&(tails=="lower")) {
      ci=c((p.hat-q.hat)-criticalvalue*sqrt((p.hat)*(1-p.hat)/n1+(q.hat)*(1-q.hat)/n2)-100000,(p.hat-q.hat)-criticalvalue*sqrt((p.hat)*(1-p.hat)/n1+(q.hat)*(1-q.hat)/n2))
    }
    
    if (abs(ci[1])>50000) {
      ci1=round(ci[1])
    } else {
      ci1=round(ci[1],4)
    }
    
    if (abs(ci[2])>50000) {
      ci2=round(ci[2])
    } else {
      ci2=round(ci[2],4)
    }
    
    # if (dist1 %in% c("rnorm","rnorm2")) {
    #   #plot(density(set1),main=c(decision,paste0("Power = ",round((powerfn$power)*100,2),"%; Sample size required for ",round(desiredpower*100), "% Power: ",ceiling(powerfn2$n))),xlab=c(paste0("Alternative hypothesis: ",test, ", p-value: ",round(p.value,4)),paste0(((1-alpha)*100),"% CI: [",ci1,",",ci2,"]"," may not be accurate for one-sided, large numbers proxy for inf")))#,xlab=paste0("Note: large numbers proxy for -inf or +inf"))
    #   plot(density(set1),main=c(decision,paste0("Sample size required for ",round(desiredpower*100), "% Power: ",ceiling(powerfn2$n))),xlab=c(paste0("Alternative hypothesis: ",test, ", p-value: ",round(p.value,4)),paste0(((1-alpha)*100),"% CI: [",ci1,",",ci2,"]"," may not be accurate for one-sided, large numbers proxy for inf")))#,xlab=paste0("Note: large numbers proxy for -inf or +inf"))
    # } else if (dist1=="rbinom") {
    #   plot(density(set1),main=c(decision,paste0("UNSURE Sample size required for ",round(desiredpower*100), "% Power: ",ceiling(powerfn2$n))),xlab=c(paste0("Alternative hypothesis: ",test, ", p-value: ",round(p.value,4)),paste0(((1-alpha)*100),"% CI: [",ci1,",",ci2,"]"," may not be accurate for one-sided, large numbers proxy for inf")))#,ylab=paste0("Note: large numbers proxy for -inf or +inf"))
    #   #veryapproxpower = mean(c(powerfn$power,power2))
    #   #plot(density(set1),main=decision,ylab=paste0("Power very approx ",round((veryapproxpower)*100,2),"%; Sample size required for ",round(desiredpower*100), "% Power: ",ceiling(powerfn2$n)),xlab=c(paste0("Alternative hypothesis: ",test, ", p-value: ",round(p.value,4)),paste0(((1-alpha)*100),"% CI: [",ci1,",",ci2,"]"," may not be accurate for one-sided, large numbers proxy for inf")))#,xlab=paste0("Note: large numbers proxy for -inf or +inf"))
    # }
    
    # Code if you want p-value and CI
    #plot(density(set1),main=decision,xlab=c(paste0("Alternative hypothesis: ",test, ", p-value: ",round(p.value,4)),paste0(((1-alpha)*100),"% CI: [",ci1,",",ci2,"]"," may not be accurate for one-sided, large numbers proxy for inf")))#,ylab=paste0("Note: large numbers proxy for -inf or +inf"))
    #plot(density(set1),main=decision,xlab=c(paste0("Alternative hypothesis: ",test, ", p-value: ",round(p.value,4)),paste0(((1-alpha)*100))),ylab=round(n1+n2-2))
    #plot(density(set1),main=decision)
    plot(density(set1),main=c(decision),ylab=paste0("Sample size required for ",round(desiredpower*100), "% Power: ",ceiling(powerfn2$n)),xlab=paste0(((1-alpha)*100),"% CI: [",ci1,",",ci2,"]",", p-value: ",round(p.value,4)))
    #ylab=c(paste0("Alternative hypothesis: ",test, ", p-value: ",round(p.value,4)))
    
    # Code if you just want p-value only
    #plot(density(set1),main=c(decision),xlab=c(paste0("Alternative hypothesis: ",test, ", p-value: ",round(p.value,4))))
    #xlab=c(paste0("Alternative hypothesis: ",test, ", p-value: ",round(p.value,4)),paste0(((1-alpha)*100),"% CI: [",ci1,",",ci2,"]"," may not be accurate for one-sided, large numbers proxy for inf")))#,xlab=paste0("Note: large numbers proxy for -inf or +inf"))
    abline(v=criticalregion,lwd=2,col='red')
    abline(v=teststat,lwd=2,col='blue')
    legend("topleft",c("Critical value","Test statistic"),col=c("red","blue"), lwd=2)
  })
  
}

shinyApp(ui = ui, server = server)

