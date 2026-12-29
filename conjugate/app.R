#rm(list=ls())

# publishing
# https://statsandr.com/blog/how-to-publish-shiny-app-example-with-shinyapps-io/
# key step:
# Step 1: Open RStudio and create a new Shiny app from the top left corner with plus symbol

library(shiny)

ui <- fluidPage(
  
  titlePanel("Bayesian conjugates"),
  
  sidebarLayout(
    
    sidebarPanel(
      
      # fileInput("file1", "CSV file for what you believe the true NBA Fantasy rankings are. column 1: names of players (ranked order); column 2: team name; column 3: position; column 4: estimated fantasy points [default used if no rankings supplied]",multiple = FALSE,accept = c("text/csv","text/comma-separated-values,text/plain",".csv")),
      # selectInput("dist1", "Choose a distribution for the number of total socks:",
      #             list(`finite support` = list("binomial","uniform","hypergeometric"),
      #                  `infinite support` = list("geometric","logarithmic","negative binomial","Poisson")),
      #                  selected = "negative binomial"
      # ),
      selectInput("dist1", "Choose a prior and likelihood:",
                  #c("Binomial" = "rbinom", "Discrete uniform" = "rdunif","Geometric"="rgeom","Negative binomial"="rnbinom","Poisson"="rpois", "Beta" = rbeta, "Cauchy" = "rcauchy", "Chi-square" = "rchisq", "Exponential" = "rexp", "Gamma" = "rgamma", "Logistic" = "rlogis", "Lognormal" = "rlnorm", "Normal" = "rnorm", "Pareto" = "rpareto", "Uniform" = "runif", "Weibull" = "rweibull"),selected = "rnbinom"),
                  c("Binomial-Beta" = "binombeta", "Poisson-Gamma" = "poisgamma"),selected = "binombeta"),
      #"hypergeometric"="rhyper"
      # selectInput("tails", "Tails:",
      #             #c("Binomial" = "rbinom", "Discrete uniform" = "rdunif","Geometric"="rgeom","Negative binomial"="rnbinom","Poisson"="rpois", "Beta" = rbeta, "Cauchy" = "rcauchy", "Chi-square" = "rchisq", "Exponential" = "rexp", "Gamma" = "rgamma", "Logistic" = "rlogis", "Lognormal" = "rlnorm", "Normal" = "rnorm", "Pareto" = "rpareto", "Uniform" = "runif", "Weibull" = "rweibull"),selected = "rnbinom"),
      #             c("Both" = "both", "Lower" = "lower", "Upper" = "upper"),selected = "lower"),
      numericInput("a", "a", value = 1, min = -10^6, max = 10^6),
      numericInput("b", "b", value = 1, min = -10^6, max = 10^6),
      numericInput("y", "y", value = 3, min = -10^6, max = 10^6),
      numericInput("n", "n", value = 7, min = -10^6, max = 10^6),
      # numericInput("theta", "theta - for normal likelihood", value = 3, min = -10^6, max = 10^6),
      # numericInput("sigma", "sigma (not sigma^2) - for normal likelihood", value = 7, min = -10^6, max = 10^6),#numericInput("alpha1", "Significance level", value = 0.01, min = 0, max = 1)
      # numericInput("beta1", "First beta parameter for probability of finding a pair", value = 15, min = 0.001, max = 10^6),
      # numericInput("beta2", "Second beta parameter for probability of finding a pair", value = 2, min = 0.001, max = 10^6),
      # numericInput("rep1", "Number of replications", value = 2500, min = 0, max = 10^11)
      
    ),
    
    mainPanel(
      
      h3("Plot"),
      #textOutput("number1"),
      plotOutput(outputId = "distPlot"),
      h3("Explanation"),
      p("Note: Prior sample size is a+b in Binomial-Beta and b in Poisson-Gamma."),
      p("In Poisson-Gamma there are no 'failures', just prior sample size and new sample size."),
      p("In Binomial-Beta, y<=n, but in Poisson-Gamma y can be larger than n."),
      p("Note also:"),
      p("E[beta]=a/(a+b)"),
      p("E[gamma]=a/b"),
      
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
    
    dist1=input$dist1
    a=input$a
    b=input$b
    y=input$y
    n=input$n
    reps=10^5
    
    if (dist1=="binombeta") {
      newmean = (a+y)/(a+b+n)
      prior = rbeta(reps,a,b)
      posterior = rbeta(reps,a+y,b+n-y)
      plot(density(posterior),lwd=2,main=paste0("Binomial-Beta, mean = ",round(newmean,2)))
      lines(density(prior),col="grey",lty=2,lwd=1)
      abline(v=newmean,col="red",lty=2)
      legend("topleft",c("Posterior","Prior"),col=c("black","grey"),lty=c(1,2), lwd=c(1,2))
    } else if (dist1=="poisgamma") {
      # rgamma shape and rate seem correct (defaults)
      newmean = (a+y)/(b+n)
      prior = rgamma(reps,a,b)
      posterior = rgamma(reps,a+y,b+n)
      plot(density(posterior),lwd=2,main=paste0("Poisson-Gamma, mean = ",round(newmean,2)))
      lines(density(prior),col="grey",lty=2,lwd=1)
      abline(v=newmean,col="red",lty=2)
      legend("topleft",c("Posterior","Prior"),col=c("black","grey"),lty=c(1,2), lwd=c(1,2))
    }
    # else if (dist1=="normnorm") {
    #   mu=a
    #   tau=b
    #   theta=input$theta
    #   sigma=input$sigma
    #   mu2 = (y/sigma^2+mu/tau^2)/(n/sigma^2+1/tau^2)
    #   tau2 = 1/sqrt(n/sigma^2+1/tau^2)
    #   prior = rnorm(reps,mu,tau)
    #   posterior=rnorm(reps,mu2,tau2)
    #   plot(density(posterior),lwd=2,main=paste0("DOUBLE CHECK, mean = ",round(mu2,2)))
    #   lines(density(prior),col="grey",lty=2,lwd=1)
    #   abline(v=mu2,col="red",lty=2)
    #   legend("topleft",c("Posterior","Prior"),col=c("black","grey"),lty=c(1,2), lwd=c(1,2))
    # }
    
    # note: prior sample size is a+b in binombeta and b in poisgamma
    # in poisson-gamma there are no 'failures', just prior sample size and new sample size
    # y=sum(y_i)
    
    # in binombeta, y<=n, but in poisgamma y can be larger than n
    
    # note also:
    # E[beta]=a/(a+b)
    # E[gamma]=a/b
    
  })
  
}

shinyApp(ui = ui, server = server)

