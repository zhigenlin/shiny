library(shiny)

replications <- 100000
alpha <- 0.05

# Samplers that base R doesn't provide --------------------------------------

# Whole numbers from a to b, equally likely
rdunif <- function(n, a, b) a - 1 + sample.int(b - a + 1, n, replace = TRUE)

# Pareto type II (Lomax), which starts at 0.
# For the classic Pareto, which starts at m, use: m * (1 - runif(n))^(-1 / a)
rpareto <- function(n, a, m) m * ((1 - runif(n))^(-1 / a) - 1)

# One entry per distribution -------------------------------------------------
# params: label = default value, in the order the sampler expects them
# valid:  returns TRUE when the parameters are allowed
# rule:   message shown when they aren't

dist <- function(label, fun, params, valid, rule) {
  list(label = label, fun = fun, params = params, valid = valid, rule = rule)
}

is_whole <- function(x) x == round(x)

dists <- list(
  binom = dist(
    "Binomial", rbinom,
    c("Number of trials" = 5, "Probability of success" = 0.13),
    function(size, p) size >= 0 && is_whole(size) && p >= 0 && p <= 1,
    "Trials must be a whole number of 0 or more, and the probability must be between 0 and 1."
  ),
  dunif = dist(
    "Discrete uniform", rdunif,
    c("Minimum" = 1, "Maximum" = 6),
    function(a, b) is_whole(a) && is_whole(b) && a <= b && (b - a) <= 1e9,
    "Both values must be whole numbers, the minimum can't be above the maximum, and they can be at most 1 billion apart."
  ),
  geom = dist(
    "Geometric", rgeom,
    c("Probability of success" = 0.13),
    function(p) p > 0 && p <= 1,
    "The probability must be above 0 and at most 1."
  ),
  nbinom = dist(
    "Negative binomial", rnbinom,
    c("Number of successes (size)" = 5, "Probability of success" = 0.13),
    function(size, p) size > 0 && p > 0 && p <= 1,
    "Size must be above 0, and the probability must be above 0 and at most 1."
  ),
  pois = dist(
    "Poisson", rpois,
    c("Mean (lambda)" = 5),
    function(lambda) lambda >= 0,
    "The mean must be 0 or more."
  ),
  beta = dist(
    "Beta", rbeta,
    c("Shape 1 (alpha)" = 5, "Shape 2 (beta)" = 0.13),
    function(a, b) a > 0 && b > 0,
    "Both shapes must be above 0."
  ),
  cauchy = dist(
    "Cauchy", rcauchy,
    c("Location" = 5, "Scale" = 0.13),
    function(location, scale) scale > 0,
    "Scale must be above 0."
  ),
  chisq = dist(
    "Chi-square", rchisq,
    c("Degrees of freedom" = 5),
    function(df) df > 0,
    "Degrees of freedom must be above 0."
  ),
  exp = dist(
    "Exponential", rexp,
    c("Rate" = 5),
    function(rate) rate > 0,
    "Rate must be above 0."
  ),
  gamma = dist(
    "Gamma", rgamma,
    c("Shape" = 5, "Rate" = 0.13),
    function(shape, rate) shape > 0 && rate > 0,
    "Shape and rate must both be above 0."
  ),
  logis = dist(
    "Logistic", rlogis,
    c("Location" = 5, "Scale" = 0.13),
    function(location, scale) scale > 0,
    "Scale must be above 0."
  ),
  lnorm = dist(
    "Lognormal", rlnorm,
    c("Mean of the log" = 5, "SD of the log" = 0.13),
    function(meanlog, sdlog) sdlog > 0,
    "The SD must be above 0."
  ),
  norm = dist(
    "Normal", rnorm,
    c("Mean" = 5, "SD" = 0.13),
    function(mean, sd) sd > 0,
    "The SD must be above 0."
  ),
  pareto = dist(
    "Pareto", rpareto,
    c("Shape" = 5, "Scale" = 0.13),
    function(a, m) a > 0 && m > 0,
    "Shape and scale must both be above 0."
  ),
  unif = dist(
    "Uniform", runif,
    c("Minimum" = 0, "Maximum" = 1),
    function(a, b) a < b,
    "The minimum must be below the maximum."
  ),
  weibull = dist(
    "Weibull", rweibull,
    c("Shape" = 5, "Scale" = 0.13),
    function(shape, scale) shape > 0 && scale > 0,
    "Shape and scale must both be above 0."
  )
)

dist_choices <- setNames(
  names(dists),
  vapply(dists, function(d) d$label, character(1), USE.NAMES = FALSE)
)

# App ------------------------------------------------------------------------

ui <- fluidPage(
  titlePanel("Distribution Explorer"),
  sidebarLayout(
    sidebarPanel(
      selectInput("dist1", "Choose a distribution:",
                  choices = dist_choices, selected = "nbinom"),
      uiOutput("params")
    ),
    mainPanel(
      plotOutput("distPlot")
    )
  )
)

server <- function(input, output, session) {

  # Each distribution gets its own input ids (e.g. "norm_1", "norm_2"), so one
  # distribution's values are never passed to another when you switch.
  param_id <- function(i) paste0(input$dist1, "_", i)

  output$params <- renderUI({
    params <- dists[[input$dist1]]$params
    tagList(lapply(seq_along(params), function(i) {
      numericInput(param_id(i), names(params)[i], value = params[[i]])
    }))
  })

  output$distPlot <- renderPlot({
    d <- dists[[input$dist1]]

    # Wait until every box for this distribution exists and has a number in it
    params <- lapply(seq_along(d$params), function(i) req(input[[param_id(i)]]))

    validate(need(all(vapply(params, is.finite, logical(1))),
                  "Enter finite numbers for all parameters."))

    validate(need(do.call(d$valid, params), d$rule))

    x <- do.call(d$fun, c(list(replications), params))

    validate(need(all(is.finite(x)),
                  "These parameters give values too large to plot."))

    crit <- signif(quantile(x, c(alpha / 2, 1 - alpha / 2)), 3)

    hist(
      x,
      main = paste0("Estimated mean is ", signif(mean(x), 3),
                    " and sd is ", signif(sd(x), 3), "."),
      xlab = paste0(100 * (1 - alpha), "% interval is [", crit[1], ", ", crit[2],
                    "]. Variance is ", signif(var(x), 3), ".")
    )
    abline(v = mean(x), lwd = 2, col = "red")
  })
}

shinyApp(ui = ui, server = server)