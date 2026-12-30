# publishing
# https://statsandr.com/blog/how-to-publish-shiny-app-example-with-shinyapps-io/
# key step:
# Step 1: Open RStudio and create a new Shiny app from the top left corner with plus symbol

library(shiny)

ui <- fluidPage(
  titlePanel("Hypothesis test for Difference Between BINOMIAL Means"),

  sidebarLayout(
    sidebarPanel(
      selectInput(
        "tails", "Tails:",
        choices = c("Both" = "both", "Lower" = "lower", "Upper" = "upper"),
        selected = "both"
      ),
      textInput("first", "First sample (comma-separated 0s and 1s)", "0,0,0,0,0,1,0,0,0,1"),
      textInput("second", "Second sample (comma-separated 0s and 1s)", "1,1,0,0,0,1,0,0,0,1"),
      numericInput("a1", "Beta prior X parameter 1 (a)", value = 1, min = 0, max = 10^6, step = 0.5),
      numericInput("b1", "Beta prior X parameter 2 (b)", value = 1, min = 0, max = 10^6, step = 0.5),
      numericInput("a2", "Beta prior Y parameter 1 (a)", value = 1, min = 0, max = 10^6, step = 0.5),
      numericInput("b2", "Beta prior Y parameter 2 (b)", value = 1, min = 0, max = 10^6, step = 0.5),
      numericInput("reps", "Replications", value = 10^5, min = 1000, max = 10^6, step = 1000),
      numericInput("h0", "Equality value (delta)", value = 0, min = -1, max = 1, step = 0.05),
      numericInput("alpha1", "Significance level", value = 0.05, min = 0, max = 1, step = 0.01),
      numericInput("desiredpower", "Desired power", value = 0.8, min = 0, max = 1, step = 0.05)
    ),

    mainPanel(
      plotOutput(outputId = "distPlot", height = "460px")
    )
  )
)

server <- function(input, output) {

  parse_binary_sample <- function(txt, label) {
    validate(
      need(!is.null(txt) && nzchar(trimws(txt)), paste(label, "cannot be empty."))
    )
    tokens <- trimws(strsplit(txt, ",")[[1]])
    tokens <- tokens[nzchar(tokens)]
    validate(
      need(length(tokens) >= 2, paste(label, "must contain at least 2 values (0 or 1)."))
    )
    vals <- suppressWarnings(as.numeric(tokens))
    validate(
      need(
        !anyNA(vals) && all(vals %in% c(0, 1)),
        paste(label, "must contain only 0s and 1s separated by commas.")
      )
    )
    vals
  }

  fmt_bound <- function(x, digits = 4) {
    if (is.infinite(x)) {
      if (x > 0) "Inf" else "-Inf"
    } else {
      val <- round(x, digits)
      if (val == 0) val <- 0
      sprintf(paste0("%.", digits, "f"), val)
    }
  }

  output$distPlot <- renderPlot({
    Xvalues <- parse_binary_sample(input$first, "First sample")
    Yvalues <- parse_binary_sample(input$second, "Second sample")

    alpha <- input$alpha1
    desiredpower <- input$desiredpower
    h0 <- input$h0
    tails <- input$tails
    a1 <- input$a1
    b1 <- input$b1
    a2 <- input$a2
    b2 <- input$b2
    reps <- input$reps

    # Guard against out-of-range values typed manually into numericInput
    validate(
      need(is.finite(alpha) && alpha > 0 && alpha < 1, "Significance level must be strictly between 0 and 1."),
      need(is.finite(desiredpower) && desiredpower > 0 && desiredpower < 1, "Desired power must be strictly between 0 and 1."),
      need(is.finite(h0) && h0 >= -1 && h0 <= 1, "Equality value (delta) must be between -1 and 1."),
      need(
        is.finite(a1) && a1 > 0 && is.finite(b1) && b1 > 0 &&
          is.finite(a2) && a2 > 0 && is.finite(b2) && b2 > 0,
        "Beta prior parameters (a1, b1, a2, b2) must all be strictly positive (> 0)."
      ),
      need(is.finite(reps) && reps >= 1000 && reps <= 10^6, "Replications must be between 1,000 and 1,000,000.")
    )
    reps <- as.integer(round(reps))

    n1 <- length(Xvalues)
    n2 <- length(Yvalues)
    X <- sum(Xvalues)
    Y <- sum(Yvalues)
    p.hat <- X / n1
    q.hat <- Y / n2
    diff_hat <- p.hat - q.hat

    # =========================================
    # Frequentist two-proportion z-test
    # H0: p1 - p2 = delta
    # =========================================
    se_ci <- sqrt(p.hat * (1 - p.hat) / n1 + q.hat * (1 - q.hat) / n2)

    if (h0 == 0) {
      p.tilde <- (X + Y) / (n1 + n2)
      se_test <- sqrt(p.tilde * (1 - p.tilde) * (1 / n1 + 1 / n2))
    } else {
      se_test <- se_ci
    }

    validate(
      need(
        se_test > 0,
        "Standard error is 0 (no variance in the samples). Add variation to compute the test statistic."
      )
    )

    teststat <- (diff_hat - h0) / se_test

    # =========================================
    # Critical value, p-value, decision, and CI
    # =========================================
    if (tails == "both") {
      test <- paste0("p1 - p2 != ", h0)
      criticalvalue <- qnorm(1 - alpha / 2)
      criticalregion <- c(-criticalvalue, criticalvalue)
      p.value <- 2 * pnorm(-abs(teststat))
      decision <- if (abs(teststat) > criticalvalue) {
        paste0("Reject H0 as |", round(teststat, 3), "| > ", round(criticalvalue, 3))
      } else {
        paste0("Do not reject H0 as |", round(teststat, 3), "| <= ", round(criticalvalue, 3))
      }
      ci <- c(diff_hat - criticalvalue * se_ci, diff_hat + criticalvalue * se_ci)
      sides <- "two.sided"
    } else if (tails == "lower") {
      test <- paste0("p1 - p2 < ", h0)
      criticalvalue <- qnorm(1 - alpha)
      criticalregion <- -criticalvalue
      p.value <- pnorm(teststat)
      decision <- if (teststat < criticalregion) {
        paste0("Reject H0 as ", round(teststat, 3), " < ", round(criticalregion, 3))
      } else {
        paste0("Do not reject H0 as ", round(teststat, 3), " >= ", round(criticalregion, 3))
      }
      ci <- c(-Inf, diff_hat + criticalvalue * se_ci)
      sides <- "one.sided"
    } else {
      test <- paste0("p1 - p2 > ", h0)
      criticalvalue <- qnorm(1 - alpha)
      criticalregion <- criticalvalue
      p.value <- pnorm(teststat, lower.tail = FALSE)
      decision <- if (teststat > criticalregion) {
        paste0("Reject H0 as ", round(teststat, 3), " > ", round(criticalregion, 3))
      } else {
        paste0("Do not reject H0 as ", round(teststat, 3), " <= ", round(criticalregion, 3))
      }
      ci <- c(diff_hat - criticalvalue * se_ci, Inf)
      sides <- "one.sided"
    }

    # =========================================
    # Power / sample size calculation
    # =========================================
    # Treats the observed proportions as the true ones
    effect <- diff_hat - h0
    power_label <- paste0("Sample size per group for ", round(desiredpower * 100), "% power: ")

    if (abs(effect) < 1e-9) {
      power_text <- paste0(power_label, "N/A (observed difference equals delta)")
    } else if ((tails == "upper" && effect < 0) || (tails == "lower" && effect > 0)) {
      power_text <- paste0(power_label, "N/A (observed difference is in the opposite direction to H1)")
    } else {
      if (h0 == 0) {
        n_needed <- tryCatch(
          power.prop.test(
            p1 = p.hat,
            p2 = q.hat,
            sig.level = alpha,
            power = desiredpower,
            alternative = sides
          )$n,
          error = function(e) NA_real_
        )
      } else {
        # power.prop.test() only covers delta = 0, so use the unpooled z-test formula
        z_sum <- criticalvalue + qnorm(desiredpower)
        var_sum <- p.hat * (1 - p.hat) + q.hat * (1 - q.hat)
        n_needed <- if (z_sum > 0) z_sum^2 * var_sum / effect^2 else NA_real_
      }
      power_text <- paste0(power_label, if (is.finite(n_needed)) ceiling(n_needed) else "N/A")
    }

    # =========================================
    # Bayesian Beta-Binomial posterior & predictive CIs
    # =========================================
    newa1 <- a1 + X
    newb1 <- b1 + n1 - X
    newa2 <- a2 + Y
    newb2 <- b2 + n2 - Y

    newtheta1 <- rbeta(reps, newa1, newb1)
    newtheta2 <- rbeta(reps, newa2, newb2)
    Delta_theta <- newtheta1 - newtheta2

    newy1 <- rbinom(reps, n1, newtheta1)
    newy2 <- rbinom(reps, n2, newtheta2)
    Delta_y <- newy1 - newy2

    if (tails == "both") {
      bi <- quantile(Delta_theta, c(alpha / 2, 1 - alpha / 2), names = FALSE)
      yi <- quantile(Delta_y, c(alpha / 2, 1 - alpha / 2), names = FALSE)
    } else if (tails == "lower") {
      bi <- c(-1, quantile(Delta_theta, 1 - alpha, names = FALSE))
      yi <- c(-n2, quantile(Delta_y, 1 - alpha, names = FALSE))
    } else {
      bi <- c(quantile(Delta_theta, alpha, names = FALSE), 1)
      yi <- c(quantile(Delta_y, alpha, names = FALSE), n1)
    }

    # =========================================
    # Plotting
    # =========================================
    x_max <- max(4, abs(criticalregion), abs(teststat)) * 1.15
    x_grid <- seq(-x_max, x_max, length.out = 500)
    y_vals <- dnorm(x_grid)

    conf_pct <- round((1 - alpha) * 100, 2)
    freq_ci_str <- paste0(conf_pct, "% Freq CI: [", fmt_bound(ci[1]), ", ", fmt_bound(ci[2]), "]")
    bayes_theta_str <- paste0(conf_pct, "% Bayes theta diff CI: [", fmt_bound(bi[1]), ", ", fmt_bound(bi[2]), "]")
    bayes_y_str <- paste0(conf_pct, "% Bayes predictive y diff CI: [", fmt_bound(yi[1], 2), ", ", fmt_bound(yi[2], 2), "]")

    old_par <- par(mar = c(6.5, 4.5, 4.2, 1.5))
    on.exit(par(old_par), add = TRUE)

    plot(
      x_grid, y_vals,
      type = "l",
      lwd = 2,
      xlim = c(-x_max, x_max),
      ylim = c(0, max(y_vals) * 1.18),
      main = "",
      xlab = paste0("z-statistic  |  H1: ", test, "  |  p-value = ", format.pval(p.value, digits = 4, eps = 0.0001)),
      ylab = "Standard normal density"
    )
    title(main = decision, line = 2.2)
    mtext(power_text, side = 3, line = 0.6, cex = 0.9)
    mtext(paste0(freq_ci_str, "  |  ", bayes_theta_str), side = 1, line = 4.2, cex = 0.85)
    mtext(bayes_y_str, side = 1, line = 5.3, cex = 0.85)

    abline(v = criticalregion, lwd = 2, col = "red")
    abline(v = teststat, lwd = 2, col = "blue")
    legend("topleft", legend = c("Critical value", "Test statistic"), col = c("red", "blue"), lwd = 2, bty = "n")
  })
}

shinyApp(ui = ui, server = server)