library(shiny)

ui <- fluidPage(
  tags$head(
    tags$style(HTML("
      html, body {
        height: 100%;
        overflow: hidden;
      }
      .container-fluid {
        height: 100vh;
        padding-top: 4px;
      }
      h2 {
        margin: 2px 0 6px 0;
      }
      .form-group {
        margin-bottom: 3px;
      }
      .generate-button {
        margin-top: 24px;
      }
      .summary-box {
        margin-top: 24px;
        padding: 7px 12px;
        border: 2px solid #0072B2;
        border-radius: 7px;
        background: #EEF7FC;
        font-size: 16px;
        line-height: 1.35;
      }
    "))
  ),
  
  h2("Normal Q–Q Plot for Random Samples"),
  
  fluidRow(
    column(
      3,
      selectInput(
        "family",
        "Sampling distribution",
        choices = c(
          "Normal", "Uniform", "Beta", "Gamma", "Exponential",
          "Lognormal", "Weibull", "Chi-square", "Student t",
          "Poisson", "Binomial"
        ),
        selected = "Normal"
      )
    ),
    column(
      2,
      numericInput(
        "n",
        "Number of observations",
        value = 500,
        min = 10,
        max = 50000,
        step = 10
      )
    ),
    column(
      2,
      div(
        class = "generate-button",
        actionButton(
          "generate",
          "Generate sample",
          class = "btn-primary",
          style = "width: 100%;"
        )
      )
    ),
    column(5, div(class = "summary-box", uiOutput("summary")))
  ),
  
  plotOutput("qq_plot", height = "calc(100vh - 160px)")
)

server <- function(input, output, session) {
  
  draw_sample <- function(family, n) {
    if (family == "Normal") {
      mean_value <- runif(1, -5, 5)
      sd_value <- runif(1, 0.5, 3)
      values <- rnorm(n, mean_value, sd_value)
      description <- sprintf("Normal(mean = %.2f, SD = %.2f)", mean_value, sd_value)
      
    } else if (family == "Uniform") {
      lower <- runif(1, -6, 2)
      upper <- lower + runif(1, 2, 10)
      values <- runif(n, lower, upper)
      description <- sprintf("Uniform(min = %.2f, max = %.2f)", lower, upper)
      
    } else if (family == "Beta") {
      shape1 <- runif(1, 0.5, 8)
      shape2 <- runif(1, 0.5, 8)
      values <- rbeta(n, shape1, shape2)
      description <- sprintf("Beta(shape1 = %.2f, shape2 = %.2f)", shape1, shape2)
      
    } else if (family == "Gamma") {
      shape <- runif(1, 0.5, 8)
      scale <- runif(1, 0.4, 3)
      values <- rgamma(n, shape = shape, scale = scale)
      description <- sprintf("Gamma(shape = %.2f, scale = %.2f)", shape, scale)
      
    } else if (family == "Exponential") {
      rate <- runif(1, 0.2, 2)
      values <- rexp(n, rate)
      description <- sprintf("Exponential(rate = %.2f)", rate)
      
    } else if (family == "Lognormal") {
      meanlog <- runif(1, -0.5, 1)
      sdlog <- runif(1, 0.2, 1)
      values <- rlnorm(n, meanlog, sdlog)
      description <- sprintf(
        "Lognormal(meanlog = %.2f, sdlog = %.2f)", meanlog, sdlog
      )
      
    } else if (family == "Weibull") {
      shape <- runif(1, 0.6, 4)
      scale <- runif(1, 0.5, 5)
      values <- rweibull(n, shape, scale)
      description <- sprintf("Weibull(shape = %.2f, scale = %.2f)", shape, scale)
      
    } else if (family == "Chi-square") {
      df <- sample(1:20, 1)
      values <- rchisq(n, df)
      description <- sprintf("Chi-square(df = %d)", df)
      
    } else if (family == "Student t") {
      df <- sample(3:20, 1)
      values <- rt(n, df)
      description <- sprintf("Student t(df = %d)", df)
      
    } else if (family == "Poisson") {
      lambda <- runif(1, 1, 20)
      values <- rpois(n, lambda)
      description <- sprintf("Poisson(lambda = %.2f)", lambda)
      
    } else {
      size <- sample(5:40, 1)
      probability <- runif(1, 0.1, 0.9)
      values <- rbinom(n, size, probability)
      description <- sprintf(
        "Binomial(size = %d, probability = %.2f)", size, probability
      )
    }
    
    fitted_mean <- mean(values)
    fitted_sd <- sqrt(mean((values - fitted_mean)^2))
    
    list(
      values = values,
      family = family,
      description = description,
      fitted_mean = fitted_mean,
      fitted_sd = fitted_sd
    )
  }
  
  sample_data <- eventReactive(
    list(input$family, input$n, input$generate),
    {
      validate(
        need(
          is.finite(input$n) && input$n >= 10 && input$n <= 50000,
          "Choose between 10 and 50,000 observations."
        )
      )
      
      draw_sample(input$family, as.integer(input$n))
    },
    ignoreNULL = FALSE
  )
  
  output$summary <- renderUI({
    s <- sample_data()
    
    tagList(
      div(strong("Source: "), s$description),
      div(
        strong("Fitted normal: "),
        sprintf("mean = %.4f, SD = %.4f", s$fitted_mean, s$fitted_sd)
      )
    )
  })
  
  output$qq_plot <- renderPlot({
    s <- sample_data()
    n <- length(s$values)
    
    probabilities <- ppoints(n)
    observed_quantiles <- sort(s$values)
    
    if (is.finite(s$fitted_sd) && s$fitted_sd > 0) {
      theoretical_quantiles <- qnorm(
        probabilities,
        mean = s$fitted_mean,
        sd = s$fitted_sd
      )
    } else {
      theoretical_quantiles <- rep(s$fitted_mean, n)
    }
    
    limits <- range(theoretical_quantiles, observed_quantiles)
    span <- diff(limits)
    if (!is.finite(span) || span == 0) {
      span <- max(1, abs(s$fitted_mean) * 0.1)
    }
    limits <- limits + c(-0.05, 0.05) * span
    
    point_size <- if (n <= 1000) 1.15 else 0.70
    point_color <- adjustcolor("#0072B2", alpha.f = 0.60)
    
    par(
      mar = c(5, 5, 3, 2),
      cex.axis = 1.25,
      cex.lab = 1.35,
      cex.main = 1.4
    )
    
    plot(
      theoretical_quantiles,
      observed_quantiles,
      xlim = limits,
      ylim = limits,
      asp = 1,
      type = "n",
      xlab = "Quantiles from the fitted normal distribution",
      ylab = "Observed sample quantiles",
      main = paste(s$family, "Sample: Normal Q–Q Plot")
    )
    
    grid(col = "gray85")
    points(
      theoretical_quantiles,
      observed_quantiles,
      pch = 16,
      cex = point_size,
      col = point_color
    )
    abline(a = 0, b = 1, col = "#D55E00", lwd = 4)
    
    legend(
      "topleft",
      legend = c("Observed quantiles", "Perfect normal fit"),
      pch = c(16, NA),
      pt.cex = c(1.2, NA),
      lty = c(NA, 1),
      lwd = c(NA, 4),
      col = c("#0072B2", "#D55E00"),
      bg = "white",
      cex = 1.1
    )
  }, res = 110)
}


shinyApp(ui, server)
