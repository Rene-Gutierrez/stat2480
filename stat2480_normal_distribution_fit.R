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
  
  h2("Random Samples and Their Best-Fitting Normal Density"),
  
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
  
  plotOutput("sample_plot", height = "calc(100vh - 160px)")
)

server <- function(input, output, session) {
  
  draw_sample <- function(family, n) {
    if (family == "Normal") {
      mean_value <- runif(1, -5, 5)
      sd_value <- runif(1, 0.5, 3)
      values <- rnorm(n, mean_value, sd_value)
      description <- sprintf("Normal(mean = %.2f, SD = %.2f)", mean_value, sd_value)
      discrete <- FALSE
      
    } else if (family == "Uniform") {
      lower <- runif(1, -6, 2)
      upper <- lower + runif(1, 2, 10)
      values <- runif(n, lower, upper)
      description <- sprintf("Uniform(min = %.2f, max = %.2f)", lower, upper)
      discrete <- FALSE
      
    } else if (family == "Beta") {
      shape1 <- runif(1, 0.5, 8)
      shape2 <- runif(1, 0.5, 8)
      values <- rbeta(n, shape1, shape2)
      description <- sprintf("Beta(shape1 = %.2f, shape2 = %.2f)", shape1, shape2)
      discrete <- FALSE
      
    } else if (family == "Gamma") {
      shape <- runif(1, 0.5, 8)
      scale <- runif(1, 0.4, 3)
      values <- rgamma(n, shape = shape, scale = scale)
      description <- sprintf("Gamma(shape = %.2f, scale = %.2f)", shape, scale)
      discrete <- FALSE
      
    } else if (family == "Exponential") {
      rate <- runif(1, 0.2, 2)
      values <- rexp(n, rate)
      description <- sprintf("Exponential(rate = %.2f)", rate)
      discrete <- FALSE
      
    } else if (family == "Lognormal") {
      meanlog <- runif(1, -0.5, 1)
      sdlog <- runif(1, 0.2, 1)
      values <- rlnorm(n, meanlog, sdlog)
      description <- sprintf(
        "Lognormal(meanlog = %.2f, sdlog = %.2f)", meanlog, sdlog
      )
      discrete <- FALSE
      
    } else if (family == "Weibull") {
      shape <- runif(1, 0.6, 4)
      scale <- runif(1, 0.5, 5)
      values <- rweibull(n, shape, scale)
      description <- sprintf("Weibull(shape = %.2f, scale = %.2f)", shape, scale)
      discrete <- FALSE
      
    } else if (family == "Chi-square") {
      df <- sample(1:20, 1)
      values <- rchisq(n, df)
      description <- sprintf("Chi-square(df = %d)", df)
      discrete <- FALSE
      
    } else if (family == "Student t") {
      df <- sample(3:20, 1)
      values <- rt(n, df)
      description <- sprintf("Student t(df = %d)", df)
      discrete <- FALSE
      
    } else if (family == "Poisson") {
      lambda <- runif(1, 1, 20)
      values <- rpois(n, lambda)
      description <- sprintf("Poisson(lambda = %.2f)", lambda)
      discrete <- TRUE
      
    } else {
      size <- sample(5:40, 1)
      probability <- runif(1, 0.1, 0.9)
      values <- rbinom(n, size, probability)
      description <- sprintf(
        "Binomial(size = %d, probability = %.2f)", size, probability
      )
      discrete <- TRUE
    }
    
    fitted_mean <- mean(values)
    fitted_sd <- sqrt(mean((values - fitted_mean)^2))
    
    list(
      values = values,
      family = family,
      description = description,
      discrete = discrete,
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
  
  output$sample_plot <- renderPlot({
    s <- sample_data()
    values <- s$values
    
    if (s$discrete) {
      data_min <- min(values)
      data_max <- max(values)
      if (data_min == data_max) {
        breaks <- c(data_min - 0.5, data_max + 0.5)
      } else {
        breaks <- seq(data_min - 0.5, data_max + 0.5, by = 1)
      }
    } else {
      number_of_breaks <- nclass.FD(values)
      if (!is.finite(number_of_breaks) || number_of_breaks < 8) {
        number_of_breaks <- 8
      }
      breaks <- min(number_of_breaks, 50)
    }
    
    histogram <- hist(values, breaks = breaks, plot = FALSE)
    
    if (is.finite(s$fitted_sd) && s$fitted_sd > 0) {
      x_limits <- range(
        histogram$breaks,
        s$fitted_mean + c(-4, 4) * s$fitted_sd
      )
      normal_peak <- dnorm(s$fitted_mean, s$fitted_mean, s$fitted_sd)
    } else {
      expansion <- max(1, abs(s$fitted_mean) * 0.1)
      x_limits <- s$fitted_mean + c(-expansion, expansion)
      normal_peak <- 0
    }
    
    y_max <- max(histogram$density, normal_peak) * 1.12
    
    par(
      mar = c(5, 5, 3, 2),
      cex.axis = 1.25,
      cex.lab = 1.35,
      cex.main = 1.4
    )
    
    plot(
      histogram,
      freq = FALSE,
      xlim = x_limits,
      ylim = c(0, y_max),
      col = adjustcolor("#56B4E9", alpha.f = 0.70),
      border = "white",
      main = paste(s$family, "Sample with Fitted Normal Density"),
      xlab = "Observed value",
      ylab = "Density"
    )
    
    grid(col = "gray85")
    
    if (is.finite(s$fitted_sd) && s$fitted_sd > 0) {
      curve_x <- seq(x_limits[1], x_limits[2], length.out = 2000)
      lines(
        curve_x,
        dnorm(curve_x, s$fitted_mean, s$fitted_sd),
        col = "#D55E00",
        lwd = 5
      )
    }
    
    if (is.finite(s$fitted_sd) && s$fitted_sd > 0) {
      legend(
        "topright",
        legend = c("Sample histogram", "Best-fitting normal density"),
        fill = c(adjustcolor("#56B4E9", alpha.f = 0.70), NA),
        border = c("#56B4E9", NA),
        lty = c(NA, 1),
        lwd = c(NA, 5),
        col = c(NA, "#D55E00"),
        bg = "white",
        cex = 1.1
      )
    } else {
      legend(
        "topright",
        legend = "Sample histogram (fitted SD is zero)",
        fill = adjustcolor("#56B4E9", alpha.f = 0.70),
        border = "#56B4E9",
        bg = "white",
        cex = 1.1
      )
    }
  }, res = 110)
}


shinyApp(ui, server)
