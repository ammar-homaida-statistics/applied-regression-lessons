# Pipeline test app (temporary; delete before Lesson 1 is published).
# Uses one shared function (ols_simple) and labels from shared/labels.csv,
# both copied into R/ by tools/build-apps.R.
library(shiny)

# Shiny normally auto-loads R/*.R; source explicitly in case it does not (e.g. in webR).
if (!exists("ols_simple", mode = "function")) {
  for (f in list.files("R", pattern = "\\.[Rr]$", full.names = TRUE)) source(f)
}
L <- read_labels()

ui <- fluidPage(
  titlePanel(L[["app_title"]]),
  sidebarLayout(
    sidebarPanel(
      sliderInput("n", L[["n"]], min = 10, max = 200, value = 50, step = 10),
      sliderInput("beta1", L[["beta1"]], min = -3, max = 3, value = 1, step = 0.1),
      sliderInput("sigma", L[["sigma"]], min = 0.1, max = 5, value = 1, step = 0.1),
      numericInput("seed", L[["seed"]], value = 2026)
    ),
    mainPanel(
      plotOutput("plot"),
      verbatimTextOutput("est")
    )
  )
)

server <- function(input, output, session) {
  dat <- reactive({
    req(input$seed)
    set.seed(input$seed)
    x <- runif(input$n, 0, 10)
    y <- 2 + input$beta1 * x + rnorm(input$n, sd = input$sigma)
    list(x = x, y = y)
  })

  output$plot <- renderPlot({
    d <- dat()
    b <- ols_simple(d$x, d$y)
    plot(d$x, d$y, pch = 19, col = "grey50", xlab = "x", ylab = "y")
    abline(a = 2, b = input$beta1, lty = 2)
    abline(a = b[1], b = b[2], col = "steelblue", lwd = 2)
    legend("topleft", legend = c(L[["true_line"]], L[["fitted_line"]]),
           lty = c(2, 1), lwd = c(1, 2), col = c("black", "steelblue"), bty = "n")
  })

  output$est <- renderPrint({
    d <- dat()
    b <- ols_simple(d$x, d$y)
    stopifnot(isTRUE(all.equal(unname(b), unname(coef(lm(d$y ~ d$x))))))
    round(b, 4)
  })
}

shinyApp(ui, server)
