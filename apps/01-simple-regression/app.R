# Lesson 1 app: simple linear regression — fit, intervals and sampling variability.
# Base R graphics + shiny only (runs in webR / Shinylive).
# Shared code (slr.R, labels.R) and labels.csv are copied into R/ by
# tools/build-apps.R; never edit R/ by hand.
#
# Data (see slr_app_sample in shared/R/slr.R):
#   x ~ U(0, 10), drawn once per (seed, n) and held fixed;
#   y = beta0 + beta1 * x + sigma * z, z standard normal.
#   Moving beta1 or sigma keeps z; "New sample" draws a new z; a new seed
#   or n draws new x and z. With the default settings the app reproduces
#   the chunk "app-defaults" of Lesson 1 exactly.
library(shiny)

# Shiny auto-loads R/*.R; source explicitly in case it does not (e.g. in webR).
if (!exists("slr_app_sample", mode = "function")) {
  for (f in list.files("R", pattern = "\\.[Rr]$", full.names = TRUE)) source(f)
}
L <- read_labels()

BETA0 <- 2      # true intercept (fixed, Lesson 1 section 9)
COL_CI <- "#B9D3EA"   # confidence band (opaque, so it does not mix
COL_PI <- "#FDE3BD"   #   with the prediction band underneath)
R_REP <- 200L   # samples for "Repeat 200 samples"

ui <- fluidPage(
  titlePanel(L[["app01_title"]]),
  sidebarLayout(
    sidebarPanel(
      width = 4,
      sliderInput("n", L[["n"]], min = 10, max = 500, value = 50, step = 10),
      sliderInput("beta1", L[["beta1"]], min = -3, max = 3, value = 1, step = 0.1),
      sliderInput("sigma", L[["sigma"]], min = 0.5, max = 5, value = 2, step = 0.1),
      sliderInput("x0", L[["app01_x0"]], min = -5, max = 15, value = 8, step = 0.5),
      radioButtons("level", L[["level"]], inline = TRUE,
                   choices = c("90%" = 0.90, "95%" = 0.95, "99%" = 0.99),
                   selected = 0.95),
      checkboxInput("show_ci", L[["show_ci"]], value = TRUE),
      checkboxInput("show_pi", L[["show_pi"]], value = TRUE),
      checkboxInput("show_resid", L[["show_resid"]], value = FALSE),
      checkboxInput("show_true", L[["show_true"]], value = TRUE),
      numericInput("seed", L[["seed"]], value = 2026, step = 1),
      actionButton("new_sample", L[["new_sample"]]),
      actionButton("repeat_200", L[["repeat_200"]])
    ),
    mainPanel(
      width = 8,
      plotOutput("plot", height = "430px"),
      textOutput("sample_info"),
      tableOutput("estimates"),
      tableOutput("intervals"),
      tableOutput("coverage")
    )
  )
)

server <- function(input, output, session) {
  sample_id <- reactiveVal(0L)
  cover_res <- reactiveVal(NULL)

  # a new seed or n starts again from the default sample
  observeEvent(list(input$seed, input$n), sample_id(0L), ignoreInit = TRUE)
  observeEvent(input$new_sample, {
    req(input$new_sample > 0)          # the button's start value 0 is no click
    sample_id(sample_id() + 1L)
  }, ignoreInit = TRUE)

  # any change of the settings makes an old coverage result obsolete
  observeEvent(list(input$seed, input$n, input$beta1, input$sigma,
                    input$level, input$new_sample),
               cover_res(NULL), ignoreInit = TRUE)

  smp <- reactive({
    req(is.numeric(input$seed), is.finite(input$seed))
    slr_app_sample(seed = input$seed, n = input$n, sample_id = sample_id())
  })
  level <- reactive(as.numeric(input$level))
  fit <- reactive({
    s <- smp()
    slr_fit(s$x, slr_app_y(s, BETA0, input$beta1, input$sigma))
  })

  output$plot <- renderPlot({
    f <- fit()
    xlim <- range(0, 10, input$x0)
    xg <- seq(xlim[1], xlim[2], length.out = 200)
    ci <- slr_interval(f, xg, level(), "confidence")
    pi <- slr_interval(f, xg, level(), "prediction")
    ylim <- range(f$y, if (input$show_pi) pi[, c("lwr", "upr")],
                  if (input$show_ci) ci[, c("lwr", "upr")])
    # plot on top, legend in its own strip below (works at any plot size)
    layout(matrix(1:2, ncol = 1), heights = c(1, lcm(1.6)))
    par(mar = c(4, 4, 1, 1))
    plot(f$x, f$y, type = "n", xlim = xlim, ylim = ylim,
         xlab = L[["plot_x"]], ylab = L[["plot_y"]])
    if (input$show_pi)
      polygon(c(xg, rev(xg)), c(pi$lwr, rev(pi$upr)),
              col = COL_PI, border = NA)
    if (input$show_ci)
      polygon(c(xg, rev(xg)), c(ci$lwr, rev(ci$upr)),
              col = COL_CI, border = NA)
    rect(0, par("usr")[3], 10, par("usr")[4], border = "grey80", lty = 3)
    if (input$show_resid)
      segments(f$x, f$y, f$x, f$fitted, col = "grey60")
    points(f$x, f$y, pch = 19, col = "grey35", cex = 0.8)
    abline(a = f$b0, b = f$b1, col = "steelblue4", lwd = 2)
    if (input$show_true) abline(a = BETA0, b = input$beta1, lty = 2, lwd = 1.5)
    abline(v = input$x0, lty = 3, col = "grey40")
    points(input$x0, f$b0 + f$b1 * input$x0, pch = 18, cex = 1.6,
           col = "firebrick")
    leg <- c(L[["data_label"]], L[["fitted_line"]],
             if (input$show_true) L[["true_line"]],
             if (input$show_ci) L[["leg_ci"]],
             if (input$show_pi) L[["leg_pi"]])
    leg_col <- c("grey35", "steelblue4", if (input$show_true) "black",
                 if (input$show_ci) COL_CI, if (input$show_pi) COL_PI)
    par(mar = c(0, 0, 0, 0))
    plot.new()
    legend("center", ncol = 3, legend = leg, col = leg_col, bty = "n",
           pch = c(19, NA, if (input$show_true) NA,
                   if (input$show_ci) 15, if (input$show_pi) 15),
           lty = c(NA, 1, if (input$show_true) 2,
                   if (input$show_ci) NA, if (input$show_pi) NA),
           lwd = c(NA, 2, if (input$show_true) 1.5,
                   if (input$show_ci) NA, if (input$show_pi) NA),
           pt.cex = c(0.8, NA, if (input$show_true) NA,
                      if (input$show_ci) 2, if (input$show_pi) 2))
  })

  output$sample_info <- renderText({
    sprintf("%s %d (%s %s, n = %d)", L[["sample_label"]], sample_id(),
            L[["seed"]], format(input$seed), input$n)
  })

  output$estimates <- renderTable({
    f <- fit()
    inf <- slr_slope_inference(f, level = level())
    p <- if (inf$p_value < 1e-4) "< 0.0001" else sprintf("%.4f", inf$p_value)
    lev <- sprintf("%g%%", 100 * level())
    data.frame(
      q = c(L[["intercept"]], L[["slope"]], L[["resid_se"]],
            L[["r_squared"]], L[["t_slope"]], L[["p_value"]],
            paste0(L[["ci_slope"]], " (", lev, ")")),
      est = c(sprintf("%.4f", c(f$b0, f$b1, f$s, f$R2, inf$t)), p,
              sprintf("(%.4f, %.4f)", inf$lower, inf$upper)),
      truth = c(sprintf("%.4f", c(BETA0, input$beta1, input$sigma)),
                "", "", "", ""),
      check.names = FALSE
    ) |> stats::setNames(c(L[["quantity"]], L[["estimate"]], L[["truth"]]))
  }, align = "lrr")

  output$intervals <- renderTable({
    f <- fit()
    ci <- slr_interval(f, input$x0, level(), "confidence")
    pi <- slr_interval(f, input$x0, level(), "prediction")
    mu0 <- BETA0 + input$beta1 * input$x0
    inside <- ci$lwr <= mu0 && mu0 <= ci$upr
    lev <- sprintf("%g%%", 100 * level())
    data.frame(
      q = c(paste0(L[["at_x0"]], " = ", format(input$x0), ": ",
                   L[["fitted_x0"]]),
            paste0(L[["ci_mean"]], " (", lev, ")"),
            paste0(L[["pi_new"]], " (", lev, ")"),
            L[["true_mean_in_ci"]]),
      v = c(sprintf("%.4f", ci$fit),
            sprintf("(%.4f, %.4f); %s %.4f", ci$lwr, ci$upr,
                    L[["width"]], ci$width),
            sprintf("(%.4f, %.4f); %s %.4f", pi$lwr, pi$upr,
                    L[["width"]], pi$width),
            sprintf("%s (%.4f)", if (inside) L[["yes"]] else L[["no"]],
                    mu0)),
      check.names = FALSE
    ) |> stats::setNames(c(L[["quantity"]], L[["estimate"]]))
  }, align = "lr")

  observeEvent(input$repeat_200, {
    req(input$repeat_200 > 0)
    s <- smp()
    # reproducible: depends only on the settings, not on earlier clicks
    set.seed(input$seed + 100000L * (sample_id() + 1L))
    cover_res(slr_slope_coverage(s$x, BETA0, input$beta1, input$sigma,
                                 R = R_REP, level = level()))
  }, ignoreInit = TRUE)

  output$coverage <- renderTable({
    cr <- cover_res()
    req(cr)
    data.frame(
      q = c(sprintf("%s (%d, %g%%)", L[["coverage"]], cr$R,
                    100 * cr$level),
            L[["mc_se"]]),
      v = c(sprintf("%.3f", cr$coverage), sprintf("%.3f", cr$mc_se)),
      check.names = FALSE
    ) |> stats::setNames(c(L[["quantity"]], L[["estimate"]]))
  }, align = "lr")
}

shinyApp(ui, server)
