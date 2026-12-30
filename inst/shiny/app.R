# =============================================================================
# SSM Power Analysis Toolkit - Shiny App
# =============================================================================

library(shiny)
library(bslib)
library(ggplot2)
library(DT)

# =============================================================================
# CORE SSM FUNCTIONS
# =============================================================================

ssm_parameters <- function(scores, angles = seq(0, 315, by = 45)) {
  if (!is.numeric(scores)) stop("scores must be a numeric vector")
  if (length(scores) != 8) stop("scores must be a vector of length 8")
  if (any(is.na(scores))) stop("scores contains NA values")

  angles_rad <- angles * pi / 180
  x_val <- (2/8) * sum(scores * cos(angles_rad))
  y_val <- (2/8) * sum(scores * sin(angles_rad))

  elevation <- mean(scores)
  amplitude <- sqrt(x_val^2 + y_val^2)
  displacement_rad <- atan2(y_val, x_val)
  displacement_deg <- (displacement_rad * 180 / pi) %% 360

  list(
    elevation = elevation,
    amplitude = amplitude,
    displacement_deg = displacement_deg,
    displacement_rad = displacement_rad,
    x_val = x_val,
    y_val = y_val,
    scores = scores,
    angles = angles
  )
}

ssm_power_amplitude <- function(effect, n, alpha = 0.05, k = 0.41, one_sided = TRUE) {
  stop("Amplitude calculations are temporarily paused.", call. = FALSE)
}

ssm_power_elevation <- function(effect, n, alpha = 0.05, k = 0.60, one_sided = FALSE) {
  se <- k / sqrt(n)
  z_effect <- effect / se

  if (one_sided) {
    z_crit <- qnorm(1 - alpha)
    power <- pnorm(z_effect - z_crit)
  } else {
    z_crit <- qnorm(1 - alpha/2)
    power <- pnorm(z_effect - z_crit) + pnorm(-z_effect - z_crit)
  }

  list(power = power, effect = effect, n = n, alpha = alpha, k = k, se = se,
       one_sided = one_sided, type = "elevation", design = "single_sample")
}

ssm_power_amplitude_diff <- function(effect, n1, n2 = n1, alpha = 0.05, k = 0.41) {
  stop("Amplitude calculations are temporarily paused.", call. = FALSE)
}

ssm_power_elevation_diff <- function(effect, n1, n2 = n1, alpha = 0.05, k = 0.60) {
  se_diff <- k * sqrt(1/n1 + 1/n2)
  z_effect <- effect / se_diff
  z_crit <- qnorm(1 - alpha/2)
  power <- pnorm(z_effect - z_crit) + pnorm(-z_effect - z_crit)

  list(power = power, effect = effect, n1 = as.integer(n1), n2 = as.integer(n2),
       alpha = alpha, k = k, se = se_diff, one_sided = FALSE,
       type = "elevation_difference", design = "two_sample")
}

ssm_sample_size_amplitude <- function(effect, power = 0.80, alpha = 0.05, k = 0.41, one_sided = TRUE) {
  stop("Amplitude calculations are temporarily paused.", call. = FALSE)
}

ssm_sample_size_elevation <- function(effect, power = 0.80, alpha = 0.05, k = 0.60, one_sided = FALSE) {
  z_beta <- qnorm(power)
  z_alpha <- if (one_sided) qnorm(1 - alpha) else qnorm(1 - alpha/2)

  n_exact <- (k * (z_alpha + z_beta) / effect)^2
  n_ceiling <- ceiling(n_exact)
  achieved_power <- ssm_power_elevation(effect, n_ceiling, alpha, k, one_sided)$power

  list(n = n_ceiling, n_exact = n_exact, achieved_power = achieved_power,
       target_power = power, effect = effect, alpha = alpha, k = k,
       one_sided = one_sided, type = "elevation", design = "single_sample")
}

ssm_sample_size_amplitude_diff <- function(effect, power = 0.80, alpha = 0.05, k = 0.41, ratio = 1) {
  stop("Amplitude calculations are temporarily paused.", call. = FALSE)
}

ssm_sample_size_elevation_diff <- function(effect, power = 0.80, alpha = 0.05, k = 0.60, ratio = 1) {
  z_beta <- qnorm(power)
  z_alpha <- qnorm(1 - alpha/2)

  n1 <- (k * (z_alpha + z_beta) / effect)^2 * (1 + 1/ratio)
  n2 <- n1 * ratio

  n1_ceiling <- ceiling(n1)
  n2_ceiling <- ceiling(n2)
  achieved_power <- ssm_power_elevation_diff(effect, n1_ceiling, n2_ceiling, alpha, k)$power

  list(n1 = n1_ceiling, n2 = n2_ceiling, n_total = n1_ceiling + n2_ceiling,
       achieved_power = achieved_power, target_power = power, effect = effect,
       alpha = alpha, k = k, ratio = ratio, type = "elevation_difference", design = "two_sample")
}

ssm_ci_amplitude <- function(amplitude, n, conf_level = 0.95, k = 0.41) {
  stop("Amplitude calculations are temporarily paused.", call. = FALSE)
}

ssm_ci_elevation <- function(elevation, n, conf_level = 0.95, k = 0.60) {
  se <- k / sqrt(n)
  z <- qnorm(1 - (1 - conf_level)/2)
  c(lower = elevation - z * se, upper = elevation + z * se)
}

ssm_effect_label <- function(effect, type = c("amplitude", "elevation")) {
  type <- match.arg(type)
  effect <- abs(effect)

  if (type == "amplitude") {
    if (effect < 0.10) return("< Small")
    if (effect < 0.13) return("Small")
    if (effect < 0.16) return("Small-Medium")
    if (effect < 0.20) return("Medium")
    if (effect < 0.23) return("Medium-Large")
    return("Large")
  } else {
    if (effect < 0.02) return("< Small")
    if (effect < 0.07) return("Small")
    if (effect < 0.11) return("Small-Medium")
    if (effect < 0.19) return("Medium")
    if (effect < 0.27) return("Medium-Large")
    return("Large")
  }
}

# =============================================================================
# UI
# =============================================================================

ui <- page_navbar(
  title = "SSM Power Analysis Toolkit",
  header = div(class = "alert alert-warning", role = "status", id = "amplitude-notice",
    strong("Amplitude calculations are temporarily paused."),
    "Single-sample and two-group amplitude estimates are under review. Please set aside previous amplitude power and sample size estimates. Elevation remains available and measures a different feature of the profile. Elevation projections assume k = 0.60. Precision depends on the correlations among octants. Verify this assumption for your measure before using the estimates."
  ),
  theme = bs_theme(
    version = 5,
    bootswatch = "flatly",
    primary = "#2C3E50",
    secondary = "#18BC9C"
  ),

  nav_panel(
    title = "Power Calculator",
    icon = icon("bolt"),
    layout_sidebar(
      sidebar = sidebar(
        title = "Parameters",
        width = 320,
        selectInput("power_type", "Parameter Type",
                    choices = c("Elevation" = "elevation")),
        selectInput("power_design", "Design",
                    choices = c("Single Sample" = "single", "Two Groups" = "two")),
        numericInput("power_effect", "Expected Effect Size",
                     value = 0.11, min = 0.01, max = 1, step = 0.01),
        conditionalPanel(
          condition = "input.power_design == 'single'",
          numericInput("power_n", "Sample Size (N)", value = 100, min = 10, max = 10000, step = 1)
        ),
        conditionalPanel(
          condition = "input.power_design == 'two'",
          numericInput("power_n1", "Group 1 Size", value = 100, min = 10, max = 5000),
          numericInput("power_n2", "Group 2 Size", value = 100, min = 10, max = 5000)
        ),
        numericInput("power_alpha", "Alpha", value = 0.05, min = 0.001, max = 0.20, step = 0.01),
        conditionalPanel(
          condition = "input.power_design == 'single'",
          checkboxInput("power_onesided", "One-sided test (positive direction)", value = FALSE)
        ),
        hr(),
        p(class = "text-muted small",
          "Effect size benchmarks:", br(),
          strong("Elevation:"), " Small=0.02, Med=0.11, Large=0.27"
        )
      ),
      card(
        card_header("Power Analysis Results", class = "bg-primary text-white"),
        uiOutput("power_results")
      ),
      card(
        card_header("Power Curve"),
        plotOutput("power_curve", height = "350px")
      )
    )
  ),

  nav_panel(
    title = "Sample Size",
    icon = icon("users"),
    layout_sidebar(
      sidebar = sidebar(
        title = "Parameters",
        width = 320,
        selectInput("ss_type", "Parameter Type",
                    choices = c("Elevation" = "elevation")),
        selectInput("ss_design", "Design",
                    choices = c("Single Sample" = "single", "Two Groups" = "two")),
        numericInput("ss_effect", "Expected Effect Size",
                     value = 0.11, min = 0.01, max = 1, step = 0.01),
        sliderInput("ss_power", "Target Power",
                    value = 0.80, min = 0.50, max = 0.99, step = 0.01),
        numericInput("ss_alpha", "Alpha", value = 0.05, min = 0.001, max = 0.20, step = 0.01),
        conditionalPanel(
          condition = "input.ss_design == 'single'",
          checkboxInput("ss_onesided", "One-sided test (positive direction)", value = FALSE)
        ),
        conditionalPanel(
          condition = "input.ss_design == 'two'",
          numericInput("ss_ratio", "Allocation ratio (group 2 / group 1)", value = 1, min = 0.5, max = 4, step = 0.5)
        ),
        hr(),
        actionButton("ss_preset_small", "Small Effect", class = "btn-outline-secondary btn-sm"),
        actionButton("ss_preset_medium", "Medium Effect", class = "btn-outline-secondary btn-sm"),
        actionButton("ss_preset_large", "Large Effect", class = "btn-outline-secondary btn-sm")
      ),
      card(
        card_header("Sample Size Results", class = "bg-primary text-white"),
        uiOutput("ss_results")
      ),
      card(
        card_header("Sample Size by Effect Size"),
        plotOutput("ss_plot", height = "350px")
      )
    )
  ),

  nav_panel(
    title = "Power Table",
    icon = icon("table"),
    layout_sidebar(
      sidebar = sidebar(
        title = "Table Parameters",
        width = 300,
        selectInput("table_type", "Parameter Type",
                    choices = c("Elevation" = "elevation")),
        textInput("table_effects", "Effect Sizes (comma-separated)",
                  value = "0.10, 0.15, 0.20, 0.25"),
        textInput("table_ns", "Sample Sizes (comma-separated)",
                  value = "50, 100, 150, 200, 300"),
        numericInput("table_alpha", "Alpha", value = 0.05, min = 0.001, max = 0.20),
        helpText("Two-sided, single-sample elevation. The table and heatmap update together.")
      ),
      card(
        card_header("Power Table"),
        DTOutput("power_table")
      ),
      card(
        card_header("Power Heatmap"),
        plotOutput("power_heatmap", height = "400px")
      )
    )
  ),

  nav_panel(
    title = "Quick Reference",
    icon = icon("book"),
    layout_columns(
      col_widths = c(6, 6),
      card(
        card_header("Effect Size Benchmarks", class = "bg-secondary text-white"),
        card_body(
          h5("Elevation (k = 0.60)"),
          tags$table(class = "table table-striped",
            tags$thead(tags$tr(tags$th("Size"), tags$th("Value"), tags$th("Percentile"))),
            tags$tbody(
              tags$tr(tags$td("Small"), tags$td("0.02"), tags$td("25th")),
              tags$tr(tags$td("Medium"), tags$td("0.11"), tags$td("50th")),
              tags$tr(tags$td("Large"), tags$td("0.27"), tags$td("75th"))
            )
          )
        )
      ),
      card(
        card_header("Sample Sizes for 80% Power (two-sided, alpha = .05)", class = "bg-secondary text-white"),
        card_body(uiOutput("quick_ref_table"))
      ),
      card(
        card_header("Formulas", class = "bg-info text-white"),
        card_body(
          h5("Elevation planning assumptions"),
          p("The reference table uses a two-sided test. For a single sample, SE = k / sqrt(n). For a difference, SE = k times sqrt(1/n1 + 1/n2). The difference is the absolute gap between the two expected elevations."),
          p("Let d = expected effect / SE. For a two-sided test with c = the standard normal quantile at 1 - alpha/2, power = Phi(d - c) + Phi(-d - c). Phi is the standard normal cumulative probability."),
          p("For a positive one-sided test, c uses 1 - alpha and power = Phi(d - c). Two-group tests are always two-sided."),
          p("Approximate single-sample N = [k times (c + the normal quantile of target power) / effect]^2. For allocation ratio r = n2/n1, multiply that N by (1 + 1/r) for group 1 and by (1 + r) for group 2, then round each up.")
        )
      ),
      card(
        card_header("References", class = "bg-dark text-white"),
        card_body(
          tags$ul(
            tags$li("Cohen, J. (1988). ", em("Statistical power analysis for the behavioral sciences"), " (2nd ed.). Lawrence Erlbaum."),
            tags$li("Gurtman, M. B. (1992). Construct validity of interpersonal personality measures. ", em("JPSP, 63"), ", 105-118."),
            tags$li("Zimmermann, J., & Wright, A. G. C. (2017). Beyond description in interpersonal construct validation. ", em("Assessment, 24"), ", 3-23.")
          )
        )
      )
    )
  ),

  nav_panel(
    title = "About",
    icon = icon("info-circle"),
    card(
      card_header("About the SSM Power Analysis Toolkit"),
      card_body(
        h4("Purpose"),
        p("This toolkit provides power analysis and sample size planning for Structural Summary Method (SSM) analyses of circumplex data."),
        h4("Key Features"),
        tags$ul(
          tags$li("Calculate statistical power for elevation tests"),
          tags$li("Determine required sample sizes for target power levels"),
          tags$li("Support for single-sample and two-group designs"),
          tags$li("Interactive visualizations of power curves"),
          tags$li("Power tables for study planning")
        ),
        h4("Scaling Constants"),
        p("These projections assume a common scaling constant across groups. Its applicability depends on the measure and sample."),
        tags$ul(
          tags$li(strong("Elevation:"), " k = 0.60")
        ),
        hr(),
        h4("Citation"),
        p("If you use this toolkit, please cite the accompanying paper:"),
        div(class = "alert alert-success",
          p(class = "mb-0", strong("Gilbert, K. J. (2026)."), " Powering the circumplex: A practical guide to sample size for the structural summary method. ", em("Assessment. "), a("10.1177/10731911261444969", href = "https://doi.org/10.1177/10731911261444969"), " Amplitude recommendations are under review.")
        ),
        p("And the R package:"),
        tags$blockquote(class = "blockquote", "Gilbert, K. J. (2026). ", em("ssmpower: Power Analysis for the Structural Summary Method."), " R package version 1.2.0.9002. https://github.com/kimberlyjg/ssmpower"),
        p(class = "text-muted", "Effect size benchmarks are from:"),
        p(class = "text-muted small", "Zimmermann, J., & Wright, A. G. C. (2017). Beyond description in interpersonal construct validation. ", em("Assessment, 24"), ", 3-23.")
      )
    )
  )
)

# =============================================================================
# SERVER
# =============================================================================

server <- function(input, output, session) {
  require_elevation <- function(type) {
    validate(need(identical(type, "elevation"), "Amplitude calculations are temporarily paused."))
  }

  observeEvent(input$ss_preset_small, {
    req(identical(input$ss_type, "elevation"))
    val <- 0.02
    updateNumericInput(session, "ss_effect", value = val)
  })

  observeEvent(input$ss_preset_medium, {
    req(identical(input$ss_type, "elevation"))
    val <- 0.11
    updateNumericInput(session, "ss_effect", value = val)
  })

  observeEvent(input$ss_preset_large, {
    req(identical(input$ss_type, "elevation"))
    val <- 0.27
    updateNumericInput(session, "ss_effect", value = val)
  })

  check_inputs <- function(effect, alpha) {
    validate(need(isTRUE(is.finite(effect) && effect >= .01 && effect <= 1), "Enter an effect from .01 to 1."),
             need(isTRUE(is.finite(alpha) && alpha >= .001 && alpha <= .20), "Enter alpha from .001 to .20."))
  }
  check_power <- function() {
    require_elevation(input$power_type)
    check_inputs(input$power_effect, input$power_alpha)
    ns <- if (input$power_design == "single") input$power_n else c(input$power_n1, input$power_n2)
    limit <- if (input$power_design == "single") 10000 else 5000
    validate(need(length(ns) == (if (input$power_design == "single") 1 else 2) &&
                    all(is.finite(ns) & ns >= 10 & ns <= limit & ns == floor(ns)), "Enter valid whole sample sizes."))
  }
  check_size <- function() {
    require_elevation(input$ss_type)
    check_inputs(input$ss_effect, input$ss_alpha)
    validate(need(isTRUE(input$ss_power >= .50 && input$ss_power <= .99), "Check target power."))
    if (input$ss_design == "two") validate(need(isTRUE(input$ss_ratio >= .5 && input$ss_ratio <= 4), "Check allocation ratio."))
  }

  output$power_results <- renderUI({
    check_power()
    if (input$power_design == "single") {
      req(input$power_n >= 10)
      result <- ssm_power_elevation(input$power_effect, input$power_n, input$power_alpha, one_sided = input$power_onesided)
      n_display <- paste("N =", result$n)
    } else {
      req(input$power_n1 >= 10, input$power_n2 >= 10)
      result <- ssm_power_elevation_diff(input$power_effect, input$power_n1, input$power_n2, input$power_alpha)
      n_display <- paste0("n1 = ", result$n1, ", n2 = ", result$n2, " (Total = ", result$n1 + result$n2, ")")
    }

    power_pct <- round(result$power * 100, 1)
    power_class <- if (result$power >= 0.80) "text-success" else if (result$power >= 0.50) "text-warning" else "text-danger"
    effect_label <- ssm_effect_label(result$effect, input$power_type)
    test_type <- if (result$one_sided) "One-sided" else "Two-sided"

    tagList(
      div(class = "row",
        div(class = "col-md-6", h2(class = paste("mb-0", power_class), paste0(power_pct, "%")), p(class = "text-muted", "Statistical Power")),
        div(class = "col-md-6", h4(effect_label), p(class = "text-muted", "Effect Size Category"))
      ),
      hr(),
      tags$table(class = "table table-sm",
        tags$tbody(
          tags$tr(tags$td("Parameter:"), tags$td(strong(tools::toTitleCase(input$power_type)))),
          tags$tr(tags$td("Effect Size:"), tags$td(result$effect)),
          tags$tr(tags$td("Sample Size:"), tags$td(n_display)),
          tags$tr(tags$td("Alpha:"), tags$td(result$alpha)),
          tags$tr(tags$td("Test Type:"), tags$td(test_type)),
          tags$tr(tags$td("Standard Error:"), tags$td(round(result$se, 4)))
        )
      ),
      if (result$power < 0.80) {
        div(class = "alert alert-warning mt-3", icon("exclamation-triangle"), " Power is below 80%. Consider increasing sample size.")
      }
    )
  })

  curve_data <- reactive({
    check_power()
    single <- input$power_design == "single"
    n0 <- if (single) input$power_n else input$power_n1
    ratio <- if (single) 1 else input$power_n2 / n0
    ns <- sort(unique(c(n0, round(seq(max(10, ceiling(10 / ratio)), max(500, n0), length.out = 180)))))
    powers <- if (single) {
      ssm_power_elevation(input$power_effect, ns, input$power_alpha, one_sided = input$power_onesided)$power
    } else {
      ssm_power_elevation_diff(input$power_effect, ns, round(ns * ratio), input$power_alpha)$power
    }
    data.frame(n = ns, power = powers, selected = ns == n0)
  })
  output$power_curve <- renderPlot({
    df <- curve_data()
    current_n <- df$n[df$selected]
    current_power <- df$power[df$selected]
    axis_title <- if (input$power_design == "single") "Sample size" else
      sprintf("Group 1 size (group 2 / group 1 = %.3g, rounded counts)", input$power_n2 / input$power_n1)
    ggplot(df, aes(x = n, y = power)) +
      geom_line(color = "#2C3E50", linewidth = 1.2) +
      geom_hline(yintercept = 0.80, linetype = "dashed", color = "#E74C3C", linewidth = 0.8) +
      annotate("point", x = current_n, y = current_power, color = "#18BC9C", size = 4) +
      annotate("text", x = 450, y = 0.82, label = "80% Power", color = "#E74C3C", size = 3.5) +
      scale_y_continuous(labels = scales::percent_format(), limits = c(0, 1)) +
      labs(x = axis_title, y = "Statistical Power", title = paste("Power Curve for", tools::toTitleCase(input$power_type)), subtitle = paste("Effect =", input$power_effect)) +
      theme_minimal(base_size = 14) + theme(panel.grid.minor = element_blank())
  })

  output$ss_results <- renderUI({
    check_size()

    if (input$ss_design == "single") {
      result <- ssm_sample_size_elevation(input$ss_effect, input$ss_power, input$ss_alpha, one_sided = input$ss_onesided)
      n_display <- paste("N =", result$n)
      test_type <- if (result$one_sided) "One-sided" else "Two-sided"
    } else {
      result <- ssm_sample_size_elevation_diff(input$ss_effect, input$ss_power, input$ss_alpha, ratio = input$ss_ratio)
      n_display <- paste0("n1 = ", result$n1, ", n2 = ", result$n2)
      test_type <- "Two-sided"
    }

    effect_label <- ssm_effect_label(result$effect, input$ss_type)

    tagList(
      div(class = "row",
        div(class = "col-md-6", h2(class = "mb-0 text-primary", if (input$ss_design == "single") result$n else result$n_total), p(class = "text-muted", if (input$ss_design == "single") "Required N" else "Total N Required")),
        div(class = "col-md-6", h4(paste0(round(result$achieved_power * 100, 1), "%")), p(class = "text-muted", "Achieved Power"))
      ),
      hr(),
      tags$table(class = "table table-sm",
        tags$tbody(
          tags$tr(tags$td("Parameter:"), tags$td(strong(tools::toTitleCase(input$ss_type)))),
          tags$tr(tags$td("Effect Size:"), tags$td(paste(result$effect, paste0("(", effect_label, ")")))),
          tags$tr(tags$td("Sample Size:"), tags$td(n_display)),
          tags$tr(tags$td("Target Power:"), tags$td(paste0(result$target_power * 100, "%"))),
          tags$tr(tags$td("Alpha:"), tags$td(result$alpha)),
          tags$tr(tags$td("Test Type:"), tags$td(test_type))
        )
      )
    )
  })

  size_data <- reactive({
    check_size()
    effects <- sort(unique(c(seq(.01, max(.40, input$ss_effect), by = .01), input$ss_effect)))
    if (input$ss_design == "single") {
      sample_sizes <- sapply(effects, function(e) ssm_sample_size_elevation(e, input$ss_power, input$ss_alpha, one_sided = input$ss_onesided)$n)
    } else {
      sample_sizes <- sapply(effects, function(e) ssm_sample_size_elevation_diff(e, input$ss_power, input$ss_alpha, ratio = input$ss_ratio)$n_total)
    }

    data.frame(effect = effects, n = sample_sizes)
  })
  output$ss_plot <- renderPlot({
    df <- size_data()
    benchmarks <- data.frame(effect = c(0.02, 0.11, 0.27))
    current_n_val <- df$n[df$effect == input$ss_effect]
    ggplot(df, aes(x = effect, y = n)) +
      geom_line(color = "#2C3E50", linewidth = 1.2) +
      geom_vline(data = benchmarks, aes(xintercept = effect), linetype = "dashed", color = "#95A5A6", alpha = 0.7) +
      annotate("point", x = input$ss_effect, y = current_n_val, color = "#18BC9C", size = 4) +
      scale_y_log10(breaks = c(10, 20, 50, 100, 200, 500, 1000, 2000, 5000)) +
      labs(x = "Expected Effect Size", y = if (input$ss_design == "single") "Required N (log scale)" else "Total N (log scale)", title = paste("Sample Size for", round(input$ss_power * 100), "% Power"), subtitle = paste(tools::toTitleCase(input$ss_type), "-", if (input$ss_design == "single") "Single Sample" else "Two Groups")) +
      theme_minimal(base_size = 14) + theme(panel.grid.minor = element_blank())
  })

  power_table_data <- reactive({
    require_elevation(input$table_type)
    parse_list <- function(x) {
      parts <- strsplit(paste0(x, ",end"), ",", fixed = TRUE)[[1]]
      vals <- suppressWarnings(as.numeric(trimws(parts[-length(parts)])))
      validate(need(length(vals) > 0 && length(vals) <= 20 && all(is.finite(vals)) && !anyDuplicated(vals),
                    "Enter 1 to 20 distinct numeric values per list."))
      sort(vals)
    }
    effects <- parse_list(input$table_effects)
    ns <- parse_list(input$table_ns)
    validate(need(all(effects > 0 & effects <= 1), "Effects must be positive and at most 1."),
             need(all(ns >= 2 & ns == floor(ns)), "Enter whole sample sizes of at least 2."))
    validate(need(isTRUE(input$table_alpha >= .001 && input$table_alpha <= .20), "Enter alpha from .001 to .20."))
    df <- data.frame(Effect = effects)
    for (n in ns) df[[paste0("N=", n)]] <- round(ssm_power_elevation(effects, n, input$table_alpha)$power, 3)
    df
  })
  output$power_table <- renderDT({
    df <- power_table_data()
    datatable(df, options = list(dom = 't', pageLength = 20, scrollX = TRUE), rownames = FALSE) %>%
      formatStyle(columns = 2:ncol(df), backgroundColor = styleInterval(c(0.5, 0.8), c('#FADBD8', '#FCF3CF', '#D5F5E3')))
  })
  output$power_heatmap <- renderPlot({
    df <- power_table_data()
    grid <- expand.grid(effect = df$Effect, n = as.numeric(sub("^N=", "", names(df)[-1])))
    grid$power <- as.vector(as.matrix(df[-1]))
    type <- "elevation"
    ggplot(grid, aes(x = factor(n), y = factor(effect), fill = power)) +
      geom_tile(color = "white", linewidth = 0.5) +
      geom_text(aes(label = sprintf("%.3f", power)), color = "black", size = 4) +
      scale_fill_gradient2(low = "#E74C3C", mid = "#F39C12", high = "#27AE60", midpoint = 0.8, limits = c(0, 1), name = "Power") +
      labs(x = "Sample Size", y = "Effect Size", title = paste("Power Heatmap -", tools::toTitleCase(type))) +
      theme_minimal(base_size = 14) + theme(panel.grid = element_blank())
  })

  output$quick_ref_table <- renderUI({
    power <- 0.80
    elev_small <- ssm_sample_size_elevation(0.02, power)$n
    elev_med <- ssm_sample_size_elevation(0.11, power)$n
    elev_large <- ssm_sample_size_elevation(0.27, power)$n
    tagList(
      h5("Single Sample Elevation Tests"),
      tags$table(class = "table table-sm table-striped",
        tags$thead(tags$tr(tags$th("Parameter"), tags$th("Small"), tags$th("Medium"), tags$th("Large"))),
        tags$tbody(
          tags$tr(tags$td("Elevation"), tags$td(elev_small), tags$td(elev_med), tags$td(elev_large))
        )
      )
    )
  })
}

shinyApp(ui = ui, server = server)
