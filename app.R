# Load libraries
library(shiny)
library(bslib)

# Results
survey <- read.csv("StudentHealth_vs_ AcademicSuccess_(STA304_ P-value Pirates)_DataCollection.csv", check.names = FALSE)
names(survey) <- trimws(names(survey))

midpoints <- c(
  "1.5 ~ 1.99" = 1.75,
  "2.0 ~ 2.49" = 2.25,
  "2.5 ~ 2.99" = 2.75,
  "3.0 ~ 3.49" = 3.25,
  "3.5 ~ 4.0"  = 3.75
)

survey$CGPA_numeric <- unname(midpoints[trimws(survey$CGPA)])
survey$perceived_stress <- suppressWarnings(
  as.numeric(as.character(survey$perceived_stress))
)

responses <- subset(
  survey,
  perceived_stress %in% 1:10 & is.finite(CGPA_numeric)
)

# Theme Graph
theme_keywords <- list(
  "Code1: Extracurriculars/\nCommitments" = "job|work(ing)?|(part|full).?time|shift|club|sport|team|volunteer|extracurricular|commit|family|responsib|commut|internship|co-op|society|practice",
  "Code 2: Academics" = "course|class|exam|test|assignment|workload|difficult|professor|lecture|grade|homework|deadline|study|studying|major|program|content|midterm",
  "Code 3: Lifestyle/Health" = "sleep|diet|eat|food|exercise|gym|sick|ill|health|tired|fatigue|injur|routine|social|friends|sociali|party|drink|time management",
  "Code 4: Mental Health" = "depress|anxi|stress|mental|burn.?out|overwhelm|panic|therapy|adhd|motivat|lonel|sad|worr|pressure"
)

compute_theme_counts <- function(df) {
  txt <- trimws(tolower(as.character(df$factors_affecting_performance)))
  valid_txt <- txt[!is.na(txt) & txt != ""]
  n_resp <- length(valid_txt)
  
  counts <- sapply(theme_keywords, function(pat) {
    sum(grepl(pat, valid_txt, ignore.case = TRUE))
  })

  data.frame(
    theme = names(theme_keywords),
    n = as.integer(counts),
    percentage = round(as.integer(counts) / n_resp * 100, 2),
    n_resp = n_resp
  )
}

# Graph switch

var_choices <- c(
  "Stress"              = "perceived_stress",
  "Sleep"               = "sleep_time",
  "Exercise Time"       = "exercise_time",
  "Eating Quality"      = "eating_quality",
  "Study Time"          = "study_time",
  "Social Satisfaction" = "social_satisfaction",
  "Weather Affects"     = "weather_negatively"
)

var_info <- list(
  perceived_stress = list(
    title = "Perceived Stress vs Estimated CGPA",
    xlabel  = "Self-Reported Stress",
    note  = "Measured on a numerical scale from 1 to 10, where 1 = Very Low 5 = Neutral 10 = Very High. Results 
    show that students with higher CGPAs are significantly less stressed compared to those with lower CGPAs.",
    ptestNote = "Given the P value and the 95% confidence interval, the results of our investigations for the 
    relationship between perceived stress and estimated CGPA show a slight negative relation which is 
    statistically insignificant as the value 0 is contained within the confidence interval."
  ),
  sleep_time = list(
    title = "Sleep vs Estimated CGPA",
    xlabel  = "Hours of Sleep per Night",
    note  = "Measures student's sleep duration in hours per night. Results show 
    no linear relationship between sleep time and CGPA.",
    ptestNote = "Given the P value and the 95% confidence interval, the results of our investigations for 
    the relationship between hours of sleep and estimated CGPA show a slight positive relation which is 
    statistically insignificant as the value 0 is contained within the confidence interval."
  ),
  exercise_time = list(
    title = "Exercise vs Estimated CGPA",
    xlabel  = "Hours spent Exercising",
    note  = "Measured student's exercise duration in hours on average in a week. Results show
    a low trend line. Majority of students who have higher CGPAs spend less time exercising.",
    ptestNote = "Given the P value and the 95% confidence interval, the results of our investigations 
    for the relationship between hours of exercise in a week and estimated CGPA show a slight positive
    relation which is statistically insignificant as the value 0 is contained within the confidence interval."
  ),
  eating_quality = list(
    title = "Eating Quality vs Estimated CGPA",
    xlabel  = "Self-Reported Eating Quality",
    note  = "Measuredd on a numerical scale from 1 to 10 during midterm/exam season, where 1 = Very Low 5 = Neutral 10 = Very High.
    Results show that students with low eating quality have higher CGPAs compared to those with higher eating quality.",
    ptestNote = "Given the P value and the 95% confidence interval, the results of our investigations for the relationship 
    between student’s eating quality and estimated CGPA show a slight negative relation which is statistically insignificant 
    as the value 0 is contained within the confidence interval."
  ),
  study_time = list(
    title = "Hours Studying vs Estimated CGPA",
    xlabel  = "Hours spent Studying",
    note  = "Measures student's average studying duration during a week in hours. Results
    display a no linear relationship bbetween CGPA and study duration.",
    ptestNote = "Given the P value and the 95% confidence interval, the results
    of our investigations for the relationship between student’s study time and 
    estimated CGPA show a slight negative relation which is statistically insignificant 
    as the value 0 is contained within the confidence interval."
  ),
  social_satisfaction = list(
    title = "Social Satisfaction vs Estimated CGPA",
    xlabel  = "Social Satisfaction",
    note  = "Measured on a numerical scale from 1 to 10, where 1 = Very Dissatisfied 5 = Neither satisfied or dissatisfied 10 = Very Satisfied.
    Results show that students with higher CGPas are dissatisfied with their social life compared to those who are more satisifed.",
    ptestNote = "Given the P value and the 95% confidence interval, the results of our investigations for the relationship between 
    student’s social satisfaction and estimated CGPA show a slight negative relation which is statistically insignificant 
    as the value 0 is contained within the confidence interval."
  ),
  weather_negatively = list(
    title = "Weather Effect vs Estimated CGPA",
    xlabel  = "Weather Negatively",
    note  = "Measured on a numerical scale from 1 to 10, where 1 = Not affected, 5 = Neutral 10 = Greatly affected.
    Results show that students with higher CGPAs are not signifcantly affect by climate conditions compared to those with lower CGPAs.",
    ptestNote = "Given the P value and the 95% confidence interval, the results of our investigations for the relationship between
    the effect weather has on students and estimated CGPA show a slight negative relation which is statistically insignificant as
    the value 0 is contained within the confidence interval."
  )
)

# P-Table

corr_table <- data.frame(
  Variables = c("Stress", "Sleep", "Exercise time", "Eating Quality", "Study Time", "Social Satisfaction", "Weather Affects"),
  p_val = c(0.236, 0.673, 0.648, 0.255, 0.709, 0.389, 0.418),
  lower_bound = c(-0.09, -0.00581, -0.21, -0.10, -0.02, -0.08, -0.07),
  upper_bound = c(0.14, 0.00926, 0.34, 0.03, 0.01, 0.03, 0.03)
)


# UI design

ui <- page_fluid(
  h1(strong("STA304")),
  h2("Student Health & Academic Success"),
  theme = bs_theme(bg = "#211D25", fg = "#9F4A6C", 
                   card_bg = "#26222B", card_color = "#D8D8D8",
                   "font-size-base" = "0.8rem",
                   "h1-font-size" = "2.5rem",
                   "h4-font-size" = "1.5rem",
                   "h5-font-size" = "1.25rem"),
  # Introduction
  card(card_header(h5("Introduction")),
  p("As UofT students, we know that academic success looks different for everyone. But what factors influecnes one's success? 
         We surveyed 58 STA304 students (through simple random sampling) to explore how lifestyle habits, stress, and socio-environmental factors relate to academic performance.
         Qualitative responses used a 1–10 scale, while sleep, physical activity, and study time were measured in hours.
         Due to the constraints of this research project we used convenience sampling to ensure our results are not generalized to all students. Additionally, our small sample contributes to
         comparisons containing noise."
  )),
  
  # Filtering and display controls
  # We can filter based on academic performance factors, and select which graphs we want to display.
  card(
    card_header(h5("Filtering & Display Controls")),
    
    # For filtering performance factors
    layout_columns(
      selectInput(
        "filter_variable",
        "Factors affecting academic performance", 
        choices = c(
          "All respondents",
          "Extracurriculars/Commitments",
          "Academics",
          "Lifestyle/Health",
          "Mental Health"
        ),
        selectize = FALSE
      ),
      
      # For selecting which graphs we display
      selectInput(
        "graph_display",
        "Display graphs",
        choices = c(
          "Both graphs" = "both",
          "Graph 1 only" = "graph1",
          "Graph 2 only" = "graph2"
        )
      ),
      
      col_widths = c(6,6)
    ),
    
    textOutput("respondent_count"),
    actionButton("reset_filters", "Reset filters")
  ),
  
  
  # Graph 1
  conditionalPanel(
    condition = "input.graph_display == 'both' || input.graph_display == 'graph1'",
    layout_columns(
      card(
           selectInput("variable", "Variable", choices = var_choices),
           selectInput("point_colour", "Points Colour",
                       choices = c("Blue-Purple" = "#7e91fc", "Light Green" = "#60c498", "Cherry Red" = "#c46093", "Purple" = "#8b60c4")),
           selectInput("line_colour", "Trend Line Colour",
                       choices = c("White" = "#FFF", "Blue-Purple" = "#7e91fc", "Light Green" = "#60c498", "Cherry Red" = "#c46093", "Purple" = "#8b60c4")),
           sliderInput("axis_scale", "Y-axis Scale:",
                       min = 0, max = 1.5,
                       value = 0.5),
           checkboxInput("show_overlap", "Spread out Dots", value = TRUE),
           checkboxInput("show_trend", "Show Trend Line", value = FALSE)
           ),
      card(
           textOutput("stress_summary"),
           plotOutput("stress_plot"),
           textOutput("reading_note")
           ),
      col_widths = c(4, 8)
    ),
  ),
    
  # Significance Testing
  card(card_header(h5("Significance Testing")),
    tableOutput("corr_table"),
    textOutput("testing_note")
  ),

    
  # Graph 2
  conditionalPanel(
    condition = "input.graph_display == 'both' || input.graph_display == 'graph2'",
    layout_columns(
      card(
        selectInput("theme_metric", "Show",
                    choices = c("Count" = "count", "Percentage" = "pct")),
        selectInput("theme_bar_colour", "Bar Colour",
                    choices = c("Light Green" = "#60c498", "Blue-Purple" = "#7e91fc",
                                "Cherry Red" = "#c46093", "Purple" = "#8b60c4")),
        checkboxInput("theme_sort", "Sort Highest to Lowest", value = TRUE),
        checkboxInput("theme_show_labels", "Show Labels", value = TRUE)
      ),
      card(
        plotOutput("theme_plot"),
        textOutput("theme_summary")
      ),
      col_widths = c(4, 8)
    ),
  ),
  
  # Conclusion
  card(card_header(h5("Our results")),
  
  p("Although we observed relationships between CGPA and variables like stress, our results are not statistically significant. Based on our significant table, the p-values within the 95% CI reveal no significant conclusion.
  Additionally, inaccurate survey responses and external factors, like course difficulty and time management can influence our findings. Overall, academic success can depend on external factors beyond those investigated in our study."))
  
)

# Server
server <- function(input, output, session) {
  # Reset filtering/display controls to default values
  observeEvent(input$reset_filters, {
    # Reset filter
    updateSelectInput(session, "filter_variable", selected = "All respondents")
    
    # Reset graph display selection
    updateSelectInput(session, "graph_display", selected = "both")
    
  })
  
  # Filter respondents by specified performance factor
  filtered_data <- reactive({
    req(input$filter_variable)
    
    if (input$filter_variable == "All respondents"){
      return(survey)
    }
    
    theme_map <- c(
      "Extracurriculars/Commitments" = "Code1: Extracurriculars/\nCommitments",
      "Academics" = "Code 2: Academics",
      "Lifestyle/Health" = "Code 3: Lifestyle/Health",
      "Mental Health" = "Code 4: Mental Health"
    )
    
    pattern <- theme_keywords[[theme_map[[input$filter_variable]]]]
    
    matches <- grepl(
      pattern,
      survey$factors_affecting_performance,
      ignore.case = TRUE
    )
    
    survey[matches, , drop = FALSE]
    
  })
  
  
  # Display number of respondents in selected subgroup
  output$respondent_count <- renderText({
    sprintf(
      "Showing %d of %d respondents",
      nrow(filtered_data()),
      nrow(survey)
    )
  })
  
  { 
    #Graph 1
    responses <- reactive({
      subset(
        filtered_data(),
        perceived_stress %in% 1:10 & is.finite(CGPA_numeric)
      )
    })
    
    variable_chosen <- reactive({
      responses()[[input$variable]]
    })
    info <- reactive(var_info[[input$variable]])
      
    cgpa <- reactive(responses()$CGPA_numeric)
    
    output$stress_plot <- renderPlot({
      variable <- variable_chosen()
      cgpa <- cgpa()
      validate(need(length(variable) > 0, "No complete responses are available."))
      par(bg = "#26222B", col.axis = "#D8D8D8", col.lab = "#D8D8D8",
          col.main = "#D8D8D8", fg = "#D8D8D8")
      point_x <- variable
      if (input$show_overlap) {
        groups <- split(seq_along(variable), interaction(variable, cgpa, drop = TRUE))
        for (rows in groups) {
          if (length(rows) > 1) {
            point_x[rows] <- variable[rows] + seq(-0.22, 0.22, length.out = length(rows))
          }
        }
      }
      
      y_limits <- c(input$axis_scale, 4)
      plot(
        variable, cgpa, type = "n",
        main = info()$title,
        xlab = info()$xlabel,
        ylab = "Estimated CGPA (midpoint of reported range)",
        xlim = c(0.6, 10.4), ylim = y_limits,
        xaxt = "n", yaxs = "i", las = 1
      )
      axis(1, at = 1:10)
      
      if (input$show_trend && length(unique(variable)) > 1 && length(variable) > 2) {
        model <- lm(CGPA_numeric ~ variable, data = responses())
        x <- seq(min(variable), max(variable), length.out = 100)
        fit <- predict(model, data.frame(variable = x), interval = "confidence")
        
        polygon(
          c(x, rev(x)), c(fit[, "lwr"], rev(fit[, "upr"])),
          col = adjustcolor(input$line_colour, alpha.f = 0.2), border = NA
        )
        lines(x, fit[, "fit"], col = input$line_colour, lwd = 2)
      }
      
      points(
        point_x, cgpa, pch = 19,
        cex = if (input$show_overlap) 0.8 else 1.1,
        col = adjustcolor(input$point_colour, alpha.f = 0.75)
      )
    })
    
    # Bottom text
    output$reading_note <- renderText({ info()$note })
    
    #P-Test Table
    output$corr_table <- renderTable(corr_table, digits = 4)
    output$testing_note <- renderText({ info()$ptestNote })
    
    
  }
    # Graph 2
    theme_data <- reactive({
      df <- compute_theme_counts(filtered_data())
      if (input$theme_sort) {
        df <- df[order(df$n), ]
      } else {
        df <- df[nrow(df):1, ]
      }
      df
    })
    
    output$theme_plot <- renderPlot({
      df <- theme_data()
      par(bg = "#26222B", col.axis = "#D8D8D8", col.lab = "#D8D8D8",
          col.main = "#D8D8D8", fg = "#D8D8D8", mar = c(4.5, 15, 3, 4))
      
      vals <- if (input$theme_metric == "pct") df$percentage else df$n
      xlab_txt <- if (input$theme_metric == "pct") "Percentage (%)" else "Number of Responses"
      
      bp <- barplot(
        vals,
        names.arg = df$theme,
        horiz = TRUE,
        las = 1,
        col = adjustcolor(input$theme_bar_colour, alpha.f = 0.85),
        border = NA,
        xlim = c(0, max(vals) * 1.25),
        xlab = xlab_txt,
        main = "Themes in Written Responses"
      )
      
      if (input$theme_show_labels) {
        text(vals, bp, labels = paste0(df$n, " (", df$percentage, "%)"),
             pos = 4, col = "#D8D8D8", cex = 0.9)
      }
    })
    
    output$theme_summary <- renderText({
      df <- theme_data()
      top <- df[which.max(df$n), ]
      clean_top <- sub("^Code [0-9]+: ", "", top$theme)
      
      paste0(
        "When students explained in their own words what affects their grades, ",
        clean_top, " came up the most (", top$n, " out of ", df$n_resp[1],
        " students who answered, or ", top$percentage,
        "%). Because students could mention more than one factor, these bars show ",
        "how often each topic came up rather than splitting people into separate groups."
      )
    })
}

# Run 
shinyApp(ui = ui, server = server)

