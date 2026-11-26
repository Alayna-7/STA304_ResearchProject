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

# Thematic coding from our final report for filtering
keywords <- list(
  "Extracurriculars/Commitments" =
    "job|work(ing)?(part|full)|shift|club|sport|team|volunteer|extracurricular|commit|family|responsib|commut|internship|co-?op|society|practice",
  
  "Academics" =
    "course|class|exam|test|assignment|workload|difficult|professor|lecture|grade|homework|deadline|study|studying|major|program|content|midterm",
  
  "Lifestyle/Health" =
    "sleep|diet|eat|food|exercise|gym|sick|ill|health|tired|fatigue|injur|routine|social|friends|sociali|party|drink|time management",
  
  "Mental Health" =
    "depress|anxi|stress|mental|burn ?out|overwhelm|panic|therapy|adhd|motivat|lonel|sad|worr|pressure"
)

# UI design

ui <- page_fluid(
  h1(strong("STA304")),
  h4("Student Health & Academic Success"),
  theme = bs_theme(bg = "#211D25", fg = "#9F4A6C", 
                   card_bg = "#26222B", card_color = "#D8D8D8",
                   "font-size-base" = "0.8rem",
                   "h1-font-size" = "2.5rem",
                   "h4-font-size" = "1.5rem",
                   "h5-font-size" = "1.25rem"),
  # Introduction
  card(p("As UofT students, we know that academic success looks different for everyone. But what factors influecnes one's success? 
         We surveyed 58 STA304 students (through simple random sampling) to explore how lifestyle habits, stress, and socio-environmental factors relate to academic performance, 
         focusing on sleep, nutrition, physical activity, social influences, and climate conditions.",
        
        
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
      card(card_header(h5("Card 1")),
           checkboxInput("show_overlap", "Spread out overlapping dots", value = TRUE),
           checkboxInput("show_trend", "Show trend line", value = FALSE),
           radioButtons("axis_scale", "Y-axis scale",
                        choices = c("Full (0-4)" = "full", "Zoomed (1.5-4)" = "zoom"),
                        inline = TRUE),
           selectInput("point_colour", "Dot colour",
                       choices = c("Blue-Purple" = "#7e91fc", "Light Green" = "#60c498", "Cherry Red" = "#c46093", "Purple" = "#8b60c4"))         
           ),
      card(card_header(h5("Perceived stress vs estimated CGPA")),
           textOutput("stress_summary"),
           plotOutput("stress_plot"),
           textOutput("reading_note")
           ),
      col_widths = c(4, 8)
    )
  ),
  
  # Significance Testing
  card(p("Table + Explanation")),
  
  # Graph 2
  conditionalPanel(
    condition = "input.graph_display == 'both' || input.graph_display == 'graph2'",
    
    layout_columns(
      card(card_header(h5("Graph")),
      ),
      card(card_header(h5("Side"))
      ),
      col_widths = c(8, 4)
    )
  ),
  
  # Conclusion
  card(p("outro to study"))
  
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
    
    pattern <- keywords[[input$filter_variable]]
    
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
  
  { #Graph 1
    stress <- responses$perceived_stress
    cgpa <- responses$CGPA_numeric
    
    output$stress_plot <- renderPlot({
      
      # Retrieve respondents based on the subgroup (stress in this case)
      # filtered_data() updates based on whatever the user selects for the performance factor drop down.
      
      responses <- subset(
        filtered_data(),
        perceived_stress %in% 1:10 & is.finite(CGPA_numeric)
      )
      
      # Taking the variables from the filtered data set rather than
      # the original data set so the plot updates dynamically.
      stress <- responses$perceived_stress
      cgpa <- responses$CGPA_numeric
      
      
      validate(need(length(stress) > 0, "No complete responses are available."))
      par(bg = "#26222B", col.axis = "#D8D8D8", col.lab = "#D8D8D8",
          col.main = "#D8D8D8", fg = "#D8D8D8")
      point_x <- stress
      if (input$show_overlap) {
        groups <- split(seq_along(stress), interaction(stress, cgpa, drop = TRUE))
        for (rows in groups) {
          if (length(rows) > 1) {
            point_x[rows] <- stress[rows] + seq(-0.22, 0.22, length.out = length(rows))
          }
        }
      }
      
      y_limits <- if (input$axis_scale == "zoom") c(1.5, 4) else c(0, 4)
      plot(
        stress, cgpa, type = "n",
        main = "Perceived Stress vs Estimated CGPA",
        xlab = "Self-reported stress score (1–10)",
        ylab = "Estimated CGPA (midpoint of reported range)",
        xlim = c(0.6, 10.4), ylim = y_limits,
        xaxt = "n", yaxs = "i", las = 1
      )
      axis(1, at = 1:10)
      
      if (input$show_trend && length(unique(stress)) > 1 && length(stress) > 2) {
        model <- lm(CGPA_numeric ~ perceived_stress, data = responses)
        x <- seq(min(stress), max(stress), length.out = 100)
        fit <- predict(model, data.frame(perceived_stress = x), interval = "confidence")
        
        polygon(
          c(x, rev(x)), c(fit[, "lwr"], rev(fit[, "upr"])),
          col = adjustcolor("#FFF", alpha.f = 0.2), border = NA
        )
        lines(x, fit[, "fit"], col = "#FFF", lwd = 2)
      }
      
      points(
        point_x, cgpa, pch = 19,
        cex = if (input$show_overlap) 0.8 else 1.1,
        col = adjustcolor(input$point_colour, alpha.f = 0.75)
      )
    })
    
    output$stress_summary <- renderText({
    
      # Retrieve respondents based on the subgroup (stress in this case)
      # filtered_data() updates based on whatever the user selects for the performance factor dropdown.
      
      responses <- subset(
        filtered_data(),
        perceived_stress %in% 1:10 & is.finite(CGPA_numeric)
      )
      
      # Taking the variables from the filtered data set rather than
      # the original data set so the plot updates dynamically.
      # - same thing we did above, except redefined for both functions
      stress <- responses$perceived_stress
      cgpa <- responses$CGPA_numeric
      
      n <- length(stress)
      if (n < 3 || length(unique(stress)) < 2 || length(unique(cgpa)) < 2) {
        return(sprintf(
          "There are %d complete responses. There is too little variation or too few responses to assess the relationship.", n
        ))
      }
      
      result <- cor.test(stress, cgpa, method = "pearson")
      r <- unname(result$estimate)
      
      direction <- if (r < 0) {
        "Higher stress scores tended to go with lower estimated CGPAs."
      } else if (r > 0) {
        "Higher stress scores tended to go with higher estimated CGPAs."
      } else {
        "There was no linear trend between stress and estimated CGPA."
      }
      
      evidence <- if (result$p.value >= 0.05) {
        "The data do not provide clear evidence of a linear relationship."
      } else {
        "The data provide evidence of a linear relationship. The survey alone cannot establish cause and effect."
      }
      
      sprintf("Among the %d respondents shown, the correlation was %.2f. %s %s",
              n, r, direction, evidence)
    })
    
    output$reading_note <- renderText({
      overlap <- if (input$show_overlap) {
        "Identical responses are spread slightly left and right so they can be seen."
      } else {
        "Respondents with the same stress score and CGPA range appear at the same position."
      }
      paste("Each dot represents one respondent.", overlap,
            "CGPA is shown at the midpoint of the reported range.")
    })
  }
}

# Run 
shinyApp(ui = ui, server = server)

