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
    note  = "Stress Example"
  ),
  sleep_time = list(
    title = "Sleep vs Estimated CGPA",
    xlabel  = "Hours of Sleep per Night",
    note  = "Sleep Example"
  ),
  exercise_time = list(
    title = "Exercise vs Estimated CGPA",
    xlabel  = "Hours spent Exercising",
    note  = "Exercise Example"
  ),
  eating_quality = list(
    title = "Eating Quality vs Estimated CGPA",
    xlabel  = "Self-Reported Eating Quality",
    note  = "Eating Example"
  ),
  study_time = list(
    title = "Hours Studying vs Estimated CGPA",
    xlabel  = "Hours spent Studying",
    note  = "Studing Example"
  ),
  social_satisfaction = list(
    title = "Social Satisfaction vs Estimated CGPA",
    xlabel  = "Social Satisfaction",
    note  = "Social Example"
  ),
  weather_negatively = list(
    title = "Weather Effect vs Estimated CGPA",
    xlabel  = "Weather Negatively",
    note  = "Weather Example"
  )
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
  
  # Graph 1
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
  
  # Significance Testing
  card(p("Table + Explanation")),
  
  # Graph 2
  layout_columns(
    card(card_header(h5("Graph")),
    ),
    card(card_header(h5("Side"))
    ),
    col_widths = c(8, 4)
  ),
  
  # Conclusion
  card(p("outro to study"))
  
)

# Server
server <- function(input, output) {
  { 
    #Graph 1
    
    variable_chosen <- reactive({
      responses[[input$variable]]
    })
    info <- reactive(var_info[[input$variable]])
      
    cgpa <- responses$CGPA_numeric
    
    output$stress_plot <- renderPlot({
      variable <- variable_chosen()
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
        model <- lm(CGPA_numeric ~ variable, data = responses)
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
  }
}

# Run 
shinyApp(ui = ui, server = server)

