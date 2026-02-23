# app.R — HW2 Shiny Portfolio Project (Single-file Shiny app)
# Dataset: Gapminder (public CSV)
# Source: https://raw.githubusercontent.com/resbaz/r-novice-gapminder-files/master/data/gapminder-FiveYearData.csv

library(shiny)
library(dplyr)
library(ggplot2)
library(scales)

gapminder <- read.csv(
  "https://raw.githubusercontent.com/resbaz/r-novice-gapminder-files/master/data/gapminder-FiveYearData.csv"
)

gapminder$continent <- as.factor(gapminder$continent)
gapminder$year <- as.integer(gapminder$year)

gdp_log_min <- floor(min(log10(gapminder$gdpPercap[gapminder$gdpPercap > 0]), na.rm = TRUE))
gdp_log_max <- ceiling(max(log10(gapminder$gdpPercap[gapminder$gdpPercap > 0]), na.rm = TRUE))

ui <- fluidPage(
  tags$head(
    tags$style(HTML("
      body { font-family: -apple-system, BlinkMacSystemFont, 'Segoe UI', Roboto, Arial, sans-serif; }
      .box {
        background: #f7f7f7; border: 1px solid #e6e6e6; border-radius: 10px;
        padding: 12px 14px; margin-top: 10px;
      }
    "))
  ),
  
  titlePanel("Global Development Explorer (Gapminder Dataset)"),
  
  sidebarLayout(
    sidebarPanel(
      width = 4,
      
      tags$div(
        class = "box",
        tags$b("How to use"),
        tags$ul(
          tags$li("Pick a year for the scatter view."),
          tags$li("Filter continents and adjust the GDP-per-person range."),
          tags$li("Switch to the trend view to compare life expectancy over time.")
        )
      ),
      
      checkboxGroupInput(
        inputId = "continents",
        label = "Select continents:",
        choices = sort(unique(as.character(gapminder$continent))),
        selected = sort(unique(as.character(gapminder$continent)))
      ),
      
      sliderInput(
        inputId = "year",
        label = "Select year:",
        min = min(gapminder$year),
        max = max(gapminder$year),
        value = max(gapminder$year),
        step = 5,
        sep = ""
      ),
      
      sliderInput(
        inputId = "gdp_range",
        label = "GDP per person range (log scale):",
        min = gdp_log_min,
        max = gdp_log_max,
        value = c(max(gdp_log_min, 2), min(gdp_log_max, 5)),  # safe defaults
        step = 0.5
      ),
      
      selectInput(
        inputId = "view",
        label = "Select visualization:",
        choices = c(
          "Scatter: GDP vs Life Expectancy" = "scatter",
          "Trend: Life Expectancy over Time" = "trend"
        )
      ),
      
      checkboxInput(
        inputId = "show_labels",
        label = "Label notable countries (top life expectancy & top GDP per person)",
        value = TRUE
      )
    ),
    
    mainPanel(
      width = 8,
      plotOutput("main_plot", height = "560px"),
      tags$br(),
      tags$div(class = "box", tags$b("Quick summary"), verbatimTextOutput("summary_text"))
    )
  )
)

server <- function(input, output, session) {
  
  filtered_data <- reactive({
    req(input$continents)
    
    gapminder %>%
      filter(continent %in% input$continents) %>%
      filter(is.finite(gdpPercap), gdpPercap > 0) %>%
      mutate(gdp_log10 = log10(gdpPercap)) %>%
      filter(gdp_log10 >= input$gdp_range[1], gdp_log10 <= input$gdp_range[2])
  })
  
  scatter_data <- reactive({
    filtered_data() %>% filter(year == input$year)
  })
  
  label_data <- reactive({
    df <- scatter_data()
    if (nrow(df) == 0) return(df)
    
    top_life <- df %>% arrange(desc(lifeExp)) %>% slice_head(n = 3)
    top_gdp  <- df %>% arrange(desc(gdpPercap)) %>% slice_head(n = 3)
    bind_rows(top_life, top_gdp) %>% distinct(country, .keep_all = TRUE)
  })
  
  output$main_plot <- renderPlot({
    
    if (input$view == "scatter") {
      
      df <- scatter_data() %>% filter(is.finite(lifeExp), is.finite(pop))
      
      validate(
        need(nrow(df) > 0,
             "No countries match your filters for this year. Try selecting more continents or widening the GDP range.")
      )
      
      p <- ggplot(df, aes(x = gdpPercap, y = lifeExp, size = pop, color = continent)) +
        geom_point(alpha = 0.7) +
        scale_x_log10(labels = label_number(scale_cut = cut_short_scale())) +
        scale_size_continuous(
          labels = label_number(scale_cut = cut_short_scale()),
          guide = guide_legend(title = "Population")
        ) +
        labs(
          title = paste0("GDP vs Life Expectancy (", input$year, ")"),
          subtitle = "GDP axis is log-scaled; point size = population; color = continent.",
          x = "GDP per person (log scale)",
          y = "Life expectancy (years)",
          color = "Continent"
        ) +
        theme_minimal(base_size = 14) +
        theme(plot.title = element_text(face = "bold"))
      
      if (isTRUE(input$show_labels)) {
        ld <- label_data()
        if (nrow(ld) > 0) {
          p <- p + geom_text(
            data = ld,
            aes(label = country),
            size = 3.5,
            vjust = -0.9,
            show.legend = FALSE
          )
        }
      }
      
      p
      
    } else {
      
      df <- filtered_data()
      
      validate(
        need(nrow(df) > 0,
             "No data match your filters. Try selecting more continents or widening the GDP range.")
      )
      
      trend <- df %>%
        group_by(continent, year) %>%
        summarise(mean_lifeExp = mean(lifeExp, na.rm = TRUE), .groups = "drop")
      
      ggplot(trend, aes(x = year, y = mean_lifeExp, color = continent)) +
        geom_line(linewidth = 1.1, alpha = 0.9) +
        geom_point(size = 2, alpha = 0.9) +
        scale_x_continuous(breaks = seq(min(gapminder$year), max(gapminder$year), by = 10)) +
        labs(
          title = "Life Expectancy Trends Over Time",
          subtitle = "Averages are computed within the selected GDP range and continents.",
          x = "Year",
          y = "Average Life Expectancy (years)",
          color = "Continent"
        ) +
        theme_minimal(base_size = 14) +
        theme(plot.title = element_text(face = "bold"))
    }
  })
  
  output$summary_text <- renderText({
    df <- scatter_data()
    if (nrow(df) == 0) return("No rows to summarize for the current filters.")
    
    paste(
      "Countries shown:", nrow(df),
      "\nAverage life expectancy:", round(mean(df$lifeExp, na.rm = TRUE), 1),
      "\nAverage GDP per person:", round(mean(df$gdpPercap, na.rm = TRUE))
    )
  })
}

shinyApp(ui = ui, server = server)