library(shiny)
library(tidyverse)
library(janitor)
library(plotly)
library(shinythemes)

data <- read_csv("https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2025/2025-10-28/prizes.csv")

clean_data <- data %>%
  clean_names() %>%
  mutate(
    across(where(is.character), str_trim),
    prize_year = as.numeric(prize_year),
    prize_genre = as.character(prize_genre),
    prize_genre = str_trim(prize_genre),
    prize_genre = ifelse(prize_genre == "", NA, prize_genre),
    gender = as.factor(gender),
    prize_name = as.factor(prize_name)
  ) %>%
  drop_na(prize_year) %>%
  drop_na(prize_genre)   


ui <- fluidPage(
  theme = shinytheme("cosmo"),
  titlePanel("Literary Prize Explorer — Interactive Dashboard"),
  tabsetPanel(
    tabPanel("Dataset Overview",
             h3("Cleaned Prize Dataset"),
             br(),
             fluidRow(
               column(4,
                      h4("Summary Stats"),
                      verbatimTextOutput("summary_stats")
               ),
               column(8,
                      h4("Preview (first 30 rows)"),
                      tableOutput("table")
               )
             )
    ),
    tabPanel("Prizes by Year",
             sidebarLayout(
               sidebarPanel(
                 sliderInput("year_range", "Select Prize Year Range:",
                             min(clean_data$prize_year),
                             max(clean_data$prize_year),
                             value = c(1980, 2025)),
                 selectInput("select_genre", "Filter by Genre:",
                             choices = c("All", sort(unique(clean_data$prize_genre)))),
                 selectInput("select_gender", "Filter by Gender:",
                             choices = c("All", sort(unique(clean_data$gender))))
               ),
               mainPanel(
                 h3("Prize Count Over Time"),
                 plotlyOutput("year_plot")
               )
             )
    ),
    tabPanel("Genre Breakdown",
             h3("Genre Distribution Over the Years"),
             plotlyOutput("genre_stack")
    ),
    tabPanel("Gender Analysis",
             h3("Gender Differences in Prize Years"),
             
             fluidRow(
               column(6,
                      h4("Density Plot"),
                      plotlyOutput("gender_density")
               ),
               column(6,
                      h4("Counts by Gender"),
                      plotOutput("gender_count")
               )
             )
    )
  )
)

server <- function(input, output) {
  output$summary_stats <- renderPrint({
    summary(clean_data)
  })
  output$table <- renderTable({
    head(clean_data, 30)
  })
  filtered_data <- reactive({
    dat <- clean_data
    dat <- dat %>%
      filter(prize_year >= input$year_range[1],
             prize_year <= input$year_range[2])
    if (input$select_genre != "All") {
      dat <- dat %>% filter(prize_genre == input$select_genre)
    }
    if (input$select_gender != "All") {
      dat <- dat %>% filter(gender == input$select_gender)
    }
    dat
  })
  
  output$year_plot <- renderPlotly({
    plot_data <- filtered_data() %>% count(prize_year)
    if (nrow(plot_data) == 0) {
      return(NULL)
    }
    p <- ggplot(plot_data, aes(prize_year, n)) +
      geom_line(color = "steelblue") +
      geom_point(size = 2) +
      labs(x = "Year", y = "Number of Prizes",
           title = "Prize Count Over Time")
    ggplotly(p)
  })
  output$genre_stack <- renderPlotly({
    plot_data <- clean_data %>% count(prize_year, prize_genre)
    p <- ggplot(plot_data, aes(prize_year, n, fill = prize_genre)) +
      geom_col() +
      labs(title = "Stacked Genre Counts Over Time",
           x = "Year", y = "Count",
           fill = "Genre")
    ggplotly(p)
  })
  output$gender_density <- renderPlotly({
    p <- ggplot(clean_data, aes(prize_year, fill = gender)) +
      geom_density(alpha = 0.5) +
      labs(x = "Prize Year", y = "Density",
           title = "Gender Density Across Prize Years")
    ggplotly(p)
  })
  output$gender_count <- renderPlot({
    clean_data %>%
      count(gender) %>%
      ggplot(aes(gender, n, fill = gender)) +
      geom_col() +
      labs(title = "Total Count by Gender") +
      theme_minimal()
  })
}

shinyApp(ui = ui, server = server)
