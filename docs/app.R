library(shiny)
library(tidyverse)
library(RTextTools)
library(lubridate)

data(NYTimes)
headlines <- NYTimes |>
  mutate(Year = year(dmy(Date))) |>
  select(Year, Title)

ui <- fluidPage(
  titlePanel("Occurrence of given word in NYT headlines (1996-2006)"),
  sidebarLayout(
    sidebarPanel(
      textInput(
        inputId = "text",
        label = "Enter one or more words (separated by commas)"
      )
    ),
    mainPanel(
      plotOutput("wordPlot")
    )
  )
)

server <- function(input, output) {

  words <- reactive({
    w <- str_split_1(str_to_lower(input$text), "[,\\s]+")
    unique(w[w != ""])
  })

  word_counts <- reactive({
    req(length(words()) > 0)

    map(words(), \(w) {
      pattern <- regex(paste0("\\b", str_escape(w), "\\b"), ignore_case = TRUE)

      headlines |>
        group_by(Year) |>
        summarize(count = sum(str_detect(Title, pattern), na.rm = TRUE)) |>
        mutate(Word = w)
    }) |>
      list_rbind()
  })
  
  output$wordPlot <- renderPlot({
    word_counts() |>
      ggplot(aes(x = Year, y = count, color = Word)) +
      geom_line() +
      scale_x_continuous(breaks = 1996:2006) +
      labs(x = "Year", y = "Count")
  })
}

shinyApp(ui = ui, server = server)