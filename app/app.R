library(shiny)
library(dplyr)
library(DT)

# Replace with your actual GitHub username and repository name
DATA_URL <- https://github.com/Crice1620/college_baseball"

ui <- fluidPage(
  titlePanel("NCAA D-I Baseball Bracketology & Team Sheets"),
  
  fluidRow(
    column(12, textOutput("last_updated_text"), br())
  ),
  
  tabsetPanel(
    tabPanel("Projected Field of 64",
      br(),
      DTOutput("field_table")
    ),
    tabPanel("Top 16 Regional Hosts",
      br(),
      DTOutput("hosts_table")
    ),
    tabPanel("Bubble Watch (Last 4 In / First 4 Out)",
      br(),
      DTOutput("bubble_table")
    ),
    tabPanel("Full Nitty Gritty Team Sheets",
      br(),
      DTOutput("full_table")
    )
  )
)

server <- function(input, output, session) {
  bracket_data <- reactive({
    read.csv(DATA_URL, stringsAsFactors = FALSE)
  })
  
  output$last_updated_text <- renderText({
    df <- bracket_data()
    paste0("Season: ", df$season[1], " | Last Updated: ", df$last_updated[1])
  })
  
  output$field_table <- renderDT({
    bracket_data() %>%
      filter(in_field == 1) %>%
      select(
        Seed = overall_seed, Line = regional_seed_line, Team = team_name,
        Conf = conference, Status = status, Record = wins, Losses = losses,
        RPI = rpi_rank, SOS = sos_rank, DSR = dsr_rank, Q1, Q2, Q3, Q4,
        `At-Large %` = at_large_prob, `Host %` = host_prob
      ) %>%
      datatable(options = list(pageLength = 64), rownames = FALSE)
  })
  
  output$hosts_table <- renderDT({
    bracket_data() %>%
      filter(projected_host == 1) %>%
      select(
        `National Seed` = overall_seed, Team = team_name, Conf = conference,
        Wins = wins, Losses = losses, RPI = rpi_rank, SOS = sos_rank,
        DSR = dsr_rank, Q1, Q2, `Host %` = host_prob
      ) %>%
      datatable(options = list(pageLength = 16), rownames = FALSE)
  })
  
  output$bubble_table <- renderDT({
    bracket_data() %>%
      filter(status %in% c("Last Four In", "First Four Out", "Next Four Out")) %>%
      select(
        Status = status, Team = team_name, Conf = conference,
        Wins = wins, Losses = losses, RPI = rpi_rank, SOS = sos_rank,
        DSR = dsr_rank, Q1, Q2, Q3, Q4, `At-Large %` = at_large_prob
      ) %>%
      datatable(options = list(pageLength = 15), rownames = FALSE)
  })
  
  output$full_table <- renderDT({
    bracket_data() %>%
      arrange(rpi_rank) %>%
      select(
        RPI = rpi_rank, Team = team_name, Conf = conference,
        Wins = wins, Losses = losses, `RPI Val` = rpi, SOS = sos_rank,
        DSR = dsr_rank, Q1, Q2, Q3, Q4, `Avg W` = avg_rpi_win, `Avg L` = avg_rpi_loss,
        Road = road_record, Neutral = neutral_record
      ) %>%
      datatable(options = list(pageLength = 50), rownames = FALSE)
  })
}

shinyApp(ui, server)
