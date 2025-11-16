library(shiny)
library(dplyr)
library(ggplot2)
library(readr)

prizes <- read_csv("prizes_clean.csv")

# Part of UI
ui <- navbarPage(
  "British Literary Prizes (1990–2022)",
# "Overview"
  tabPanel(
    "Overview",
    sidebarLayout(
      sidebarPanel(
        selectInput(
          inputId = "genre",
          label  = "Prize genre:",
          choices  = c("All", sort(unique(prizes$prize_genre))),
          selected = "All"
        ),
        selectInput(
          inputId = "ethnicity",
          label  = "Ethnicity (macro):",
          choices  = c("All", sort(unique(prizes$ethnicity_macro))),
          selected = "All"
        ),
        sliderInput(
          inputId = "top_n_inst",
          label   = "Number of institutions to show:",
          min     = 5,
          max     = 50,
          value   = 20,
          step    = 5
        )
      ),
      mainPanel(
        p(
          "Use the filters on the left to select prize genre and broad ethnicity group.",
          "The plot shows the institutions with the most prizes under the current filters."
        ),
        h3("Top institutions by number of prizes"),
        plotOutput("inst_plot"),
        h4("Counts by prize genre & ethnicity"),
        tableOutput("summary_table"),
        br(),
        textOutput("overview_text")
      )
    )
  ),
  
# "Genre over time"
  tabPanel(
    "Genre over time",
    sidebarLayout(
      sidebarPanel(
        selectInput(
          inputId = "genre_time",
          label   = "Choose a prize genre:",
          choices = sort(unique(prizes$prize_genre))
        )
      ),
      mainPanel(
        p("This page shows how often a specific prize genre appears over time.",
          "Use the drop-down menu to choose a genre."
        ),
        h3("Number of prizes over time"),
        plotOutput("genre_time_plot")
      )
    )
  ),
  
  #  "Role & residence"
  tabPanel(
    "Role & residence",
    sidebarLayout(
      sidebarPanel(
        checkboxGroupInput(
          inputId = "role",
          label   = "Person role:",
          choices = sort(unique(prizes$person_role)),
          selected = sort(unique(prizes$person_role))
        )
      ),
      mainPanel(
        p("This page compares how different roles (e.g., winners, shortlisted) are distributed",
          "by whether people are UK residents."
        ),
        h3("Counts by UK residence and role"),
        plotOutput("role_res_plot")
      )
    )
  ),
  
  # "Top people"
  tabPanel(
    "Top people",
    sidebarLayout(
      sidebarPanel(
        sliderInput(
          inputId = "top_n_people",
          label   = "Number of people to show:",
          min     = 5,
          max     = 30,
          value   = 10,
          step    = 1
        )
      ),
      mainPanel(
        h3("Most frequently awarded people (under current filters)"),
        plotOutput("people_plot")
      )
    )
  )
)

# Part of Server 部分
server <- function(input, output, session) {
  filtered_data <- reactive({
    d <- prizes
    if (input$genre != "All") {
      d <- d |> filter(prize_genre == input$genre)
    }
    if (input$ethnicity != "All") {
      d <- d |> filter(ethnicity_macro == input$ethnicity)
    }
    d
  })
  output$inst_plot <- renderPlot({
    filtered_data() |>
      count(degree_institution, sort = TRUE) |>
      head(input$top_n_inst) |>
      ggplot(aes(x = reorder(degree_institution, n), y = n)) +
      geom_col() +
      coord_flip() +
      labs(
        x = "Degree institution",
        y = "Number of prizes"
      )
  })
  output$summary_table <- renderTable({
    filtered_data() |>
      count(prize_genre, ethnicity_macro, name = "n")
  })
  output$genre_time_plot <- renderPlot({
    prizes |>
      filter(prize_genre == input$genre_time) |>
      count(prize_year, name = "n") |>
      ggplot(aes(x = prize_year, y = n)) +
      geom_line() +
      geom_point() +
      labs(
        x = "Prize year",
        y = "Number of prizes"
      )
  })
  output$role_res_plot <- renderPlot({
    prizes |>
      filter(person_role %in% input$role) |>
      count(uk_residence, person_role, name = "n") |>
      ggplot(aes(x = uk_residence, y = n, fill = person_role)) +
      geom_col(position = "dodge") +
      labs(
        x = "UK residence",
        y = "Count"
      )
  })

  output$people_plot <- renderPlot({
    filtered_data() |>
      count(name, sort = TRUE) |>
      head(input$top_n_people) |>
      ggplot(aes(x = reorder(name, n), y = n)) +
      geom_col() +
      coord_flip() +
      labs(
        x = "Person name",
        y = "Number of prize records"
      )
  })
  output$overview_text <- renderText({
    d <- filtered_data()
    n_prizes  <- nrow(d)
    n_inst    <- d |> distinct(degree_institution) |> nrow()
    n_people  <- d |> distinct(name) |> nrow()
    
    paste0(
      "Under the current filters, there are ",
      n_prizes, " prize records from ",
      n_inst, " institutions and ",
      n_people, " people."
    )
  })
}

shinyApp(ui = ui, server = server)
