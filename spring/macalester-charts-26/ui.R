# Load Packages required
library(shiny)
library(shinythemes)
library(tidyverse)
library(bslib)
library(reactable)
library(shinyWidgets)

conf_opp <- c("Olaf", "Scholastica", "Gustavus", "Bethel", "Concordia", "Marys", "Carleton", "Johns",
              "Augsburg", "Hamline" )
rs_opp <- c("Loras", "Mary-Hardin-Baylor", "Morris", "Dominican", "Ripon", "Vassar", "River-Falls",
            "Stout", "Knox", "Amherst", "Elmhurst", "Bates", "Northwestern", "Olaf", "Scholastica", 
            "Gustavus", "Bethel", "Concordia", "Northwestern-2", "Marys", "Carleton", "Johns",
            "Morris-2", "Morris-Jv", "Bethany-Lutheran", "Augsburg", "Hamline")
ps_opp <- c("Johns-2", "Marys-2", "Johns-3", "Whitewater", "Whitewater-2", "Luther")

# Making categorical variables in data factors
factorize <- function(df) {
  df |> 
    mutate(time_through = as.factor(time_through),
           count_cat = fct_relevel(count_cat, c("ahead", "even", "behind")),
           pitch_type_cat = fct_relevel(pitch_type_cat, c("fast", "break", "off")),
           pitch_type = fct_relevel(pitch_type, c("FF", "SI", "FC", "SL", "CB", "CH", "SP")),
           opponent = fct_relevel(opponent, unique(opponent))) |> 
    mutate(across(where(is.character), as.factor))
}

# Reading in original chart data, mutating factors to align
chart <- read_csv("pitching/charts.csv") |> 
  factorize()

chart_hitting <- read_csv("hitting/charts.csv") |> 
  factorize()
# Reading in results logical data, mutating factors to match
results <- read_csv("pitching/results.csv") |> 
  factorize()

results_hitting <- read_csv("hitting/results.csv") |> 
  factorize()

# Reading in pitches logical data, mutating factors to match
pitches <- read_csv("pitching/pitches.csv") |> 
  factorize()

pitches_hitting <- read_csv("hitting/pitches.csv") |> 
  factorize()

# Reading in xwOBA table for display
xwOBA <- read_csv("xwOBA.csv") |> 
  mutate(across(where(is.character), as.factor))

# Create vectors of pitchers, hitters, and the splits
pitchers <- c(levels(pitches$pitcher))
hitters <- c(levels(pitches_hitting$hitter))
splits <- c("Platoon", "Count", "Pitch Type", "Opponent", "Time Through", "Runners On", "Start")
splits_values <- c("handedness", "count", "pitch_type", "opponent", "time_through", "runners_on", "start")

# Define layout for the pitching page
pitching <- fluidPage(
  br(),
  fluidRow(
    column(width = 2,
           checkboxInput("confOpp", "Conference", FALSE),
           style = 'padding:0px;'),
    column(width = 2,
           checkboxInput("rsOpp", "Reg. Season", FALSE),
           style = 'padding:0px;'),
    column(width = 2,
           checkboxInput("psOpp", "Postseason", FALSE),
           style = 'padding:0px;')
  ),
  # Define sidebar layout choices
  sidebarLayout(
    sidebarPanel(
      # Dropdown multi-select for pitcher filter
      virtualSelectInput("pitcherName", "Choose a pitcher", pitchers,
                         selected = pitchers, multiple = T, optionsCount = 8, dropboxWrapper = "body"
      ),
      # Dropdown multi-select for opponent filter
      virtualSelectInput("pitcherOpponents", "Filter Opponents", levels(pitches$opponent), 
                         selected = levels(pitches$opponent), multiple = T, optionsCount = 7, 
                         inline = F, dropboxWrapper = "body"),
      # Checkbox inputs for splits, default is nothing
      checkboxGroupInput("pitcherSplit", "Choose split(s)", choiceNames = splits, 
                         choiceValues =  splits_values), 
      # Checkbox for simplifying counts and pitch type, default is true
      checkboxInput("pitcherSimplify", "Simplify count and type?", value = T),
      width = 3
    ),
    # Layout of the output tables
    mainPanel(
      h4("Standard"),
      tableOutput("PA_basic"),
      h4("Advanced"),
      tableOutput("PA_adv"),
      h4("Batted Ball"),
      tableOutput("batted_ball"), 
      h4("Pitch-Level"),
      tableOutput("pitches")
    )
  )
)

hitting <- fluidPage(
  br(),
  # Define sidebar layout choices
  sidebarLayout(
    sidebarPanel(
      # Dropdown to filter hitters
      virtualSelectInput("hitterName", "Choose a hitter", hitters,
                         selected = hitters, multiple = T, optionsCount = 7, dropboxWrapper = "body"),
      # Dropdown to filter opponents
      virtualSelectInput("hitterOpponents", "Filter Opponents", levels(pitches_hitting$opponent), 
                         selected = levels(pitches_hitting$opponent), multiple = T, optionsCount = 7, 
                         inline = F, dropboxWrapper = "body"),
      # Checkbox to choose splits
      checkboxGroupInput("hitterSplit", "Choose split(s)", choiceNames = splits, 
                         choiceValues =  splits_values), 
      # Checkbox to simplify count and pitch type
      checkboxInput("hitterSimplify", "Simplify cateogories?", value = T),
      width = 3
    ),
    # Layout for tables on page
    mainPanel(
      h4("Standard"),
      tableOutput("PA_basic_hitting"),
      h4("Advanced"),
      tableOutput("PA_adv_hitting"),
      h4("Batted Ball"),
      tableOutput("batted_ball_hitting"),
      h4("Pitch-Level"),
      tableOutput("pitches_hitting")
    )
  )
)

# Displaying the full chart on its own tab
fullChart <- fluidPage(
  br(),
  mainPanel(
    reactableOutput("fullChart"),
    width = 12
  )
)

# Layout for the batted ball
battedBall <- fluidPage(
  br(),
  # Layout for sidebar options
  sidebarLayout(
    sidebarPanel(
      # Dropdown for pitcher select
      virtualSelectInput("nameBBE", "Choose a pitcher", pitchers,
                         selected = pitchers, multiple = T, optionsCount = 7),
      # Dropdown for opponent select
      virtualSelectInput("oppBBE", "Filter Opponents", levels(pitches$opponent), 
                         selected = levels(pitches$opponent), multiple = T, optionsCount = 6),
      # Filter for contact direction
      selectInput("directionBBE", "Contact Direction", c("PULLED", "MIDDLE", "OPPOSITE"),
                  selected = c("PULLED", "MIDDLE", "OPPOSITE"), multiple = T),
      # Puts both options in one row on sidebar
      fluidRow(
        column(width = 4, 
               # Select Batter L/R
               checkboxGroupInput("handBBE",
                                  "Batter",
                                  c("L", "R"),
                                  selected = c("L", "R"))),
        column(width = 8,
               # Select hard hit
               checkboxGroupInput("HARDHIT_BBE",
                                  "Hard Hit",
                                  c(T, F),
                                  selected = c(T, F)))
      ),
      width = 3),
    mainPanel(tableOutput("resultsByBattedBall"))
  )
)

# Layout for xwOBA guts
xwOBA_tab <- fluidPage(
  br(),
  # Sets table and text layout in same row
  fluidRow(
    column(width = 7, tableOutput("xwOBA_tbl")),
    column(width = 4, h4("xwOBA is assigned based on the mean of each combination of 
                         contact type, direction and hard hit"))
  )
)

leaderboard <- fluidPage(
  br(),
  sidebarLayout(
    sidebarPanel(
      radioButtons("hitter_yes", NULL, c("Pitchers", "Hitters"), selected = "Pitchers"),
      fluidRow(
        column(width = 5, numericInput("minBF", "Min BF/PA", value = 10)),
        column(width = 5, numericInput("minP", "Min Pitches", value = 0))
      ),
      checkboxGroupInput("chooseCol", "Include", c("Standard", "Advanced", "Batted Ball", "Pitch-Level"),
                         selected = c("Standard", "Advanced", "Batted Ball", "Pitch-Level")),
      # Checkbox inputs for splits, default is nothing
      checkboxGroupInput("leaderboardSplit", "Choose split(s)", choiceNames = c("Pitch Type", "Platoon"), 
                         choiceValues = c("pitch_type", "handedness")),
      width = 3
    ),
    mainPanel(reactableOutput("leaderboard"), width = 9)
  )
)


# UI end, visuals and layout
ui <- fluidPage(
  div(
    # Add Macalester logo in top right
    tags$img(src = "logo.png", align = "right", height = "100px")
  ),
  tags$head(
    # Make font on column names Verdana
    tags$style(type="text/css", "th { font-family: 'Verdana'; font-size: 16px; }"),
    # Make font on sidebar Verdana
    tags$style(HTML(".well { font-family: 'Verdana'; font-size: 16px; }")),
    # Remove text wrapping, for K-BB
    tags$style(HTML("th { white-space: nowrap; }"))
  ),
  
  # Set bslib theme
  theme = bs_theme(preset = "journal",
                   bg = "#ebebeb",
                   fg = "#01426a",
                   primary = "#d44420",
                   heading_font = '"Verdana"',
                   base_font = "'Courier New', Courier, monospace"),
  title = "Mac Baseball Charts 2026",
  titlePanel("Mac Baseball 2026 Charts"),
  # Set tab structure in app
  navset_tab(
    nav_panel("Pitching", pitching),
    nav_panel("Hitting", hitting),
    nav_panel("Leaderboards", leaderboard),
    nav_panel("BBE Data", battedBall),
    nav_panel("xwOBA Guts", xwOBA_tab),
    nav_panel("Full Chart", fullChart)
  ))