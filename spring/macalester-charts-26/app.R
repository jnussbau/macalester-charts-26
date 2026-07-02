
# Load Packages required
library(shiny)
library(shinythemes)
library(tidyverse)
library(bslib)
library(shinyWidgets)

# Oppnents we faced in chronological order for sorting purposes
opponents_chron <- c("Loras", "Mary-Hardin-Baylor", "Morris", "Dominican", "Ripon", "Vassar", "River-Falls",
                     "Stout", "Knox", "Amherst", "Elmhurst", "Bates", "Northwestern", "Olaf", "Scholastica", 
                     "Gustavus", "Bethel", "Concordia", "Northwestern-2", "Marys", "Carleton", "Johns",
                     "Morris-2", "Morris-Jv", "Bethany-Lutheran", "Augsburg", "Hamline", "Johns-2", 
                     "Marys-2", "Johns-3", "Whitewater", "Luther", "Whitewater-2")

# Making categorical variables in data factors
factorize <- function(df) {
  df %>% 
    mutate(across(where(is.character), as.factor)) %>% 
    mutate(time_through = as.factor(time_through),
           count_cat = fct_relevel(count_cat, c("ahead", "even", "behind")),
           pitch_type_cat = fct_relevel(pitch_type_cat, c("fast", "break", "off")),
           pitch_type = fct_relevel(pitch_type, c("FF", "SI", "FC", "SL", "CB", "CH", "SP")),
           opponent = fct_relevel(opponent, opponents_chron))
}

# Reading in original chart data, mutating factors to align
chart <- read_csv("pitching/charts.csv") %>% 
  factorize()

chart_hitting <- read_csv("hitting/charts.csv") %>% 
  factorize()
# Reading in results logical data, mutating factors to match
results <- read_csv("pitching/results.csv") %>% 
  factorize()

results_hitting <- read_csv("hitting/results.csv") %>% 
  factorize()

# Reading in pitches logical data, mutating factors to match
pitches <- read_csv("pitching/pitches.csv") %>% 
  factorize()

pitches_hitting <- read_csv("hitting/pitches.csv") %>% 
  factorize()

# Reading in xwOBA table for display
xwOBA <- read_csv("xwOBA.csv") %>% 
  mutate(across(where(is.character), as.factor))

# Create vectors of pitchers, hitters, and the splits
pitchers <- c(levels(pitches$pitcher))
hitters <- c(levels(pitches_hitting$hitter))
splits <- c("Platoon", "Count", "Pitch Type", "Opponent", "Time Through", "Runners On")
splits_values <- c("handedness", "count", "pitch_type", "opponent", "time_through", "runners_on")

# Creates the table under the basic heading in the main page
by_PA_basic <- function(df) {
  df %>% 
    summarise(AB = sum(ATBAT),
              BF = n(), 
              AVG = sum(HIT) / sum(ATBAT),
              OBP = mean(ONBASE),
              SLG = sum(TOTALBASES) / sum(ATBAT), 
              H = sum(HIT),
              `2B` = sum(DOUBLE), 
              `3B` = sum(TRIPLE), 
              HR = sum(HOMERUN), 
              K = sum(K), 
              BB = sum(BB), 
              HBP = sum(HBP)) %>% 
    select(-AB) %>% 
    mutate(across(c(AVG, OBP, SLG), formatSlash))

}

# Creates the table for the advanced heading on the main page
by_PA_adv <- function(df) {
    df %>% 
      summarise(wOBA = mean(wOBA),
                xwOBA = mean(xwOBA),
                `K%` = mean(K), 
                `BB%` = mean(BB), 
                `K-BB%` = `K%` - `BB%`, 
                `2/3%` = mean(`2/3`, na.rm = T),
                `LOB%` = (sum(HIT) + sum(BB) + sum(HBP) - sum(runs)) / (sum(HIT) + sum(BB) + sum(HBP) - 1.4 * sum(HOMERUN)),
                `RE24` = format(sum(`RE24`), nsmall = 1, digits = 1)
                ) %>% 
      mutate(across(c(where(is.double), -wOBA, -xwOBA, -`RE24`), scalePercent)) %>% 
      mutate(across(c(wOBA, xwOBA), formatSlash))

}

# Creates the table for the batted ball heading on the main page
batted_ball <- function(df) {
  df %>% 
    summarise(BBE = sum(BATTEDBALL),
              BABIP = (sum(HIT) - sum(HOMERUN)) / (sum(BATTEDBALL) - sum(HOMERUN)), 
              xwOBACON = mean(xwOBACON, na.rm = T),
              `FB%` = sum(FLYBALL) / BBE, 
              `LD%` = sum(LINEDRIVE) / BBE, 
              `GB%` = sum(GROUNDBALL) / BBE, 
              `HH%` = sum(hard_hit, na.rm  = T) / BBE,
              `PullAir%` = sum(PULLED & (LINEDRIVE|FLYBALL), na.rm = T) / BBE,
              `PullGB%` = sum(PULLED & GROUNDBALL) / sum(GROUNDBALL),
              `Pull%` = sum(PULLED, na.rm = T) / BBE
              ) %>% 
    mutate(BBE = as.integer(BBE),
           across(c(where(is.double), -BABIP, -xwOBACON), scalePercent),
           across(c(BABIP, xwOBACON), formatSlash)) 

}

# Creates the table for the Pitch-Level heading on the main page
by_pitch <- function(df) {
  df %>%
    summarise(p = n(),
              Velo = format(mean(velo, na.rm = T), digits = 1, nsmall = 1),
              `CSW%` = sum(CALLEDSTRIKE | WHIFF, na.rm = T) / p,
              `Whiff%` = mean(WHIFF, na.rm = T),
              `SwStr%` = sum(WHIFF, na.rm = T) / p,
              `Strike%` = 1 - mean(BALL),
              `Swing%` = mean(SWING),
              `FPSwing%` = mean(FPSwing, na.rm = T),
              `Waste%` = mean(WASTE)) %>% 
    mutate(`Use%` = round(p / sum(p), 3)) %>% 
    mutate(across(where(is.numeric) & !p & !Velo, scalePercent)) %>% 
    relocate(where(is.factor), p, `Use%`)

}

# Scale a decimal into a percentage rounded to 1 decimal place
scalePercent <- function(x) {
  format(100 * x, nsmall = 1, digits = 1)
}

# Turn a decimal into a slash number, rounding to 3 digits, stripping leading 0
formatSlash <- function(x) {
  sub1 <- x < 1
  x <- format(round(x, 3), nsmall = 3, digits = 3)
  newx <- if_else(sub1, str_sub(x, 2, 5), as.character(x))
  return(newx)
}

# Takes data, then groups it depending on which split is chosen
splitData <- function(df, split) {
  df %>% 
    group_by(pick( {{split}} ))
}

# Define layout for the pitching page
pitching <- fluidPage(
  br(),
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
      dataTableOutput("fullChart")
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
        column(width = 6, 
               # Select Batter L/R
               checkboxGroupInput("handBBE",
                                  "Batter",
                                  c("L", "R"),
                                  selected = c("L", "R"))),
        column(width = 6, 
               # Select pitcher L/R
               checkboxGroupInput("pitcherHandBBE",
                                  "Pitcher",
                                  c("L", "R"),
                                  selected = c("L", "R"))),
        column(width = 6,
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
    nav_panel("BBE Data", battedBall),
    nav_panel("xwOBA Guts", xwOBA_tab),
    nav_panel("Full Chart", fullChart)
  ))

# Server end of app
server <- function(input, output) {
  
    output$PA_basic <- renderTable({
      
      if (input$pitcherSimplify) {
        results <- results %>% mutate(pitch_type = pitch_type_cat, count = count_cat)
      }
      
      results %>% 
        filter(opponent %in% input$pitcherOpponents, 
               pitcher %in% input$pitcherName) %>% 
        splitData(input$pitcherSplit) %>% 
        by_PA_basic()
      
    }, align = "r", striped = T)
    
    output$batted_ball <- renderTable({
      
      if (input$pitcherSimplify) {
        results <- results %>% 
          mutate(pitch_type = pitch_type_cat, count = count_cat)
      }
      
      results %>% 
        filter(opponent %in% input$pitcherOpponents, 
               pitcher %in% input$pitcherName) %>% 
        splitData(input$pitcherSplit) %>% 
        batted_ball()
      
    }, align = "r", striped = T)
    
    output$PA_adv <- renderTable({
      if (input$pitcherSimplify) {
        results <- results %>% 
          mutate(pitch_type = pitch_type_cat, count = count_cat)
      }
      
      results %>% 
        filter(opponent %in% input$pitcherOpponents, 
               pitcher %in% input$pitcherName) %>% 
        splitData(input$pitcherSplit) %>% 
        by_PA_adv()
      
    }, align = "r", striped = T)
    
    output$pitches <- renderTable({
      if (input$pitcherSimplify) {
        
        pitches <- pitches %>% 
          mutate(pitch_type = pitch_type_cat, count = count_cat)
      }
      
      t <- pitches %>% 
        filter(opponent %in% input$pitcherOpponents, 
               pitcher %in% input$pitcherName) %>% 
        splitData(input$pitcherSplit) %>% 
        by_pitch()
      
      # Remove Use% if its 100%
      if (nrow(t) == 1) {
        t %>% 
          select(-`Use%`)
      } else {
        t
      }
      
    }, align = "r", striped = T)
    
    output$resultsByBattedBall <- renderTable({

        results %>% 
          filter(pitcher %in% input$nameBBE,
                 opponent %in% input$oppBBE,
                 hard_hit %in% input$HARDHIT_BBE,
                 contact_direction %in% input$directionBBE,
                 handedness %in% input$handBBE,
                 pitcher_hand %in% input$pitcherHandBBE,
                 !is.na(contact_type)) %>% 
         group_by(contact_type) %>% 
         summarise(BBE = n(),
                   wOBACON = mean(wOBA),
                   proj_wOBACON = mean(xwOBACON_no_dir, na.rm = T),
                   AVG = sum(HIT) / sum(ATBAT),
                   SLG = sum(TOTALBASES) / sum(ATBAT),
                   H = sum(HIT),
                   `2B` = sum(DOUBLE),
                   `3B` = sum(TRIPLE),
                   HR = sum(HOMERUN),
                   `HH%` = sum(hard_hit) / sum(BATTEDBALL),
                   `Pull%` = sum(PULLED, na.rm = T) / sum(BATTEDBALL),
                   `Middle%` = sum(MIDDLE, na.rm = T) / sum(BATTEDBALL),
                   `Opp%` = sum(OPPOSITE, na.rm = T) / sum(BATTEDBALL)) %>% 
         mutate(across(c(where(is.double), -wOBACON, -proj_wOBACON, -AVG, -SLG), scalePercent),
                across(c(wOBACON, proj_wOBACON, AVG, SLG), formatSlash)) 
     
    }, align = "r", striped = T)
    
    output$PA_basic_hitting <- renderTable({
      
      if (input$hitterSimplify) {
        results_hitting <- results_hitting %>% mutate(pitch_type = pitch_type_cat, count = count_cat)
      }
      
      results_hitting %>% 
        filter(opponent %in% input$hitterOpponents, 
               hitter %in% input$hitterName) %>% 
        splitData(input$hitterSplit) %>% 
        by_PA_basic() %>% 
        rename("PA" = BF)
      
    }, align = "r", striped = T)
    
    output$batted_ball_hitting <- renderTable({
      
      if (input$hitterSimplify) {
        results_hitting <- results_hitting %>% 
          mutate(pitch_type = pitch_type_cat, count = count_cat)
      }
      
      results_hitting %>% 
        filter(opponent %in% input$hitterOpponents, 
               hitter %in% input$hitterName) %>% 
        splitData(input$hitterSplit) %>%
        batted_ball()
      
    }, align = "r", striped = T)
    
    output$PA_adv_hitting <- renderTable({
      if (input$hitterSimplify) {
        results_hitting <- results_hitting %>% 
          mutate(pitch_type = pitch_type_cat, count = count_cat)
      }
      
      results_hitting %>% 
        filter(opponent %in% input$hitterOpponents, 
               hitter %in% input$hitterName) %>% 
        splitData(input$hitterSplit) %>%
        by_PA_adv()
      
    }, align = "r", striped = T)
    
    output$pitches_hitting <- renderTable({
      if (input$hitterSimplify) {
        pitches_hitting <- pitches_hitting %>% 
          mutate(pitch_type = pitch_type_cat, count = count_cat)
      }
      t <- pitches_hitting %>% 
        filter(opponent %in% input$hitterOpponents, 
               hitter %in% input$hitterName) %>% 
        splitData(input$hitterSplit) %>% 
        rename("WASTE" = CHASE) %>% 
        by_pitch() %>% 
        rename("Chase%" = `Waste%`)
      
      if (nrow(t) == 1) {
        t %>% 
          select(-`Use%`)
      } else {
        t
      }
      
    }, align = "r", striped = T)
    
    output$fullChart <- DT::renderDT({
      chart
    })
    
    output$xwOBA_tbl <- renderTable({
      
      xwOBA %>% 
        mutate(sample = as.integer(sample),
               xwOBA = formatSlash(xwOBA))
      
      }, align = "r", striped = T)
}

shinyApp(ui = ui, server = server)
