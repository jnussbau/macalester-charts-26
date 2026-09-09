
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
chart <- read_csv("pitching/charts.csv")  |>  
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
splits <- c("Platoon", "Count", "Pitch Type", "Opponent", "Time Through", "Runners On")
splits_values <- c("handedness", "count", "pitch_type", "opponent", "time_through", "runners_on")

# Creates the table under the basic heading in the main page
by_PA_basic <- function(df) {
  df |> 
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
              HBP = sum(HBP)) |> 
    select(-AB) |> 
    mutate(across(c(AVG, OBP, SLG), formatSlash))

}

# Creates the table for the advanced heading on the main page
by_PA_adv <- function(df) {
    df |> 
      summarise(wOBA = mean(wOBA),
                xwOBA = mean(xwOBA),
                `K%` = mean(K), 
                `BB%` = mean(BB), 
                `K-BB%` = `K%` - `BB%`, 
                `2/3%` = mean(`2/3`, na.rm = T),
                `LOB%` = (sum(HIT) + sum(BB) + sum(HBP) - sum(runs)) / (sum(HIT) + sum(BB) + sum(HBP) - 1.4 * sum(HOMERUN)),
                `RE24` = format(sum(`RE24`), nsmall = 1, digits = 1)
                ) |> 
      mutate(xERA = round(-10.1 + (41.8 * xwOBA), 2)) |> 
      mutate(across(c(where(is.double), -wOBA, -xwOBA, -`RE24`, -xERA), scalePercent)) |> 
      mutate(across(c(wOBA, xwOBA), formatSlash))

}

# Creates the table for the batted ball heading on the main page
batted_ball <- function(df) {
  df |> 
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
              ) |> 
    mutate(BBE = as.integer(BBE),
           across(c(where(is.double), -BABIP, -xwOBACON), scalePercent),
           across(c(BABIP, xwOBACON), formatSlash)) 

}

# Creates the table for the Pitch-Level heading on the main page
by_pitch <- function(df) {
  df |>
    summarise(p = n(),
              Velo = format(mean(velo, na.rm = T), digits = 1, nsmall = 1),
              `CSW%` = sum(CALLEDSTRIKE | WHIFF) / p,
              `Whiff%` = sum(WHIFF) / sum(SWING),
              `SwStr%` = sum(WHIFF) / p,
              `Strike%` = 1 - mean(BALL),
              `Swing%` = mean(SWING),
              `FPSwing%` = mean(FPSwing, na.rm = T),
              `Waste%` = mean(WASTE)) |> 
    mutate(`Use%` = round(p / sum(p), 3)) |> 
    mutate(across(where(is.numeric) & !p & !Velo, scalePercent)) |> 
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
  df |> 
    group_by(pick( {{split}} ))
}

# Splits for Leaderboard including name
splitDataLeaderboard <- function(df, split) {
  df |> 
    group_by(pitcher, pick( {{split}} ))
}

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
      reactableOutput("fullChart")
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

pitchingLeaders <- fluidPage(
  br(),
  sidebarLayout(
    sidebarPanel(
      fluidRow(
        column(width = 5, numericInput("minBF", "Min BF", value = 10)),
        column(width = 5, numericInput("minP", "Min Pitches", value = 0))
        ),
      checkboxGroupInput("chooseCol", "Include", c("Standard", "Advanced", "Batted Ball", "Pitch-Level"),
                         selected = c("Standard", "Advanced", "Batted Ball", "Pitch-Level")),
      # Checkbox inputs for splits, default is nothing
      checkboxGroupInput("leaderboardSplit", "Choose split(s)", choiceNames = c("Pitch Type", "Platoon"), 
                         choiceValues = c("pitch_type", "handedness")),
      width = 3
    ),
  mainPanel(reactableOutput("pitchingLeaders"))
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
    nav_panel("Full Chart", fullChart),
    nav_panel("Pitching Leaderboard", pitchingLeaders)
  ))

# Server end of app
server <- function(input, output) {
    output$PA_basic <- renderTable({
      
      # Checkboxes for filtering
      if (input$pitcherSimplify) {
        results <- results |> mutate(pitch_type = pitch_type_cat, count = count_cat)
      }
      
      if (input$confOpp) {
        results <- results |> 
          filter(opponent %in% conf_opp)
      }
      
      if (input$rsOpp) {
        results <- results |> 
          filter(opponent %in% rs_opp)
      }
      
      if (input$psOpp) {
        results <- results |> 
          filter(opponent %in% ps_opp)
      }
      
      results |> 
        filter(opponent %in% input$pitcherOpponents, 
               pitcher %in% input$pitcherName) |> 
        splitData(input$pitcherSplit) |> 
        by_PA_basic()
      
    }, align = "r", striped = T)
    
    output$batted_ball <- renderTable({
      
      if (input$pitcherSimplify) {
        results <- results |> 
          mutate(pitch_type = pitch_type_cat, count = count_cat)
      }
      
      if (input$confOpp) {
        results <- results |> 
          filter(opponent %in% conf_opp)
      }
      
      if (input$rsOpp) {
        results <- results |> 
          filter(opponent %in% rs_opp)
      }
      
      if (input$psOpp) {
        results <- results |> 
          filter(opponent %in% ps_opp)
      }
      
      results |> 
        filter(opponent %in% input$pitcherOpponents, 
               pitcher %in% input$pitcherName) |> 
        splitData(input$pitcherSplit) |> 
        batted_ball()
      
    }, align = "r", striped = T)
    
    output$PA_adv <- renderTable({
      if (input$pitcherSimplify) {
        results <- results |> 
          mutate(pitch_type = pitch_type_cat, count = count_cat)
      }
      
      if (input$confOpp) {
        results <- results |> 
          filter(opponent %in% conf_opp)
      }
      
      if (input$rsOpp) {
        results <- results |> 
          filter(opponent %in% rs_opp)
      }
      
      if (input$psOpp) {
        results <- results |> 
          filter(opponent %in% ps_opp)
      }
      
      results |> 
        filter(opponent %in% input$pitcherOpponents, 
               pitcher %in% input$pitcherName) |> 
        splitData(input$pitcherSplit) |> 
        by_PA_adv()
      
    }, align = "r", striped = T)
    
    output$pitches <- renderTable({
      if (input$pitcherSimplify) {
        
        pitches <- pitches |> 
          mutate(pitch_type = pitch_type_cat, count = count_cat)
      }
      
      if (input$confOpp) {
        pitches <- pitches |> 
          filter(opponent %in% conf_opp)
      }
      
      if (input$rsOpp) {
        pitches <- pitches |> 
          filter(opponent %in% rs_opp)
      }
      
      if (input$psOpp) {
        pitches <- pitches |> 
          filter(opponent %in% ps_opp)
      }
      
      t <- pitches |> 
        filter(opponent %in% input$pitcherOpponents, 
               pitcher %in% input$pitcherName) |> 
        splitData(input$pitcherSplit) |> 
        by_pitch()
      
      # Remove Use% if its 100%
      if (nrow(t) == 1) {
        t |> 
          select(-`Use%`)
      } else {
        t
      }
      
    }, align = "r", striped = T)
    
    output$resultsByBattedBall <- renderTable({

        results |> 
          filter(pitcher %in% input$nameBBE,
                 opponent %in% input$oppBBE,
                 hard_hit %in% input$HARDHIT_BBE,
                 contact_direction %in% input$directionBBE,
                 handedness %in% input$handBBE,
                 pitcher_hand %in% input$pitcherHandBBE,
                 !is.na(contact_type)) |> 
         group_by(contact_type) |> 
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
                   `Opp%` = sum(OPPOSITE, na.rm = T) / sum(BATTEDBALL)) |> 
         mutate(across(c(where(is.double), -wOBACON, -proj_wOBACON, -AVG, -SLG), scalePercent),
                across(c(wOBACON, proj_wOBACON, AVG, SLG), formatSlash)) 
     
    }, align = "r", striped = T)
    
    output$PA_basic_hitting <- renderTable({
      
      if (input$hitterSimplify) {
        results_hitting <- results_hitting |> mutate(pitch_type = pitch_type_cat, count = count_cat)
      }
      
      results_hitting |> 
        filter(opponent %in% input$hitterOpponents, 
               hitter %in% input$hitterName) |> 
        splitData(input$hitterSplit) |> 
        by_PA_basic() |> 
        rename("PA" = BF)
      
    }, align = "r", striped = T)
    
    output$batted_ball_hitting <- renderTable({
      
      if (input$hitterSimplify) {
        results_hitting <- results_hitting |> 
          mutate(pitch_type = pitch_type_cat, count = count_cat)
      }
      
      results_hitting |> 
        filter(opponent %in% input$hitterOpponents, 
               hitter %in% input$hitterName) |> 
        splitData(input$hitterSplit) |>
        batted_ball()
      
    }, align = "r", striped = T)
    
    output$PA_adv_hitting <- renderTable({
      if (input$hitterSimplify) {
        results_hitting <- results_hitting |> 
          mutate(pitch_type = pitch_type_cat, count = count_cat)
      }
      
      results_hitting |> 
        filter(opponent %in% input$hitterOpponents, 
               hitter %in% input$hitterName) |> 
        splitData(input$hitterSplit) |>
        by_PA_adv()
      
    }, align = "r", striped = T)
    
    output$pitches_hitting <- renderTable({
      if (input$hitterSimplify) {
        pitches_hitting <- pitches_hitting |> 
          mutate(pitch_type = pitch_type_cat, count = count_cat)
      }
      t <- pitches_hitting |> 
        filter(opponent %in% input$hitterOpponents, 
               hitter %in% input$hitterName) |> 
        splitData(input$hitterSplit) |> 
        rename("WASTE" = CHASE) |> 
        by_pitch() |> 
        rename("Chase%" = `Waste%`)
      
      if (nrow(t) == 1) {
        t |> 
          select(-`Use%`)
      } else {
        t
      }
      
    }, align = "r", striped = T)
    
    output$fullChart <- renderReactable({
      reactable(chart, 
                defaultColDef = colDef(
                  minWidth = 130,
                  headerStyle = list(
                    fontFamily = "Verdana",
                    fontSize = "16px"
                  )),
                striped = TRUE,
                wrap = FALSE,
                defaultSortOrder = "desc",
                theme = reactableTheme(
                  backgroundColor = "#ebebeb",
                  stripedColor = "#DFE2E4"
                ))
    })
    
    output$xwOBA_tbl <- renderTable({
      
      xwOBA |> 
        mutate(sample = as.integer(sample),
               xwOBA = formatSlash(xwOBA))
      
      }, align = "r", striped = T)
    
    output$pitchingLeaders <- renderReactable({
      
      print(input$chooseCol)
      
      df <- pitches |> splitDataLeaderboard(input$leaderboardSplit) |> by_pitch() |> select(where(is.factor), p) |> 
        left_join(results |> splitDataLeaderboard(input$leaderboardSplit) |> by_PA_basic() |> select(where(is.factor), BF))
        
        if ("Standard" %in% input$chooseCol) {
          df <- df |> 
            left_join(results |> splitDataLeaderboard(input$leaderboardSplit) |> by_PA_basic())
        }
        if ("Advanced" %in% input$chooseCol) {
          df <- df |> 
            left_join(results |> splitDataLeaderboard(input$leaderboardSplit) |> by_PA_adv())
        }
        
        if ("Batted Ball" %in% input$chooseCol) {
          df <- df |> 
            left_join(results |> splitDataLeaderboard(input$leaderboardSplit) |> batted_ball())
        }
        if ("Pitch-Level" %in% input$chooseCol) {
          df <- df |> 
            left_join(pitches |> splitDataLeaderboard(input$leaderboardSplit) |> by_pitch()) |> 
            select(-`Use%`)
        }
          df <- df |> 
            filter(p >= input$minP,
                  BF >= input$minBF) |> 
            mutate(across(where(~ !is.factor(.x)), as.numeric)) |> 
            arrange(desc(p))
        
      reactable(
        df,
      defaultColDef = colDef(
        minWidth = 130,
        headerStyle = list(
          fontFamily = "Verdana",
          fontSize = "16px"
        )),
      striped = TRUE,
      wrap = FALSE,
      highlight = TRUE,
      pagination = FALSE,
      height = 500,
      defaultSortOrder = "desc",
      columns = list(
        BF = colDef(maxWidth = 50),
        p = colDef(maxWidth = 50),
        K = colDef(maxWidth = 50),
        BB = colDef(maxWidth = 50),
        HBP = colDef(maxWidth = 60),
        H = colDef(maxWidth = 50),
        `2B` = colDef(maxWidth = 50),
        `3B` = colDef(maxWidth = 50),
        HR = colDef(maxWidth = 50),
        BBE = colDef(maxWidth = 60),
        pitcher = colDef(sticky = "left"),
        pitch_type = colDef(sticky = "left"),
        handedness = colDef(sticky = "left")
      ),
      theme = reactableTheme(
        backgroundColor = "#ebebeb"
      ))
    }) 
  
}

shinyApp(ui = ui, server = server)
