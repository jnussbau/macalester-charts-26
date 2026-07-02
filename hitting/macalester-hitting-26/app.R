
library(shiny)
library(shinythemes)
library(tidyverse)
library(bslib)
library(shinyWidgets)

opponents_chron <- c("Johns", "Hamline", "Johns-2", "Marys-2", "Johns-3")

chart <- read_csv("charts.csv") %>% 
  mutate(across(where(is.character), as.factor)) %>% 
  mutate(time_through = as.factor(time_through),
         count_cat = fct_relevel(count_cat, c("ahead", "even", "behind")),
         pitch_type_cat = fct_relevel(pitch_type_cat, c("fast", "break", "off")),
         pitch_type = fct_relevel(pitch_type, c("FF", "SI", "FC", "SL", "CB", "CH", "SP")),
         opponent = fct_relevel(opponent, opponents_chron))
results <- read_csv("results.csv") %>% 
  mutate(across(where(is.character), as.factor)) %>% 
  mutate(time_through = as.factor(time_through),
         count_cat = fct_relevel(count_cat, c("ahead", "even", "behind")),
         pitch_type_cat = fct_relevel(pitch_type_cat, c("fast", "break", "off")),
         pitch_type = fct_relevel(pitch_type, c("FF", "SI", "FC", "SL", "CB", "CH", "SP")),
         opponent = fct_relevel(opponent, opponents_chron))

pitches <- read_csv("pitches.csv") %>% 
  mutate(across(where(is.character), as.factor)) %>% 
  mutate(time_through = as.factor(time_through),
         count_cat = fct_relevel(count_cat, c("ahead", "even", "behind")),
         pitch_type_cat = fct_relevel(pitch_type_cat, c("fast", "break", "off")),
         pitch_type = fct_relevel(pitch_type, c("FF", "SI", "FC", "SL", "CB", "CH", "SP")),
         opponent = fct_relevel(opponent, opponents_chron))

xwOBA <- read_csv("xwOBA.csv") %>% 
  mutate(across(where(is.character), as.factor))

pitchers <- c("All Pitchers", levels(pitches$pitcher))
hitters <- c("All Hitters", levels(pitches$hitter))
opponents <- c("All Opponents", levels(pitches$opponent))

splits <- c("Overall", "Time Through", "Pitcher L/R", "Pitch Type", "Opponent", "Count", 
                  "Type and Pitcher", "Type and Count")


by_PA_basic <- function(df) {
  df %>% 
    summarise(AB = sum(ATBAT),
              PA = n(), 
              wOBA = format(mean(wOBA), nsmall = 3, digits = 3),
              xwOBA = format(mean(xwOBA), nsmall = 3, digits = 3),
              #wOBACON = format(mean(wOBACON, na.rm = T), nsmall = 3, digits = 3),
              AVG = format(sum(HIT) / sum(ATBAT), nsmall = 3, digits = 3), 
              OBP = format(mean(ONBASE), nsmall = 3, digits = 3), 
              SLG = format(sum(TOTALBASES) / sum(ATBAT), nsmall = 3, digits = 3), 
              H = sum(HIT),
              `2B` = sum(DOUBLE), 
              `3B` = sum(TRIPLE), 
              HR = sum(HOMERUN), 
              K = sum(K), 
              BB = sum(BB), 
              HBP = sum(HBP)) %>% 
    # arrange(desc(PA)) %>% 
    select(-AB) %>% 
    mutate(across(c(AVG, OBP, SLG, wOBA, xwOBA), formatSlash))

}

by_PA_adv <- function(df) {
    df1 <- df %>% 
      summarise(BABIP = format((sum(HIT) - sum(HOMERUN)) / (sum(BATTEDBALL) - sum(HOMERUN)), 
                               nsmall = 3, digits = 3),
                K_rate = mean(K), 
                BB_rate = mean(BB), 
                `K-BB_rate` = K_rate - BB_rate, 
                BBE = sum(BATTEDBALL),
                FB_rate = sum(FLYBALL) / BBE, 
                LD_rate = sum(LINEDRIVE) / BBE, 
                GB_rate = sum(GROUNDBALL) / BBE, 
                HH_rate = sum(HARDHIT, na.rm  = T) / BBE,
                HARDAIR_rate = sum(HARDAIR, na.rm = T) / BBE,
                PullGB_rate = sum(PULLED & GROUNDBALL) / sum(GROUNDBALL),
                Pull_rate = sum(PULLED, na.rm = T) / BBE,
                `2/3_rate` = mean(`2/3`, na.rm = T)
                ) %>% 
      #arrange(desc(PA)) %>% 
      mutate(BBE = as.integer(BBE)) %>% 
      mutate(across(c(where(is.double), -BABIP), scalePercent))
    
    colnames(df1) <- str_replace(colnames(df1), "_rate", "%")
    return(df1)
}




by_pitch <- function(df) {
  df1 <- df %>%
    summarise(p = n(), CSW = (sum(CALLEDSTRIKE|WHIFF, na.rm = T)) / n(), swstr = sum(WHIFF, na.rm = T) / p, 
              across(where(is.logical), ~ mean(.x, na.rm = T)), 
              avgVelo = format(mean(velo, na.rm = TRUE), nsmall = 1, digits = 1)
              ) %>% 
    mutate(use_rate = p / sum(p),
           velo = avgVelo,
           whiff_rate = WHIFF,
           SwStr_rate = swstr,
           CSW_rate = CSW,
           strike_rate = 1 - BALL,
           swing_rate = SWING,
           FPSwing_rate = FPSwing) %>% 
    select(-CSW, -CALLEDSTRIKE, -WHIFF, -BALL, -FOUL, -avgVelo, -SWING, -swstr, -FPSwing) %>% 
    mutate(across(where(is.numeric) & !p & !velo, scalePercent))
    #arrange(desc(use_rate))
  colnames(df1) <- str_replace(colnames(df1), "_rate", "%")

  return(df1)
}

doubleSplit <- function(df, first) {
  levels1 <- levels(first)
  
  splitOnLevel <- function(level) {
    df1 <- df %>% 
      filter(first == level & !is.na(pitch_type)) %>% 
      group_by(pitch_type)
    
    by_pitch(df1) %>% mutate(level = level) %>% relocate(level, pitch_type)
  }
  
  list_rbind(map(levels1, splitOnLevel))
  
}


scalePercent <- function(x) {
  format(100 * x, nsmall = 1, digits = 1)
}

formatSlash <- function(x) {
  newx <- if_else(x < 1, str_sub(x, 2, 5), as.character(x))
  return(newx)
}

# Define UI for application that draws a histogram
mainPage <- fluidPage(
    titlePanel("Mac Baseball 2026 Hitting"),

    sidebarLayout(
      sidebarPanel(
        selectInput("name", "Choose a pitcher", pitchers),
        selectInput("hitterName", "Choose a hitter", hitters),
        pickerInput("opponents", "Filter Opponents", levels(pitches$opponent), 
                    selected = levels(pitches$opponent), multiple = T,
                    options = list(
                      `actions-box` = TRUE,
                      `deselect-all-text` = "Deselect All",
                      `select-all-text` = "Select All"
                    )),
        # selectInput("counts", "Filter Counts", levels(pitches$count), 
        # selected = levels(pitches$count), multiple = T),
        # selectInput("pitcherHand", "Pitcher", c("L", "R"), selected = c("L", "R"), multiple = T),
        radioButtons("split", "Choose a split", splits, selected = "Overall"), 
        checkboxInput("simplify", "Simplify cateogories?", value = T),
        width = 3
      ),
        mainPanel(
           tableOutput("PA_basic"),
           tableOutput("PA_adv"),
           tableOutput("pitches")
        )
    )
)

fullChart <- fluidPage(
    mainPanel(
      dataTableOutput("fullChart")
    )
  )

battedBall <- fluidPage(
  sidebarPanel(
    selectInput("nameBBE",
                "Choose a pitcher",
                (pitchers)
    ),
  selectInput("oppBBE",
              "Choose an opponent",
              opponents
  ), 
  checkboxGroupInput("HARDHIT_BBE",
                     "Hard Hit",
                     c(T, F),
                     selected = c(T, F)),
  selectInput("directionBBE",
              "Contact Direction",
              c("PULLED", "MIDDLE", "OPPOSITE"),
              selected = c("PULLED", "MIDDLE", "OPPOSITE"),
              multiple = T),
  checkboxGroupInput("pitcherHandBBE",
                     "Pitcher L/R",
                     c("L", "R"),
                     selected = c("L", "R")),
  width = 3),
  mainPanel(
    tableOutput("resultsByBattedBall")
  )
)

xwOBA_tab <- fluidPage(
  mainPanel(
    tableOutput("xwOBA_tbl")
  )
)



ui <- fluidPage(
  title = "Mac Baseball Hitting 2026",
  navset_tab(
    nav_panel("Filter Charts", mainPage),
    nav_panel("Full Chart", fullChart),
    nav_panel("BBE Data", battedBall),
    nav_panel("xwOBA", xwOBA_tab)
  ))

server <- function(input, output) {
    
    output$PA_basic <- renderTable({
      
      
      data <- results %>% 
         filter(opponent %in% input$opponents)
      #     count %in% input$counts,
      #     pitcher_hand %in% input$pitcherHand
      #     )
      
      if (input$simplify) {
        data <- data %>% mutate(pitch_type = pitch_type_cat, count = count_cat)
      }
      
      if (input$name != "All Pitchers") {
        data <- data %>% 
          filter(pitcher == input$name)
      }
      
      if (input$hitterName != "All Hitters") {
        data <- data %>% 
          filter(hitter == input$hitterName)
      }
      
      if (input$split == "Pitch Type"){
       data <- data %>% 
         filter(!is.na(pitch_type)) %>% 
         group_by(pitch_type)
      } else if (input$split == "Pitcher L/R") {
        data <- data %>% 
          filter(!is.na(handedness)) %>% 
          group_by(handedness)
      } 
      else if (input$split == "Time Through") {
        data <- data %>% 
          group_by(time_through)
      } else if (input$split == "Opponent") {
          data <- data %>% 
            group_by(opponent)
      } else if (input$split == "Type and Pitcher") {
        data <- data %>% 
          filter(!is.na(handedness) & !is.na(pitch_type)) %>% 
          group_by(pitch_type, handedness)
      } else if (input$split == "Type and Count") {
        data <- data %>% 
          filter(!is.na(pitch_type)) %>% 
          group_by(count, pitch_type)
      } else if(input$split == "Count") {
        data <- data %>% 
          group_by(count)
      }
      
      t <- by_PA_basic(data)
    })
    
    output$PA_adv <- renderTable({
      data <- results %>% 
        filter(opponent %in% input$opponents)
      
      if (input$simplify) {
        data <- data %>% mutate(pitch_type = pitch_type_cat, count = count_cat)
      }
      
      if (input$name != "All Pitchers") {
        data <- data %>% 
          filter(pitcher == input$name)
      } else {
        data <- data
      }
      if (input$hitterName != "All Hitters") {
        data <- data %>% 
          filter(hitter == input$hitterName)
      }
      
      if (input$split == "Pitch Type"){
        data <- data %>% 
          filter(!is.na(pitch_type)) %>% 
          group_by(pitch_type)
      } else if (input$split == "Pitcher L/R") {
        data <- data %>% 
          filter(!is.na(handedness)) %>% 
          group_by(handedness)
      } else if (input$split == "Time Through") {
        data <- data %>% 
          group_by(time_through)
      } else if (input$split == "Opponent") {
          data <- data %>% 
            group_by(opponent)
      } else if (input$split == "Type and Pitcher") {
        data <- data %>% 
          filter(!is.na(handedness) & !is.na(pitch_type)) %>% 
          group_by(pitch_type, handedness)
      } else if (input$split == "Type and Count") {
        data <- data %>% 
          filter(!is.na(pitch_type)) %>% 
          group_by(count, pitch_type)
      } else if(input$split == "Count") {
        data <- data %>% 
          group_by(count)
      }
      
      t <- by_PA_adv(data)
      
    })
    
    output$pitches <- renderTable({
      data <- pitches %>% 
        filter(opponent %in% input$opponents)
      
      if (input$simplify) {
        data <- data %>% mutate(pitch_type = pitch_type_cat, count = count_cat)
      }
      
      if (input$name != "All Pitchers") {
        data <- data %>% 
          filter(pitcher == input$name)
      } else {
        data <- data
      }
      if (input$hitterName != "All Hitters") {
        data <- data %>% 
          filter(hitter == input$hitterName)
      }
      
      if (input$split == "Pitch Type"){
        data <- data %>% 
          filter(!is.na(pitch_type)) %>% 
          group_by(pitch_type)
        
      } else if (input$split == "Pitcher L/R") {
        data <- data %>% 
          filter(!is.na(handedness)) %>% 
          group_by(handedness)
        
      } else if (input$split == "Time Through") {
        data <- data %>% 
          group_by(time_through)
      } else if (input$split == "Opponent"){
        data <- data %>% 
          group_by(opponent)
        
      } else if (input$split == "Type and Pitcher") {
        data <- data %>% 
          filter(!is.na(handedness) & !is.na(pitch_type))
        
        t <- doubleSplit(data, data$handedness) %>% 
          rename(handedness = level) %>% 
          relocate(handedness, pitch_type)
        
      } else if (input$split == "Type and Count") {
        data <- data %>% 
          filter(!is.na(count) & !is.na(pitch_type))
        
        t <- doubleSplit(data, data$count) %>% 
          rename(count = level) %>% 
          relocate(count, pitch_type)
                    
      } else if(input$split == "Count") {
        data <- data %>% 
          group_by(count)
      }
      if (input$split != "Type and Pitcher" & input$split != "Type and Count") {
        t <- by_pitch(data)
      }
      t
      
    })
    
    output$fullChart <- DT::renderDT({
      chart
    })
    
    output$resultsByBattedBall <- renderTable({

      if (input$nameBBE != "All Pitchers") {
        data <- results %>% 
          filter(pitcher == input$nameBBE)
      } else {
        data <- results
      }
      if (input$hitterName != "All Hitters") {
        data <- data %>% 
          filter(hitter == input$hitterName)
      }
      
      if (input$oppBBE != "All Opponents") {
        data <- data %>% 
          filter(opponent == input$oppBBE)
      }
      
      data <- data %>% 
        filter(HARDHIT %in% input$HARDHIT_BBE) %>% 
        filter(contact_direction %in% input$directionBBE) 
      
     t1 <- by_PA_basic(data %>% filter(!is.na(contact_type)) %>% group_by(contact_type)) %>% 
       select(-K, -BB, -OBP, -HBP)
     t2 <- data %>% 
       filter(!is.na(contact_type)) %>% 
       group_by(contact_type) %>% 
       summarise(`HH%` = sum(HARDHIT) / sum(BATTEDBALL),
                 `Pull %` = sum(PULLED, na.rm = T) / sum(BATTEDBALL),
                 `Middle %` = sum(MIDDLE, na.rm = T) / sum(BATTEDBALL),
                 `Opp %` = sum(OPPOSITE, na.rm = T) / sum(BATTEDBALL)) %>% 
       mutate(across(where(is.double), scalePercent)) 
     t <- left_join(t1, t2, by = join_by(contact_type)) %>% 
       rename("BBE" = PA) 
    })
    output$xwOBA_tbl <- renderTable({
      xwOBA %>% 
        mutate(sample = as.integer(sample),
               xwOBA = format(xwOBA, nsmall = 3, digits = 3))
    })
    
}

shinyApp(ui = ui, server = server)
