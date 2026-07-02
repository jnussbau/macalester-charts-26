
library(shiny)
library(shinythemes)
library(tidyverse)
library(bslib)

all_total <- read_csv("fall.csv") %>% 
  mutate(across(where(is.character), as.factor))
all_results <- read_csv("results_log.csv") %>% 
  mutate(across(where(is.character), as.factor))
all_pitches <- read_csv("fall_log.csv") %>% 
  mutate(across(where(is.character), as.factor))

pitchers <- c("All Pitchers", levels(all_pitches$pitcher))

splits_names <- c("Overall", "Batter L/R", "Pitch Type", "Opponent", "Count", 
                  "Type and Batter", "Type and Count")

by_PA_basic <- function(df) {
  df %>% 
    summarise(AB = sum(ATBAT),
              PA = n(), 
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
    arrange(desc(PA)) %>% 
    select(-PA) %>% 
    mutate(across(c(AVG, OBP, SLG), formatSlash))

}

by_PA_adv <- function(df) {
    df1 <- df %>% 
      summarise(PA = n(),
                BBE = sum(BATTEDBALL),
                K_rate = mean(K), 
                BB_rate = mean(BB), 
                `K-BB_rate` = K_rate - BB_rate, 
                FB_rate = sum(FLYBALL) / BBE, 
                LD_rate = sum(LINEDRIVE) / BBE, 
                GB_rate = sum(GROUNDBALL) / BBE, 
                HH_rate = sum(HARDHIT) / BBE,
                HARDAIR_rate = sum(HARDAIR) / BBE,
                Pull_rate = sum(PULLED) / BBE
                ) %>% 
      arrange(desc(PA)) %>% 
      mutate(PA = as.integer(PA), BBE = as.integer(BBE)) %>% 
      mutate(across(where(is.double), scalePercent))
    
    colnames(df1) <- str_replace(colnames(df1), "_rate", "%")
    return(df1)
}




by_pitch <- function(df) {
  df1 <- df %>%
    summarise(p = n(), across(where(is.logical), mean),
              avgVelo = format(mean(velo, na.rm = TRUE), nsmall = 1, digits = 1)
              ) %>% 
    mutate(use_rate = p / sum(p),
           velo = avgVelo,
           whiff_rate = WHIFF,
           CSW_rate = CALLEDSTRIKE + WHIFF,
           strike_rate = 1 - BALL) %>% 
    select(-CALLEDSTRIKE, -WHIFF, -BALL, -FOUL, -avgVelo) %>% 
    mutate(across(where(is.numeric) & !p & !velo, scalePercent)) %>%
    arrange(desc(use_rate))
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
    titlePanel("Mac Baseball Fall 26 Charts"),

    sidebarLayout(
      sidebarPanel(
        selectInput("name", "Choose a pitcher", pitchers),
        selectInput("split", "Choose a split", splits_names), 
        radioButtons("simplify", "Simplify cateogories?", c("Yes", "No")),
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
    ), width = 3),
  mainPanel(
    tableOutput("resultsByBattedBall")
  )
)



ui <- fluidPage(
  title = "Mac Baseball Fall Charts",
  navset_tab(
    nav_panel("Filter Charts", mainPage),
    nav_panel("Full Chart", fullChart),
    nav_panel("BBE Data", battedBall)
  ))

server <- function(input, output) {
  

    output$PA_basic <- renderTable({
      
      if (input$simplify == "Yes") {
        all_results <- all_results %>% mutate(pitch_type = pitch_type_cat, count = count_cat)
      }
      
      if (input$name != "All Pitchers") {
        data <- all_results %>% 
          filter(pitcher == input$name)
      } else {
        data <- all_results
      }
      
      if (input$split == "Pitch Type"){
       data <- data %>% 
         filter(!is.na(pitch_type)) %>% 
         group_by(pitch_type)
      } else if (input$split == "Batter L/R") {
        data <- data %>% 
          filter(!is.na(handedness)) %>% 
          group_by(handedness)
      }  else if (input$split == "Opponent") {
          data <- data %>% 
            group_by(opponent)
      } else if (input$split == "Type and Batter") {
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
      
      if (input$simplify == "Yes") {
        all_results <- all_results %>% mutate(pitch_type = pitch_type_cat, count = count_cat)
      }
      
      if (input$name != "All Pitchers") {
        data <- all_results %>% 
          filter(pitcher == input$name)
      } else {
        data <- all_results
      }
      
      if (input$split == "Pitch Type"){
        data <- data %>% 
          filter(!is.na(pitch_type)) %>% 
          group_by(pitch_type)
      } else if (input$split == "Batter L/R") {
        data <- data %>% 
          filter(!is.na(handedness)) %>% 
          group_by(handedness)
      } else if (input$split == "Opponent") {
          data <- data %>% 
            group_by(opponent)
      } else if (input$split == "Type and Batter") {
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
      
      if (input$simplify == "Yes") {
        all_pitches <- all_pitches %>% mutate(pitch_type = pitch_type_cat, count = count_cat)
      }
      
      if (input$name != "All Pitchers") {
        data <- all_pitches %>% 
          filter(pitcher == input$name)
      } else {
        data <- all_pitches
      }
      
      if (input$split == "Pitch Type"){
        data <- data %>% 
          filter(!is.na(pitch_type)) %>% 
          group_by(pitch_type)
        
      } else if (input$split == "Batter L/R") {
        data <- data %>% 
          filter(!is.na(handedness)) %>% 
          group_by(handedness)
        
      } else if (input$split == "Opponent"){
        data <- data %>% 
          group_by(opponent)
        
      } else if (input$split == "Type and Batter") {
        data <- data %>% 
          filter(!is.na(handedness) & !is.na(pitch_type))
        
        t <- doubleSplit(data, data$handedness) %>% mutate(handedness = level)
        
      } else if (input$split == "Type and Count") {
        data <- data %>% 
          filter(!is.na(count) & !is.na(pitch_type))
        
        t <- doubleSplit(data, data$count) %>% mutate(count = level)
                    
      } else if(input$split == "Count") {
        data <- data %>% 
          group_by(count)
      }
      if (input$split != "Type and Batter" & input$split != "Type and Count") {
        t <- by_pitch(data)
      }
      t
      
    })
    
    output$fullChart <- DT::renderDT({
      all_total
    })
    
    output$resultsByBattedBall <- renderTable({
      if (input$nameBBE != "All Pitchers") {
        data <- all_results %>% 
          filter(pitcher == input$nameBBE)
      } else {
        data <- all_results
      }
      
     t1 <- by_PA_basic(data %>% filter(!is.na(contact_type)) %>% group_by(contact_type))
     t2 <- data %>% 
       filter(!is.na(contact_type)) %>% 
       group_by(contact_type) %>% 
       summarise(`Pull %` = sum(PULLED) / sum(BATTEDBALL)) %>% 
       mutate(across(where(is.double), scalePercent))
     t <- left_join(t1, t2) %>% 
       rename("BBE" = AB)
    })
    
}

shinyApp(ui = ui, server = server)
