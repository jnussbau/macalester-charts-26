
setwd("C:/Users/nussb/Documents/personal/mac-baseball/charting-26/spring")

library(tidyverse)

read_charts <- function(opp, prefix = NULL) {
  read_csv(str_c("data/raw/", prefix, opp, ".csv"))  |>  
    mutate(opponent = str_to_title(opp)) |> 
    mutate(Pitcher = as.character(Pitcher),
           Hitter = as.character(Hitter))
}

combine_charts <- function(oppList, prefix, hitter = FALSE) {
  charts <- list_rbind(map(oppList, ~read_charts(.x, prefix)))
  
  charts <- charts |> 
    rename(pitch_num = "#") |> 
    rename_with(.fn = str_to_lower) |> 
    rename_with(.fn = ~str_replace(.x, " ", "_")) |> 
    mutate(pitch_ID = 1:nrow(charts)) |> 
    relocate(pitch_ID) |> 
    mutate(`hard_contact` = case_when(
      `hard_contact` == "Y" ~ TRUE,
      `hard_contact` == "N" ~ FALSE,
      .default = NA),
      `waste` = case_when(
        `waste` == "Y" ~ TRUE,
        `waste` == "N" ~ FALSE,
        .default = FALSE)
    )
  if (hitter) {
    charts <- charts |> rename("handedness" = `pitcher_l/r`)
  } else {
    charts <- charts |> rename("handedness" = `batter_l/r`)
  }
  
  return(charts)
}


add_factors <- function(charts) {
  charts |>  
    mutate(
      outs = str_sub(base_out, 1, 1),
      runners = str_sub(base_out, 3, -1))  |>
    mutate(runners_on = if_else(runners == 0, "Nobody On", "Runner(s) On")) |>
    mutate(pitch_type = case_when(
      pitcher == "Mizuno" & pitch_type == "FC" ~ "SL",
      pitcher == "Collins" & pitch_type == "CB" ~ "SL",
      pitcher == "Man" & pitch_type == "CB" ~ "SL",
      pitcher == "Chou-Green" & pitch_type == "SI" ~ "FF",
      .default = pitch_type
    )) |>
    mutate(pa_ID = cumsum(!is.na(lag(pa_result))) + 1) |>
    group_by(pa_ID) |>
    mutate(balls = if_else(!is.na(pa_result), 0, cumsum(pitch_result == "B")),
           strikes = if_else(!is.na(pa_result), 0, cumsum(pitch_result != "B"))) |>
    mutate(strikes = if_else(strikes > 2, 2, strikes)) |>
    ungroup() |>
    mutate(count = if_else(pitch_ID == 1, "0-0", str_c(lag(balls), lag(strikes), sep = "-"))) |>
    select(-balls, -strikes) |>
    mutate(count_cat = as.factor(case_when(
      count %in% c("0-0", "1-1", "3-2") ~ "even",
      count %in% c("0-1", "0-2", "1-2", "2-2") ~ "ahead",
      count %in% c("1-0", "2-0", "3-0", "2-1", "3-1") ~ "behind"
    ))) |>
    mutate(count_cat = fct_relevel(count_cat, c("ahead", "even", "behind"))) |>
    mutate(pitch_type_cat = as.factor(case_when(
      pitch_type %in% c("FF", "SI", "FC") ~ "fast",
      pitch_type %in% c("CH", "SP") ~ "off",
      pitch_type %in% c("SL", "CB") ~ "break"
    ))) |>
    group_by(pitcher, opponent) |>
    mutate(pa_app = pa_ID - min(pa_ID) + 1) |>
    mutate(time_through = as.numeric(
      cut(pa_app, breaks = c(0, 9, 18, 27, 36), labels = c(1, 2, 3, 4)))) |>
    mutate(time_through = case_when(
      is.na(time_through) ~ "1",
      time_through == 1 ~ "1",
      time_through == 2 ~ "2",
      pitcher == "Loizeaux" & time_through > 3 ~ "1",
      time_through >= 3 ~ "3+"
    )) |>
    ungroup()
  
}

run_exp_df <- data.frame(base_out = c("0-0", "1-0", "2-0",
                                      "0-1", "1-1", "2-1",
                                      "0-2", "1-2", "2-2",
                                      "0-3", "1-3", "2-3",
                                      "0-12", "1-12", "2-12",
                                      "0-13", "1-13", "2-13",
                                      "0-23", "1-23", "2-23",
                                      "0-123", "1-123", "2-123"),
                         run_exp = c(0.76, 0.39, 0.14,
                                     1.21, 0.72, 0.31, 
                                     1.54, 0.88, 0.42,
                                     1.60, 1.17, 0.43,
                                     1.99, 1.23, 0.61,
                                     2.40, 1.41, 0.67,
                                     2.62, 1.70, 0.67,
                                     2.98, 1.96, 0.99))

results_log <- function(charts, pitching = F) {
  ahead_count <-  charts |> 
    group_by(pa_ID) |> 
    summarise(`2/3` = case_when(
      "1-2" %in% count ~ TRUE,
      "0-2" %in% count ~ TRUE,
      n() <= 3 ~ NA,
      .default = FALSE
    ))
  
  charts <- charts |> 
    filter(!is.na(pa_result), pa_result != "PA END") |> 
    mutate(BATTEDBALL = !is.na(contact_type),
           LINEDRIVE = contact_type == "LINE" & !is.na(contact_type),
           GROUNDBALL = contact_type == "GROUND" & !is.na(contact_type),
           FLYBALL = contact_type == "FLY" & !is.na(contact_type),
           hard_hit = hard_contact,
           HARDAIR = hard_contact & (FLYBALL | LINEDRIVE) & !is.na(contact_type),
           PULLED = contact_direction == "PULLED" & !is.na(contact_type),
           MIDDLE = contact_direction == "MIDDLE" & !is.na(contact_type),
           OPPOSITE = contact_direction == "OPPOSITE" & !is.na(contact_type),
           HIT = pa_result %in% c("1B", "2B", "3B", "HR"),
           DOUBLE = pa_result == "2B",
           TRIPLE = pa_result == "3B",
           HOMERUN = pa_result == "HR", 
           BB = pa_result == "BB",
           HBP = pa_result == "HBP",
           ONBASE = HIT | BB | HBP,
           ATBAT = !BB & !HBP,
           TOTALBASES = case_when(
             pa_result == "1B" ~ 1,
             pa_result == "2B" ~ 2,
             pa_result == "3B" ~ 3,
             pa_result == "HR" ~ 4,
             .default = 0),
           K = pa_result == "K") |> 
    mutate(num_runners = if_else(runners == 0, 0, str_length(runners)),
           runner_diff = lead(num_runners) - num_runners,
           out_diff = lead(as.numeric(outs)) - as.numeric(outs)
    ) |> 
    mutate(runs = if_else(out_diff >= 0, 1 - runner_diff - out_diff, 0)) |> 
    mutate(runs = if_else(out_diff < 0 & !pa_result %in% c("K", "OUT"), runs + 1, runs),
           runs = if_else(is.na(runs), 1, runs))
  
  if(pitching) {
    charts <- charts |> 
      # correcting runs
      mutate(runs = case_when(
        pa_ID == 365 ~ 0,
        pa_ID == 428 ~ 2,
        pa_ID == 453 ~ 1,
        pa_ID == 477 ~ 2,
        pa_ID == 651 ~ 2,
        pa_ID == 668 ~ 0,
        pa_ID == 806 ~ 2,
        pa_ID == 1119 ~ 0,
        pa_ID == 1135 ~ 0,
        pa_ID == 1259 ~ 1,
        pa_ID == 1339 ~ 0,
        pa_ID == 1403 ~ 2,
        pa_ID == 1504 ~ 1,
        pa_ID == 1867 ~ 0,
        .default = runs
      ))
  } else {
    charts <- charts |> 
      # correcting runs
      mutate(runs = case_when(
        pa_ID == 168 ~ 0,
        pa_ID == 280 ~ 1,
        .default = runs
      ))
  }
  charts |> 
    mutate(next_base_out = if_else(!is.na(lead(base_out)), lead(base_out), "0-0")) |> 
    left_join(run_exp_df, by = join_by(base_out)) |> 
    left_join(run_exp_df |> rename(next_run_exp = run_exp), by = join_by(next_base_out == base_out)) |>
    mutate(`RE24` = if_else(next_base_out == "0-0" & pa_result != "HR", 
                            runs - run_exp, 
                            next_run_exp - run_exp + runs)) |> 
    mutate(wOBA = case_when(
      DOUBLE ~ 1.299,
      TRIPLE ~ 1.530,
      HOMERUN ~ 1.692,
      HIT ~ 0.965,
      HBP ~ 0.857,
      BB ~ 0.830,
      .default = 0
    )) |> 
    mutate(wOBACON = if_else(!is.na(contact_type), wOBA, NA)) |> 
    left_join(ahead_count, by = join_by(pa_ID)) |> 
    select(pitch_ID, pa_ID, pitch_num, pitcher, hitter, opponent, handedness, pa_app, time_through, outs,
           runners, runners_on, pitch_type, pitch_type_cat, count, count_cat, pa_result, pa_result, 
           contact_type, contact_direction, velo, where(is.logical), TOTALBASES, wOBA, wOBACON,
           runs, `RE24`, `2/3`)
}

pitches_log <- function(charts) {
  charts |> 
    filter(!is.na(pitch_result)) |> 
    mutate(CALLEDSTRIKE = pitch_result == "CS",
           WHIFF = pitch_result == "SS",
           BALL = pitch_result == "B",
           FOUL = pitch_result == "F",
           SWING = (pitch_result != "B" & pitch_result != "CS"),
           WASTE = waste
    ) |> 
    mutate(FPSwing = if_else(SWING & count == "0-0", T, 
                             if_else(count == "0-0", F, NA))) |> 
    select(pitch_ID, pa_ID, pitch_num, pitcher, hitter, opponent, handedness, pa_app, time_through,
           runners, outs, runners_on, pitch_type, pitch_type_cat, count, count_cat, velo, CALLEDSTRIKE, WHIFF, 
           BALL, FOUL, SWING, WASTE, FPSwing)
}

pitching_opp <- c("loras", "mary-hardin-baylor", "morris", "dominican", "ripon", "vassar", "river-falls",
                  "stout", "knox", "amherst", "elmhurst", "bates", "northwestern", "olaf", "scholastica",
                  "gustavus", "bethel", "concordia", "northwestern-2", "marys", "carleton", "johns",
                  "morris-2", "morris-jv", "bethany-lutheran", "augsburg", "hamline", "johns-2",
                  "marys-2", "johns-3", "whitewater", "luther", "whitewater-2")


pitching <- combine_charts(pitching_opp, "pitching/") |>
  add_factors() 

pitching_results <- pitching |> 
  results_log(TRUE) |> 
  mutate(start = 
           pitcher == "King"|
           pitcher == "Nussbaum" & opponent %in% c("Bethel", "Concordia", "Carleton", "Hamline", "Whitewater")|
           pitcher == "Schmidt" & opponent %in% c("River-Falls", "Scholastica", "Gustavus", "Concordia", "Carleton", "Augsburg", "Marys-2", "Whitewater-2")|
           pitcher == "Strezo" & opponent %in% c("Loras", "Mary-Hardin-Baylor", "Knox", "Northwestern", "Scholastica", "Hamline", "Johns-3")|
           pitcher == "Kang" & opponent == "Bates"|
           pitcher == "Ball" & opponent == "Loras"|
           pitcher == "Addison" & opponent == "Stout"|
           pitcher == "Rowley" & opponent == "Johns"|
           pitcher == "Loizeaux" & opponent == "Johns-3"|
           pitcher == "Ramirez" & opponent %in% c("Northwestern-2", "Morris-2")|
           pitcher == "Man" & opponent == "Bethany Lutheran"|
           pitcher == "Chou-Green" & opponent %in% c("Mary-Hardin-Baylor", "Ripon", "Elmhurst", "Morris", "Olaf", "Bethel", "Marys")|
           pitcher == "Troya" & opponent == "Morris-Jv"
  ) 

pitching_pitches <- pitching |> pitches_log() |> 
  mutate(start = 
           pitcher == "King"|
           pitcher == "Nussbaum" & opponent %in% c("Bethel", "Concordia", "Carleton", "Hamline", "Whitewater")|
           pitcher == "Schmidt" & opponent %in% c("River-Falls", "Scholastica", "Gustavus", "Concordia", "Carleton", "Augsburg", "Marys-2", "Whitewater-2")|
           pitcher == "Strezo" & opponent %in% c("Loras", "Mary-Hardin-Baylor", "Knox", "Northwestern", "Scholastica", "Hamline", "Johns-3")|
           pitcher == "Kang" & opponent == "Bates"|
           pitcher == "Ball" & opponent == "Loras"|
           pitcher == "Addison" & opponent == "Stout"|
           pitcher == "Rowley" & opponent == "Johns"|
           pitcher == "Loizeaux" & opponent == "Johns-3"|
           pitcher == "Ramirez" & opponent %in% c("Northwestern-2", "Morris-2")|
           pitcher == "Man" & opponent == "Bethany Lutheran"|
           pitcher == "Chou-Green" & opponent %in% c("Mary-Hardin-Baylor", "Ripon", "Elmhurst", "Morris", "Olaf", "Bethel", "Marys")|
           pitcher == "Troya" & opponent == "Morris-Jv"
  ) 

hitting_opp <- c("johns", "hamline", "johns-2", "marys-2", "johns-3")

hitting <- combine_charts(hitting_opp, "hitting/", TRUE) |> 
  add_factors()

hitting_results <- hitting |> results_log()

hitting_pitches <- hitting |> pitches_log()

xwOBAs <- pitching_results |> 
  select(contact_direction, hard_hit, contact_type, wOBA) |> 
  rbind(hitting_results |> select(contact_direction, hard_hit, contact_type, wOBA)) |> 
  filter(!is.na(contact_type)) |> 
  mutate(contact_direction = if_else(contact_type == "BUNT", NA, contact_direction),
         hard_hit = if_else(contact_type == "BUNT", NA, hard_hit)) |> 
  group_by(contact_type, contact_direction, hard_hit) |> 
  summarise(sample = n(), xwOBA = round(mean(wOBA), 3)) |> 
  arrange(desc(xwOBA))

wBB <- 0.830
wHBP <- 0.857

pitching_results <- pitching_results |> 
  mutate(contact_direction = if_else(contact_type == "BUNT", NA, contact_direction),
         hard_hit = if_else(contact_type == "BUNT", NA, hard_hit)) |>
  left_join(xwOBAs |> select(-sample), by = join_by(contact_type, contact_direction, hard_hit)) |> 
  mutate(xwOBA = case_when(
    BB ~ wBB,
    HBP ~ wHBP,
    K ~ 0,
    .default = xwOBA
  )) |> 
  left_join(pitching_results |> 
              select(contact_direction, hard_hit, contact_type, wOBA) |> 
              rbind(hitting_results |> select(contact_direction, hard_hit, contact_type, wOBA)) |> 
              group_by(contact_type, hard_hit) |> 
              summarise(xwOBACON_no_dir = mean(wOBA)),
            by = join_by(contact_type, hard_hit)) |> 
  mutate(xwOBACON = if_else(!is.na(contact_type), xwOBA, NA))

hitting_results <- hitting_results |> 
  mutate(contact_direction = if_else(contact_type == "BUNT", NA, contact_direction),
         hard_hit = if_else(contact_type == "BUNT", NA, hard_hit)) |>
  left_join(xwOBAs |> select(-sample), by = join_by(contact_type, contact_direction, hard_hit)) |> 
  mutate(xwOBA = case_when(
    BB ~ wBB,
    HBP ~ wHBP,
    K ~ 0,
    .default = xwOBA
  )) |> 
  left_join(hitting_results |> 
              select(contact_direction, hard_hit, contact_type, wOBA) |> 
              rbind(hitting_results |> select(contact_direction, hard_hit, contact_type, wOBA)) |> 
              group_by(contact_type, hard_hit) |> 
              summarise(xwOBACON_no_dir = mean(wOBA)),
            by = join_by(contact_type, hard_hit)) |> 
  mutate(xwOBACON = if_else(!is.na(contact_type), xwOBA, NA))

strikeouts <- function(df) {
  x <- df |> 
    filter(pa_result == "K", !str_detect(count, "-2"))
  if (nrow(x) == 0) {
    print("TEST PASSED")
  } else {
    print("There are strikeouts without two strikes")
    df |> 
      filter(pa_ID %in% x$pa_ID) |> 
      select(pitch_ID, pa_ID, pitcher, opponent, hitter, count, pa_result)
  }
}

walks <- function(df) {
  x <- df |> 
    filter(pa_result == "BB", !str_detect(count, "3-"))
  if (nrow(x) == 0) {
    print("TEST PASSED")
  } else {
    print("There are walks without three balls")
    df |> 
      filter(pa_ID %in% x$pa_ID) |> 
      select(pitch_ID, pa_ID, pitcher, opponent, hitter, count, pa_result)
  }
}

inplay <- function(df) {
  x <- df |> 
    filter(pitch_result == "IN PLAY") |> 
    filter(is.na(contact_type) | is.na(contact_direction) | is.na(hard_contact))
  if (nrow(x) == 0) {
    print("TEST PASSED")
  } else {
    print("There is missing batted ball information")
    df |> 
      filter(pa_ID %in% x$pa_ID) |> 
      select(pitch_ID, pa_ID, pitcher, opponent, hitter, pitch_result, pa_result, contact_type, contact_direction, hard_contact)
  }
}

missing_result <- function(df) {
  x <- df |> 
    mutate(result_above = !is.na(lag(pa_result))) |> 
    filter(count == "0-0", !result_above, pitch_ID != 1) 
  if (nrow(x) == 0) {
    print("TEST PASSED")
  } else {
    print("There are missing results, count wrong")
    df |> 
      filter(pa_ID %in% (x$pa_ID-1)) |> 
      select(pitch_ID, pa_ID, pitcher, opponent, hitter, count, pitch_result, pa_result)
  }
}




strikeouts(pitching_results)
walks(pitching_results)
inplay(pitching)
missing_result(pitching_results)

strikeouts(hitting_results)
walks(hitting_results)
inplay(hitting)
missing_result(hitting_results)



write_csv(xwOBAs, "data/clean/xwOBA.csv")

write_csv(pitching_results, "macalester-charts-26/pitching/results.csv")
write_csv(pitching_pitches, "macalester-charts-26/pitching/pitches.csv") 
write_csv(pitching, "macalester-charts-26/pitching/charts.csv")

write_csv(pitching_results, "data/clean/pitching/results.csv")
write_csv(pitching_pitches, "data/clean/pitching/pitches.csv") 
write_csv(pitching, "data/clean/pitching/charts.csv")



write_csv(hitting_results, "macalester-charts-26/hitting/results.csv")
write_csv(hitting_pitches, "macalester-charts-26/hitting/pitches.csv") 
write_csv(hitting, "macalester-charts-26/hitting/charts.csv")

write_csv(hitting_results, "data/clean/hitting/results.csv")
write_csv(hitting_pitches, "data/clean/hitting/pitches.csv") 
write_csv(hitting, "data/clean/hitting/charts.csv")



rm(list = ls())



