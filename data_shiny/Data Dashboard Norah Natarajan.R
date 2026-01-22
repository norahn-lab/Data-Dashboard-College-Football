# ====================================================
# FINAL COMBINED CFB RESEARCH DASHBOARD - ALL 3 QUESTIONS
# ====================================================

library(shiny)
library(shinydashboard)
library(tidyverse)
library(plotly)
library(DT)
library(lubridate)
library(dplyr)

# ====================================================
# 1. DATA LOADING AND PREPARATION (ONE TIME)
# ====================================================
cfb_scores <- read.csv("cfb_box_scores.csv")[1:24] %>%
  mutate(
    # Common variables for all questions
    score_diff = score_home - score_away,
    total_points = score_home + score_away,
    home_win = ifelse(score_home > score_away, 1, 0),
    season = as.numeric(season),
    
    # For Q1: Conference Realignment
    era = case_when(
      season < 2010 ~ "Pre-Realignment (2002-2009)",
      season < 2022 ~ "Conference Shuffle (2010-2021)",
      TRUE ~ "Super Conference Era (2022+)"
    ),
    power_five = conf_home %in% c("SEC", "Big Ten", "ACC", "Big 12", "Pac-12", 
                                  "sec", "big10", "acc", "big12", "pac12"),
    
    # For Q2: Time Zone
    time_clean = ifelse(is.na(time_et), "12:00 PM", as.character(time_et)),
    hour_raw = str_extract(time_clean, "^\\d+"),
    hour = as.numeric(ifelse(is.na(hour_raw), 12, hour_raw)),
    is_pm = str_detect(time_clean, "PM"),
    time_24hr = ifelse(is_pm & hour != 12, hour + 12, hour),
    time_category = case_when(
      time_24hr < 12 ~ "Morning (<12 PM ET)",
      time_24hr < 15 ~ "Early Afternoon (12-3 PM ET)",
      time_24hr < 18 ~ "Late Afternoon (3-6 PM ET)",
      TRUE ~ "Evening (6+ PM ET)"
    ),
    west_coast_conf = conf_home %in% c("Pac-12", "pac12", "Mountain West", "mwc", "wac"),
    east_coast_conf = conf_home %in% c("SEC", "sec", "ACC", "acc", "Big Ten", "big10"),
    central_conf = conf_home %in% c("Big 12", "big12", "American", "aac"),
    west_coast_early = west_coast_conf & time_24hr < 14,
    east_coast_late = east_coast_conf & time_24hr >= 19,
    region = case_when(
      west_coast_conf ~ "West Coast",
      east_coast_conf ~ "East Coast",
      central_conf ~ "Central",
      TRUE ~ "Other"
    ),
    
    # For Q3: Home Advantage
    home_ranked = !is.na(rank_home),
    away_ranked = !is.na(rank_away),
    both_ranked = !is.na(rank_home) & !is.na(rank_away),
    neither_ranked = is.na(rank_home) & is.na(rank_away)
  )

# ====================================================
# 2. SINGLE UI WITH ALL TABS
# ====================================================
ui <- dashboardPage(
  skin = "blue",
  
  dashboardHeader(
    title = tags$div(
      icon("football-ball"), 
      "CFB Research Dashboard: All 3 Questions",
      style = "font-weight: bold; font-size: 20px; margin-left: 10px;"
    ),
    titleWidth = 450
  ),
  
  dashboardSidebar(
    width = 300,
    sidebarMenu(
      id = "tabs",
      menuItem("📊 Overview", tabName = "overview", icon = icon("dashboard")),
      menuItem("ℹ️ About", tabName = "about", icon = icon("info-circle")),
      menuItem("🔄 Q1: Conference Realignment", tabName = "q1", icon = icon("exchange-alt")),
      menuItem("⏰ Q2: Time Zone", tabName = "q2", icon = icon("clock")),
      menuItem("🏠 Q3: Home Advantage", tabName = "q3", icon = icon("home")),
      menuItem("📋 Data Explorer", tabName = "data", icon = icon("table"))
    ),
    
    # Conditional sidebar panels based on selected tab
    conditionalPanel(
      condition = "input.tabs == 'q1'",
      h4("Q1 Controls:", style = "margin-left: 15px; margin-bottom: 10px;"),
      selectInput("conference", "Select Conference:",
                  choices = c("All Conferences", 
                              "Power 5 Only",
                              sort(unique(c(cfb_scores$conf_home, cfb_scores$conf_away)))),
                  selected = "All Conferences"),
      selectInput("metric", "Competitiveness Metric:",
                  choices = c("Score Differential (Home - Away)" = "score_diff",
                              "Absolute Score Difference" = "abs_diff",
                              "Total Points Per Game" = "total_points",
                              "Home Win Percentage" = "home_win"),
                  selected = "score_diff"),
      checkboxGroupInput("eras", "Include Eras:",
                         choices = unique(cfb_scores$era),
                         selected = unique(cfb_scores$era)),
      actionButton("update", "Update Analysis", icon = icon("refresh"),
                   style = "margin: 15px; width: 90%;")
    ),
    
    conditionalPanel(
      condition = "input.tabs == 'q2'",
      h4("Q2 Controls:", style = "margin-left: 15px; margin-bottom: 10px;"),
      selectInput("region_filter", "Primary Region:",
                  choices = c("All Regions", "West Coast", "East Coast", "Central", "Other"),
                  selected = "West Coast"),
      selectInput("conference_filter", "Conference (optional):",
                  choices = c("All Conferences", sort(unique(c(cfb_scores$conf_home, cfb_scores$conf_away)))),
                  selected = "All Conferences"),
      sliderInput("time_range", "Kickoff Time Range (ET):",
                  min = 9, max = 23, value = c(12, 19), step = 1),
      sliderInput("season_range", "Seasons:",
                  min = min(cfb_scores$season), max = max(cfb_scores$season),
                  value = c(2010, max(cfb_scores$season)), step = 1),
      selectInput("metric_q2", "Performance Metric:",
                  choices = c("Win Percentage" = "win_pct",
                              "Score Differential" = "score_diff",
                              "Total Points" = "total_points",
                              "Margin of Victory" = "margin"),
                  selected = "win_pct"),
      checkboxGroupInput("game_filters", "Game Filters:",
                         choices = c("Neutral Site Only" = "neutral",
                                     "Ranked Teams Only" = "ranked"),
                         selected = NULL),
      actionButton("run_analysis", "Run Analysis", 
                   icon = icon("play-circle"),
                   style = "margin: 15px; width: 90%;")
    ),
    
    conditionalPanel(
      condition = "input.tabs == 'q3'",
      h4("Q3 Controls:", style = "margin-left: 15px; margin-bottom: 10px;"),
      sliderInput("years", "Season Range:", 
                  min = min(cfb_scores$season, na.rm = TRUE),
                  max = max(cfb_scores$season, na.rm = TRUE),
                  value = c(2010, 2020),
                  sep = ""),
      selectInput("conference_q3", "Conference (optional):",
                  choices = c("All", sort(unique(c(cfb_scores$conf_home, cfb_scores$conf_away)))),
                  selected = "All"),
      checkboxGroupInput("rank_filter", "Rank Scenarios:",
                         choices = c("Both Teams Ranked" = "both",
                                     "Only Home Ranked" = "home_only",
                                     "Only Away Ranked" = "away_only",
                                     "Neither Ranked" = "neither"),
                         selected = c("both", "home_only", "away_only", "neither")),
      checkboxInput("remove_neutral", "Remove Neutral Site Games", TRUE),
      actionButton("analyze", "Run Analysis", 
                   icon = icon("play"),
                   style = "margin: 15px; width: 90%;")
    )
  ),
  
  dashboardBody(
    tags$head(
      tags$style(HTML("
        .small-box {border-radius: 8px;}
        .box {border-radius: 8px; box-shadow: 0 2px 4px rgba(0,0,0,0.1);}
        .info-box {border-radius: 6px;}
        .nav-tabs-custom > .nav-tabs > li.active {border-top-color: #3498db;}
      "))
    ),
    
    tabItems(
      # ========== TAB 1: OVERVIEW ==========
      tabItem(
        tabName = "overview",
        h2("College Football Research Dashboard"),
        fluidRow(
          valueBoxOutput("total_games_overview"),
          valueBoxOutput("home_win_overview"),
          valueBoxOutput("avg_points_overview")
        ),
        fluidRow(
          box(
            title = "Research Questions",
            width = 12,
            status = "primary",
            solidHeader = TRUE,
            HTML("
              <h3>Three Key Research Questions:</h3>
              <div style='padding: 20px;'>
                <div style='border-left: 4px solid #e74c3c; padding-left: 15px; margin-bottom: 20px;'>
                  <h4 style='color: #e74c3c;'>🔄 Question 1: Conference Realignment</h4>
                  <p><strong>Research Question:</strong> Has conference realignment affected competitive balance?</p>
                  <p><strong>Key Variables:</strong> conf_home, conf_away, score_diff, season</p>
                </div>
                
                <div style='border-left: 4px solid #3498db; padding-left: 15px; margin-bottom: 20px;'>
                  <h4 style='color: #3498db;'>⏰ Question 2: Time Zone Disadvantage</h4>
                  <p><strong>Research Question:</strong> Are West Coast teams disadvantaged in early Eastern time games?</p>
                  <p><strong>Key Variables:</strong> time_et, conference, score_home, score_away</p>
                </div>
                
                <div style='border-left: 4px solid #2ecc71; padding-left: 15px; margin-bottom: 20px;'>
                  <h4 style='color: #2ecc71;'>🏠 Question 3: Home Field Advantage</h4>
                  <p><strong>Research Question:</strong> Do home teams score more after controlling for team rank and neutral-site effects?</p>
                  <p><strong>Key Variables:</strong> score_home, score_away, rank_home, rank_away, neutral</p>
                </div>
              </div>
            ")
          )
        ),
        fluidRow(
          box(
            title = "Dataset Overview",
            width = 6,
            status = "info",
            tableOutput("data_summary")
          ),
          box(
            title = "Quick Stats",
            width = 6,
            status = "success",
            plotlyOutput("overview_plot", height = "300px")
          )
        )
      ),
      tabItem(
        tabName = "about",
        h2("About This Research"),
        
        box(
          title = "🏈 Research Motivation",
          width = 12,
          status = "primary",
          solidHeader = TRUE,
          HTML("
      <div style='padding: 20px; line-height: 1.6;'>
        <p style='font-size: 16px;'>
          <strong>College football has undergone dramatic transformation</strong> through conference realignment, 
          playoff expansion, and shifting media landscapes, raising critical questions about their impact on 
          competitive balance and fairness. This research analyzes over 18,000 games (2002-2024) to investigate 
          whether structural changes have made games more or less competitive, if West Coast teams face time zone 
          disadvantages in early Eastern games, and how much home field advantage truly matters when controlling 
          for team rankings—providing data-driven insights into the evolving dynamics of the sport and their 
          implications for scheduling, economics, and competitive equity.
        </p>
      </div>
    ")
        ),
        
        box(
          title = "📊 Data Source & Preparation",
          width = 12,
          status = "info",
          solidHeader = TRUE,
          HTML("
      <div style='padding: 20px; line-height: 1.6;'>
        <p style='font-size: 16px;'>
          <strong>The analysis is built on a comprehensive dataset</strong> sourced from ESPN's Team Stats page, 
          which includes every NCAA FBS (Division I-A) football game from 2002 to 2024. After collecting the raw 
          data, I performed several cleaning and standardization steps to ensure consistency and reliability. 
          This involved reconciling variations in team names—for example, merging 'Florida International' and 
          'Florida Intl' under a single identifier, 'FIU'—so that each program is referenced consistently throughout 
          the dataset. It's important to note that while full game statistics are available beginning in 2004, 
          some earlier data points may be limited. Additionally, any irregularities or errors present in the 
          original ESPN data, such as occasional inaccuracies in possession time (particularly in earlier seasons), 
          have been preserved as-is to maintain transparency and reflect the real-world nature of the underlying data.
        </p>
      </div>
    ")
        ),
        
        box(
          title = "📈 Methodology",
          width = 6,
          status = "warning",
          solidHeader = TRUE,
          HTML("
      <div style='padding: 15px;'>
        <h4>Analytical Approach:</h4>
        <ul style='font-size: 14px;'>
          <li>Statistical comparison across defined eras (Pre-Realignment, Conference Shuffle, Super Conference)</li>
          <li>Time zone analysis using Eastern Time kickoff data</li>
          <li>Home/away performance controlling for team rankings</li>
          <li>Interactive visualization for exploratory analysis</li>
        </ul>
      </div>
    ")
        )
      ),
      # ========== TAB 2: QUESTION 1 ==========
      tabItem(
        tabName = "q1",
        h2("Q1: Conference Realignment Impact on Competitive Balance"),
        
        # Key Metrics
        fluidRow(
          valueBoxOutput("avg_competitiveness"),
          valueBoxOutput("change_pre_post"),
          valueBoxOutput("closest_era")
        ),
        
        # Main Visualization
        fluidRow(
          box(
            title = "Conference Realignment Impact on Competitive Balance",
            status = "primary",
            solidHeader = TRUE,
            width = 12,
            plotlyOutput("realignment_plot")
          )
        ),
        
        # Statistical Analysis
        fluidRow(
          box(
            title = "Statistical Summary by Era",
            width = 6,
            tableOutput("era_stats")
          ),
          box(
            title = "Game Data (Sample)",
            width = 6,
            DTOutput("game_data")
          )
        ),
        
        # Key Findings
        fluidRow(
          box(
            title = "Key Findings",
            width = 12,
            status = "success",
            verbatimTextOutput("findings_text")
          )
        )
      ),
      
      # ========== TAB 3: QUESTION 2 ==========
      tabItem(
        tabName = "q2",
        h2("Q2: Time Zone Disadvantage Analysis"),
        p("Investigating whether West Coast teams are disadvantaged in early Eastern time games"),
        
        # Key Metrics
        fluidRow(
          valueBoxOutput("disadvantage_box"),
          valueBoxOutput("optimal_time_box"),
          valueBoxOutput("total_games_box")
        ),
        
        br(),
        
        # Main Visualization Row
        fluidRow(
          box(
            title = "Performance by Region and Game Time",
            status = "primary",
            solidHeader = TRUE,
            width = 12,
            collapsible = TRUE,
            plotlyOutput("main_plot", height = "500px")
          )
        ),
        
        # Secondary Visualizations
        fluidRow(
          box(
            title = "Early vs Late Game Comparison",
            status = "warning",
            solidHeader = TRUE,
            width = 6,
            plotlyOutput("comparison_plot")
          ),
          box(
            title = "Game Distribution by Time",
            status = "info",
            solidHeader = TRUE,
            width = 6,
            plotlyOutput("distribution_plot")
          )
        ),
        
        # Statistical Summary
        fluidRow(
          box(
            title = "Statistical Analysis",
            width = 12,
            status = "success",
            solidHeader = TRUE,
            DTOutput("stats_table")
          )
        ),
        
        # Key Findings
        fluidRow(
          box(
            title = "Key Findings & Recommendations",
            width = 12,
            status = "danger",
            solidHeader = TRUE,
            htmlOutput("findings_text_q2")
          )
        )
      ),
      
      # ========== TAB 4: QUESTION 3 ==========
      tabItem(
        tabName = "q3",
        h2("Q3: Home Field Advantage Analysis"),
        
        # Key Metrics
        fluidRow(
          valueBoxOutput("avg_home_adv"),
          valueBoxOutput("rank_effect"),
          valueBoxOutput("neutral_effect")
        ),
        
        # Main Visualization
        fluidRow(
          box(
            title = "Home Field Advantage by Rank Scenario",
            status = "primary",
            solidHeader = TRUE,
            width = 12,
            plotlyOutput("main_plot_q3")
          )
        ),
        
        # Secondary Analysis
        fluidRow(
          box(
            title = "Home vs Away Scoring Comparison",
            width = 6,
            plotlyOutput("scoring_plot")
          ),
          box(
            title = "Win Probability by Rank Difference",
            width = 6,
            plotlyOutput("rank_diff_plot")
          )
        ),
        
        # Results
        fluidRow(
          box(
            title = "Statistical Summary",
            width = 12,
            status = "success",
            tableOutput("summary_table")
          )
        ),
        
        # Key Findings
        fluidRow(
          box(
            title = "Key Findings",
            width = 12,
            status = "info",
            htmlOutput("findings_text_q3")
          )
        )
      ),
      
      # ========== TAB 5: DATA EXPLORER ==========
      tabItem(
        tabName = "data",
        h2("Data Explorer"),
        box(
          width = 12,
          status = "info",
          DTOutput("raw_data_table")
        )
      )
    )
  )
)

# ====================================================
# 3. SINGLE SERVER FUNCTION WITH ALL LOGIC
# ====================================================
server <- function(input, output) {
  
  # ========== OVERVIEW TAB ==========
  output$total_games_overview <- renderValueBox({
    valueBox(
      nrow(cfb_scores),
      "Total Games",
      icon = icon("football-ball"),
      color = "blue"
    )
  })
  
  output$home_win_overview <- renderValueBox({
    pct <- round(mean(cfb_scores$home_win, na.rm = TRUE) * 100, 1)
    valueBox(
      paste0(pct, "%"),
      "Home Win %",
      icon = icon("trophy"),
      color = "green"
    )
  })
  
  output$avg_points_overview <- renderValueBox({
    avg <- round(mean(cfb_scores$total_points, na.rm = TRUE), 1)
    valueBox(
      avg,
      "Avg Points/Game",
      icon = icon("chart-line"),
      color = "red"
    )
  })
  
  output$data_summary <- renderTable({
    data.frame(
      Statistic = c("Total Games", "Seasons", "Teams", "Conferences", 
                    "Avg Home Score", "Avg Away Score", "Avg Margin"),
      Value = c(
        nrow(cfb_scores),
        paste(min(cfb_scores$season), "-", max(cfb_scores$season)),
        length(unique(c(cfb_scores$home, cfb_scores$away))),
        length(unique(c(cfb_scores$conf_home, cfb_scores$conf_away))),
        round(mean(cfb_scores$score_home, na.rm = TRUE), 1),
        round(mean(cfb_scores$score_away, na.rm = TRUE), 1),
        round(mean(cfb_scores$score_diff, na.rm = TRUE), 1)
      )
    )
  })
  
  output$overview_plot <- renderPlotly({
    cfb_scores %>%
      group_by(season) %>%
      summarise(
        avg_points = mean(total_points, na.rm = TRUE),
        games = n()
      ) %>%
      plot_ly(x = ~season, y = ~avg_points, type = 'scatter', mode = 'lines+markers',
              line = list(color = '#3498db'),
              marker = list(color = '#3498db'),
              text = ~paste("Season:", season, "<br>Avg Points:", round(avg_points, 1)),
              hoverinfo = 'text') %>%
      layout(
        title = "Scoring Trends Over Time",
        xaxis = list(title = "Season"),
        yaxis = list(title = "Average Total Points")
      )
  })
  
  # ========== QUESTION 1 LOGIC ==========
  filtered_data_q1 <- reactive({
    req(input$update)
    
    data <- cfb_scores
    
    if(input$conference == "Power 5 Only") {
      data <- data %>% filter(power_five == TRUE)
    } else if(input$conference != "All Conferences") {
      data <- data %>% 
        filter(conf_home == input$conference | conf_away == input$conference)
    }
    
    data <- data %>% filter(era %in% input$eras)
    
    data <- data %>%
      mutate(
        abs_diff = abs(score_diff),
        competitiveness = 1 / (abs_diff + 1)
      )
    
    return(data)
  }) %>% bindEvent(input$update)
  
  era_comparison <- reactive({
    data <- filtered_data_q1()
    
    stats <- data %>%
      group_by(era) %>%
      summarise(
        avg_score_diff = mean(score_diff, na.rm = TRUE),
        avg_abs_diff = mean(abs_diff, na.rm = TRUE),
        avg_total_points = mean(total_points, na.rm = TRUE),
        home_win_pct = mean(home_win, na.rm = TRUE) * 100,
        games = n(),
        .groups = 'drop'
      ) %>%
      mutate(
        selected_metric = case_when(
          input$metric == "score_diff" ~ avg_score_diff,
          input$metric == "abs_diff" ~ avg_abs_diff,
          input$metric == "total_points" ~ avg_total_points,
          input$metric == "home_win" ~ home_win_pct
        )
      )
    
    return(stats)
  })
  
  output$avg_competitiveness <- renderValueBox({
    stats <- era_comparison()
    current_era <- stats %>% filter(era == "Super Conference Era (2022+)")
    
    if(nrow(current_era) > 0) {
      if(input$metric == "abs_diff") {
        value <- current_era$avg_abs_diff
        subtitle <- "Avg Margin of Victory (Lower = More Competitive)"
      } else if(input$metric == "score_diff") {
        value <- current_era$avg_score_diff
        subtitle <- "Avg Home Advantage"
      } else if(input$metric == "total_points") {
        value <- current_era$avg_total_points
        subtitle <- "Avg Total Points/Game"
      } else {
        value <- current_era$home_win_pct
        subtitle <- "Home Win %"
      }
      
      valueBox(
        round(value, 1),
        subtitle,
        icon = icon("chart-line"),
        color = "blue"
      )
    } else {
      valueBox("N/A", "Select different eras", color = "yellow")
    }
  })
  
  output$change_pre_post <- renderValueBox({
    stats <- era_comparison()
    
    if("Pre-Realignment (2002-2009)" %in% stats$era & 
       "Super Conference Era (2022+)" %in% stats$era) {
      
      pre <- stats %>% filter(era == "Pre-Realignment (2002-2009)") %>% pull(selected_metric)
      post <- stats %>% filter(era == "Super Conference Era (2022+)") %>% pull(selected_metric)
      change <- post - pre
      
      valueBox(
        paste0(ifelse(change > 0, "+", ""), round(change, 1)),
        "Change from Pre to Post",
        icon = icon(ifelse(change > 0, "arrow-up", "arrow-down")),
        color = ifelse(abs(change) < 1, "yellow", 
                       ifelse(change > 0, "green", "red"))
      )
    } else {
      valueBox("N/A", "Need both eras selected", color = "yellow")
    }
  })
  
  output$closest_era <- renderValueBox({
    stats <- era_comparison()
    
    if(input$metric == "abs_diff") {
      most_competitive <- stats %>% 
        filter(avg_abs_diff == min(avg_abs_diff)) %>%
        pull(era)
    } else {
      most_competitive <- stats %>%
        slice(1) %>%
        pull(era)
    }
    
    valueBox(
      str_extract(most_competitive, "^[A-Za-z\\-]+"),
      "Most Competitive Era",
      icon = icon("trophy"),
      color = "green"
    )
  })
  
  output$realignment_plot <- renderPlotly({
    stats <- era_comparison()
    
    y_label <- case_when(
      input$metric == "score_diff" ~ "Average Score Differential (Home - Away)",
      input$metric == "abs_diff" ~ "Average Margin of Victory",
      input$metric == "total_points" ~ "Average Total Points per Game",
      input$metric == "home_win" ~ "Home Win Percentage (%)"
    )
    
    p <- plot_ly(stats, x = ~era, y = ~selected_metric, type = 'bar',
                 text = ~paste("Era:", era, 
                               "<br>Value:", round(selected_metric, 1),
                               "<br>Games:", games),
                 hoverinfo = 'text',
                 marker = list(color = c('#e74c3c', '#3498db', '#2ecc71'))) %>%
      layout(
        title = paste("Impact of Conference Realignment on", y_label),
        xaxis = list(title = ""),
        yaxis = list(title = y_label),
        showlegend = FALSE
      )
    
    if(input$metric == "score_diff") {
      p <- p %>% 
        add_segments(x = 0, xend = nrow(stats)+1, 
                     y = 0, yend = 0,
                     line = list(color = 'black', dash = 'dash'))
    }
    
    p
  })
  
  output$era_stats <- renderTable({
    stats <- era_comparison() %>%
      select(Era = era, 
             Games = games,
             `Avg Score Diff` = avg_score_diff,
             `Avg Margin` = avg_abs_diff,
             `Home Win %` = home_win_pct,
             `Total Pts/Game` = avg_total_points) %>%
      mutate(across(where(is.numeric), ~round(., 2)))
    
    stats
  })
  
  output$game_data <- renderDT({
    filtered_data_q1() %>%
      select(season, week, home, away, score_home, score_away, conf_home, conf_away) %>%
      head(20)
  })
  
  output$findings_text <- renderText({
    stats <- era_comparison()
    
    if(nrow(stats) >= 2) {
      if("Pre-Realignment (2002-2009)" %in% stats$era & 
         "Super Conference Era (2022+)" %in% stats$era) {
        
        pre <- stats %>% filter(era == "Pre-Realignment (2002-2009)")
        post <- stats %>% filter(era == "Super Conference Era (2022+)")
        
        margin_change <- post$avg_abs_diff - pre$avg_abs_diff
        home_adv_change <- post$avg_score_diff - pre$avg_score_diff
        
        paste(
          "KEY FINDINGS - CONFERENCE REALIGNMENT IMPACT\n",
          "=============================================\n\n",
          "1. COMPETITIVE BALANCE:\n",
          ifelse(margin_change > 0, 
                 paste("Games have become LESS competitive by", round(margin_change, 1), "points on average."),
                 paste("Games have become MORE competitive by", round(abs(margin_change), 1), "points on average.")),
          "\n\n",
          "2. HOME FIELD ADVANTAGE:\n",
          ifelse(home_adv_change > 0,
                 paste("Home field advantage has INCREASED by", round(home_adv_change, 1), "points."),
                 paste("Home field advantage has DECREASED by", round(abs(home_adv_change), 1), "points.")),
          "\n\n",
          "3. SCORING TRENDS:\n",
          "Total points per game changed from", round(pre$avg_total_points, 1), 
          "to", round(post$avg_total_points, 1), "points.",
          "\n\n",
          "4. HOME WIN PERCENTAGE:\n",
          "Changed from", round(pre$home_win_pct, 1), "% to", 
          round(post$home_win_pct, 1), "%.",
          "\n\n",
          "CONCLUSION:\n",
          ifelse(abs(margin_change) > 3, 
                 "Conference realignment has had a SIGNIFICANT impact on competitive balance.",
                 "Conference realignment has had a MINOR impact on competitive balance.")
        )
      } else {
        "Please select both 'Pre-Realignment' and 'Super Conference Era' for comparison."
      }
    } else {
      "Select at least two eras to compare."
    }
  })
  
  # ========== QUESTION 2 LOGIC ==========
  filtered_data_q2 <- reactive({
    req(input$run_analysis)
    
    data <- cfb_scores
    
    if(input$region_filter != "All Regions") {
      data <- data %>% filter(region == input$region_filter)
    }
    
    if(input$conference_filter != "All Conferences") {
      data <- data %>% filter(conf_home == input$conference_filter | 
                                conf_away == input$conference_filter)
    }
    
    data <- data %>% 
      filter(time_24hr >= input$time_range[1] & 
               time_24hr <= input$time_range[2])
    
    data <- data %>% 
      filter(season >= input$season_range[1] & 
               season <= input$season_range[2])
    
    if("neutral" %in% input$game_filters) {
      data <- data %>% filter(neutral == TRUE)
    }
    
    if("ranked" %in% input$game_filters) {
      data <- data %>% filter(!is.na(rank_home) | !is.na(rank_away))
    }
    
    return(data)
  }) %>% bindEvent(input$run_analysis)
  
  analysis_stats_q2 <- reactive({
    data <- filtered_data_q2()
    
    if(nrow(data) == 0) {
      return(NULL)
    }
    
    region_stats <- data %>%
      group_by(region, time_category) %>%
      summarise(
        games = n(),
        win_pct = mean(home_win, na.rm = TRUE) * 100,
        score_diff = mean(score_diff, na.rm = TRUE),
        total_points = mean(total_points, na.rm = TRUE),
        margin = mean(abs(score_diff), na.rm = TRUE),
        .groups = 'drop'
      )
    
    wc_stats <- data %>%
      filter(region == "West Coast") %>%
      mutate(time_group = ifelse(time_24hr < 14, "Early (<2 PM ET)", "Late (≥2 PM ET)")) %>%
      group_by(time_group) %>%
      summarise(
        games = n(),
        win_pct = mean(home_win) * 100,
        score_diff = mean(score_diff),
        .groups = 'drop'
      )
    
    overall_stats <- data %>%
      summarise(
        total_games = n(),
        west_coast_games = sum(region == "West Coast"),
        west_coast_early = sum(west_coast_early),
        avg_win_pct = mean(home_win) * 100
      )
    
    return(list(
      region_stats = region_stats,
      wc_stats = wc_stats,
      overall = overall_stats,
      raw_data = data
    ))
  })
  
  output$disadvantage_box <- renderValueBox({
    stats <- analysis_stats_q2()
    
    if(is.null(stats) || nrow(stats$wc_stats) < 2) {
      return(valueBox("N/A", "Need West Coast Data", 
                      icon = icon("exclamation-triangle"), color = "yellow"))
    }
    
    early <- stats$wc_stats %>% filter(time_group == "Early (<2 PM ET)")
    late <- stats$wc_stats %>% filter(time_group == "Late (≥2 PM ET)")
    
    if(nrow(early) > 0 && nrow(late) > 0) {
      diff <- early$win_pct - late$win_pct
      
      valueBox(
        paste0(round(diff, 1), " pp"),
        "Early Game Disadvantage",
        icon = icon(ifelse(diff < 0, "arrow-down", "arrow-up")),
        color = ifelse(diff < -5, "red", 
                       ifelse(diff < 0, "yellow", "green"))
      )
    } else {
      valueBox("N/A", "Insufficient Data", color = "yellow")
    }
  })
  
  output$optimal_time_box <- renderValueBox({
    stats <- analysis_stats_q2()
    
    if(is.null(stats) || nrow(stats$region_stats) == 0) {
      return(valueBox("N/A", "No Data", color = "yellow"))
    }
    
    if(input$region_filter != "All Regions") {
      region_data <- stats$region_stats %>% 
        filter(region == input$region_filter)
      
      if(nrow(region_data) > 0) {
        best_time <- region_data %>%
          filter(win_pct == max(win_pct, na.rm = TRUE)) %>%
          slice(1)
        
        valueBox(
          best_time$time_category,
          "Best Time for Region",
          icon = icon("trophy"),
          color = "green"
        )
      } else {
        valueBox("Evening", "Default", icon = icon("clock"), color = "blue")
      }
    } else {
      best_overall <- stats$region_stats %>%
        group_by(time_category) %>%
        summarise(avg_win = mean(win_pct, na.rm = TRUE)) %>%
        filter(avg_win == max(avg_win, na.rm = TRUE)) %>%
        slice(1)
      
      valueBox(
        best_overall$time_category,
        "Overall Best Time",
        icon = icon("star"),
        color = "green"
      )
    }
  })
  
  output$total_games_box <- renderValueBox({
    stats <- analysis_stats_q2()
    
    if(is.null(stats)) {
      return(valueBox("0", "Games Analyzed", icon = icon("database"), color = "blue"))
    }
    
    valueBox(
      stats$overall$total_games,
      "Games Analyzed",
      icon = icon("football-ball"),
      color = "blue"
    )
  })
  
  output$main_plot <- renderPlotly({
    stats <- analysis_stats_q2()
    
    if(is.null(stats) || nrow(stats$region_stats) == 0) {
      return(plot_ly() %>%
               layout(title = "No data available with current filters",
                      xaxis = list(showgrid = FALSE, zeroline = FALSE, showticklabels = FALSE),
                      yaxis = list(showgrid = FALSE, zeroline = FALSE, showticklabels = FALSE)))
    }
    
    plot_data <- stats$region_stats
    
    if(input$metric_q2 == "win_pct") {
      y_values <- plot_data$win_pct
      y_title <- "Win Percentage (%)"
      hover_text <- paste("Win %:", round(plot_data$win_pct, 1), "%")
    } else if(input$metric_q2 == "score_diff") {
      y_values <- plot_data$score_diff
      y_title <- "Score Differential"
      hover_text <- paste("Diff:", round(plot_data$score_diff, 1))
    } else if(input$metric_q2 == "total_points") {
      y_values <- plot_data$total_points
      y_title <- "Total Points"
      hover_text <- paste("Points:", round(plot_data$total_points, 1))
    } else {
      y_values <- plot_data$margin
      y_title <- "Margin of Victory"
      hover_text <- paste("Margin:", round(plot_data$margin, 1))
    }
    
    plot_ly(plot_data,
            x = ~time_category,
            y = ~y_values,
            color = ~region,
            type = 'bar',
            colors = c('#e74c3c', '#3498db', '#2ecc71', '#f39c12'),
            text = ~paste("Region:", region,
                          "<br>Time:", time_category,
                          "<br>Games:", games,
                          "<br>", hover_text),
            hoverinfo = 'text') %>%
      layout(title = paste("Performance by Region and Game Time"),
             xaxis = list(title = "Kickoff Time Category", categoryorder = "array",
                          categoryarray = c("Morning (<12 PM ET)", "Early Afternoon (12-3 PM ET)",
                                            "Late Afternoon (3-6 PM ET)", "Evening (6+ PM ET)")),
             yaxis = list(title = y_title),
             barmode = 'group',
             showlegend = TRUE)
  })
  
  output$comparison_plot <- renderPlotly({
    stats <- analysis_stats_q2()
    
    if(is.null(stats) || nrow(stats$wc_stats) < 2) {
      return(plot_ly() %>%
               layout(title = "Need West Coast data for comparison"))
    }
    
    plot_ly(stats$wc_stats,
            x = ~time_group,
            y = ~win_pct,
            type = 'bar',
            marker = list(color = c('#e74c3c', '#3498db')),
            text = ~paste("Games:", games,
                          "<br>Win %:", round(win_pct, 1), "%"),
            hoverinfo = 'text') %>%
      layout(title = "West Coast: Early vs Late Games",
             xaxis = list(title = ""),
             yaxis = list(title = "Win Percentage (%)"))
  })
  
  output$distribution_plot <- renderPlotly({
    stats <- analysis_stats_q2()
    
    if(is.null(stats)) {
      return(plot_ly() %>%
               layout(title = "No data available"))
    }
    
    dist_data <- stats$raw_data %>%
      count(region, time_category) %>%
      group_by(region) %>%
      mutate(percent = n / sum(n) * 100)
    
    plot_ly(dist_data,
            x = ~region,
            y = ~percent,
            color = ~time_category,
            type = 'bar',
            colors = 'Set2',
            text = ~paste("Region:", region,
                          "<br>Time:", time_category,
                          "<br>Games:", n,
                          "<br>Percent:", round(percent, 1), "%"),
            hoverinfo = 'text') %>%
      layout(title = "Game Distribution by Region and Time",
             xaxis = list(title = "Region"),
             yaxis = list(title = "Percentage of Games (%)"),
             barmode = 'stack')
  })
  
  output$stats_table <- renderDT({
    stats <- analysis_stats_q2()
    
    if(is.null(stats) || nrow(stats$region_stats) == 0) {
      return(data.frame(Message = "No data available with current filters"))
    }
    
    stats$region_stats %>%
      mutate(
        Region = region,
        `Time Category` = time_category,
        Games = games,
        `Win %` = round(win_pct, 1),
        `Score Diff` = round(score_diff, 1),
        `Total Points` = round(total_points, 1),
        Margin = round(margin, 1)
      ) %>%
      select(Region, `Time Category`, Games, `Win %`, `Score Diff`, `Total Points`, Margin) %>%
      arrange(Region, `Time Category`)
  })
  
  output$findings_text_q2 <- renderUI({
    stats <- analysis_stats_q2()
    
    if(is.null(stats) || nrow(stats$wc_stats) < 2) {
      return(HTML("<p>Please run the analysis with West Coast data to see findings.</p>"))
    }
    
    early <- stats$wc_stats %>% filter(time_group == "Early (<2 PM ET)")
    late <- stats$wc_stats %>% filter(time_group == "Late (≥2 PM ET)")
    
    win_diff <- early$win_pct - late$win_pct
    score_diff_val <- early$score_diff - late$score_diff
    
    if(win_diff < -10) {
      conclusion <- "STRONG evidence of time zone disadvantage"
      recommendation <- "Avoid scheduling West Coast home games before 2 PM ET"
      color <- "red"
    } else if(win_diff < -5) {
      conclusion <- "MODERATE evidence of time zone disadvantage"
      recommendation <- "Consider limiting early games for West Coast teams"
      color <- "orange"
    } else if(win_diff < 0) {
      conclusion <- "SLIGHT evidence of time zone disadvantage"
      recommendation <- "Monitor but no major scheduling changes needed"
      color <- "yellow"
    } else {
      conclusion <- "NO evidence of time zone disadvantage"
      recommendation <- "Current scheduling practices are effective"
      color <- "green"
    }
    
    HTML(paste0(
      "<h3>Key Findings</h3>",
      "<div style='background-color: #f8f9fa; padding: 15px; border-radius: 5px;'>",
      "<p><strong>West Coast Performance Analysis:</strong></p>",
      "<ul>",
      "<li>Early games (<2 PM ET): <strong>", round(early$win_pct, 1), "% win rate</strong></li>",
      "<li>Late games (≥2 PM ET): <strong>", round(late$win_pct, 1), "% win rate</strong></li>",
      "<li>Difference: <strong>", round(win_diff, 1), " percentage points</strong></li>",
      "</ul>",
      "<p><strong>Conclusion:</strong> <span style='color:", color, "; font-weight: bold;'>", conclusion, "</span></p>",
      "<p><strong>Recommendation:</strong> ", recommendation, "</p>",
      "<hr>",
      "<p><strong>Analysis Details:</strong></p>",
      "<ul>",
      "<li>Total games analyzed: ", stats$overall$total_games, "</li>",
      "<li>West Coast games: ", stats$overall$west_coast_games, "</li>",
      "<li>West Coast early games: ", stats$overall$west_coast_early, "</li>",
      "<li>Time range analyzed: ", input$time_range[1], ":00 to ", input$time_range[2], ":00 ET</li>",
      "<li>Seasons: ", input$season_range[1], " to ", input$season_range[2], "</li>",
      "</ul>",
      "</div>"
    ))
  })
  
  # ========== QUESTION 3 LOGIC ==========
  filtered_data_q3 <- reactive({
    req(input$analyze)
    
    data <- cfb_scores
    
    data <- data %>%
      filter(season >= input$years[1] & season <= input$years[2])
    
    if(input$conference_q3 != "All") {
      data <- data %>%
        filter(conf_home == input$conference_q3 | conf_away == input$conference_q3)
    }
    
    if("both" %in% input$rank_filter) {
      data <- data %>% filter(both_ranked == TRUE)
    }
    if("home_only" %in% input$rank_filter) {
      data <- data %>% filter(home_ranked == TRUE & away_ranked == FALSE)
    }
    if("away_only" %in% input$rank_filter) {
      data <- data %>% filter(home_ranked == FALSE & away_ranked == TRUE)
    }
    if("neither" %in% input$rank_filter) {
      data <- data %>% filter(neither_ranked == TRUE)
    }
    
    if(input$remove_neutral) {
      if("neutral" %in% names(data)) {
        data <- data %>% filter(neutral == FALSE | is.na(neutral))
      }
    }
    
    return(data)
  }) %>% bindEvent(input$analyze)
  
  calc_stats_q3 <- reactive({
    data <- filtered_data_q3()
    
    if(nrow(data) == 0) {
      return(NULL)
    }
    
    overall <- data %>%
      summarise(
        total_games = n(),
        home_wins = sum(home_win, na.rm = TRUE),
        home_win_pct = mean(home_win, na.rm = TRUE) * 100,
        avg_score_diff = mean(score_diff, na.rm = TRUE),
        avg_home_points = mean(score_home, na.rm = TRUE),
        avg_away_points = mean(score_away, na.rm = TRUE)
      )
    
    by_rank <- data %>%
      mutate(
        rank_scenario = case_when(
          both_ranked == TRUE ~ "Both Ranked",
          home_ranked == TRUE & away_ranked == FALSE ~ "Only Home Ranked",
          home_ranked == FALSE & away_ranked == TRUE ~ "Only Away Ranked",
          neither_ranked == TRUE ~ "Neither Ranked",
          TRUE ~ "Other"
        )
      ) %>%
      filter(!is.na(rank_scenario) & rank_scenario != "Other") %>%
      group_by(rank_scenario) %>%
      summarise(
        games = n(),
        home_win_pct = mean(home_win, na.rm = TRUE) * 100,
        avg_score_diff = mean(score_diff, na.rm = TRUE),
        avg_home_points = mean(score_home, na.rm = TRUE),
        avg_away_points = mean(score_away, na.rm = TRUE),
        .groups = 'drop'
      )
    
    if(!input$remove_neutral && "neutral" %in% names(data)) {
      neutral_stats <- data %>%
        group_by(neutral) %>%
        summarise(
          games = n(),
          home_win_pct = mean(home_win, na.rm = TRUE) * 100,
          .groups = 'drop'
        )
    } else {
      neutral_stats <- NULL
    }
    
    return(list(
      overall = overall,
      by_rank = by_rank,
      neutral_stats = neutral_stats,
      raw_data = data
    ))
  })
  
  output$avg_home_adv <- renderValueBox({
    stats <- calc_stats_q3()
    
    if(is.null(stats)) {
      return(valueBox("N/A", "No Data", color = "yellow"))
    }
    
    valueBox(
      paste0(round(stats$overall$home_win_pct, 1), "%"),
      "Home Win Percentage",
      icon = icon("trophy"),
      color = ifelse(stats$overall$home_win_pct > 60, "green",
                     ifelse(stats$overall$home_win_pct > 50, "blue", "red"))
    )
  })
  
  output$rank_effect <- renderValueBox({
    stats <- calc_stats_q3()
    
    if(is.null(stats) || nrow(stats$by_rank) < 2) {
      return(valueBox("N/A", "Rank Effect", color = "yellow"))
    }
    
    max_win <- max(stats$by_rank$home_win_pct, na.rm = TRUE)
    min_win <- min(stats$by_rank$home_win_pct, na.rm = TRUE)
    diff <- max_win - min_win
    
    valueBox(
      paste0(round(diff, 1), " pp"),
      "Rank Impact on Home Win %",
      icon = icon("chart-line"),
      color = ifelse(diff > 10, "red",
                     ifelse(diff > 5, "orange", "green"))
    )
  })
  
  output$neutral_effect <- renderValueBox({
    stats <- calc_stats_q3()
    
    if(is.null(stats) || is.null(stats$neutral_stats) || nrow(stats$neutral_stats) < 2) {
      return(valueBox("N/A", "Neutral Site Effect", color = "yellow"))
    }
    
    home_games <- stats$neutral_stats %>% filter(neutral == FALSE)
    neutral_games <- stats$neutral_stats %>% filter(neutral == TRUE)
    
    if(nrow(home_games) > 0 && nrow(neutral_games) > 0) {
      diff <- home_games$home_win_pct - neutral_games$home_win_pct
      
      valueBox(
        paste0(round(diff, 1), " pp"),
        "Home vs Neutral Difference",
        icon = icon("exchange-alt"),
        color = ifelse(diff > 5, "green",
                       ifelse(diff > 0, "blue", "red"))
      )
    } else {
      valueBox("N/A", "Neutral Site Effect", color = "yellow")
    }
  })
  
  output$main_plot_q3 <- renderPlotly({
    stats <- calc_stats_q3()
    
    if(is.null(stats) || nrow(stats$by_rank) == 0) {
      return(plot_ly() %>%
               layout(title = "No data available with current filters",
                      xaxis = list(showgrid = FALSE, zeroline = FALSE),
                      yaxis = list(showgrid = FALSE, zeroline = FALSE)))
    }
    
    plot_ly(stats$by_rank,
            x = ~rank_scenario,
            y = ~home_win_pct,
            type = 'bar',
            marker = list(color = '#3498db'),
            text = ~paste("Scenario:", rank_scenario,
                          "<br>Win %:", round(home_win_pct, 1), "%",
                          "<br>Games:", games),
            hoverinfo = 'text') %>%
      layout(
        title = "Home Win Percentage by Rank Scenario",
        xaxis = list(title = ""),
        yaxis = list(title = "Home Win Percentage (%)", range = c(0, 100))
      )
  })
  
  output$scoring_plot <- renderPlotly({
    stats <- calc_stats_q3()
    
    if(is.null(stats) || nrow(stats$by_rank) == 0) {
      return(plot_ly() %>%
               layout(title = "No data available with current filters"))
    }
    
    plot_data <- stats$by_rank %>%
      pivot_longer(cols = c(avg_home_points, avg_away_points),
                   names_to = "team_type",
                   values_to = "avg_points") %>%
      mutate(team_type = ifelse(team_type == "avg_home_points", "Home", "Away"))
    
    plot_ly(plot_data,
            x = ~rank_scenario,
            y = ~avg_points,
            color = ~team_type,
            type = 'bar',
            colors = c('#2ecc71', '#e74c3c'),
            text = ~paste("Team:", team_type,
                          "<br>Avg Points:", round(avg_points, 1)),
            hoverinfo = 'text') %>%
      layout(
        title = "Average Scoring by Team Type and Rank",
        xaxis = list(title = ""),
        yaxis = list(title = "Average Points"),
        barmode = 'group'
      )
  })
  
  output$rank_diff_plot <- renderPlotly({
    data <- filtered_data_q3()
    
    if(nrow(data) == 0) {
      return(plot_ly() %>%
               layout(title = "No data available with current filters"))
    }
    
    rank_data <- data %>%
      filter(!is.na(rank_home) & !is.na(rank_away)) %>%
      mutate(
        rank_diff = rank_away - rank_home,
        rank_diff_group = case_when(
          rank_diff <= -10 ~ "Away Much Better",
          rank_diff <= -5 ~ "Away Better",
          rank_diff <= 5 ~ "Even",
          rank_diff <= 10 ~ "Home Better",
          TRUE ~ "Home Much Better"
        )
      ) %>%
      group_by(rank_diff_group) %>%
      summarise(
        games = n(),
        home_win_pct = mean(home_win, na.rm = TRUE) * 100,
        .groups = 'drop'
      )
    
    if(nrow(rank_data) == 0) {
      return(plot_ly() %>%
               layout(title = "No ranked matchups with current filters"))
    }
    
    plot_ly(rank_data,
            x = ~rank_diff_group,
            y = ~home_win_pct,
            type = 'scatter',
            mode = 'lines+markers',
            marker = list(size = 10, color = '#9b59b6'),
            line = list(color = '#9b59b6'),
            text = ~paste("Rank Difference:", rank_diff_group,
                          "<br>Win %:", round(home_win_pct, 1), "%",
                          "<br>Games:", games),
            hoverinfo = 'text') %>%
      layout(
        title = "Home Win % by Rank Difference",
        xaxis = list(title = "Rank Difference (Home vs Away)"),
        yaxis = list(title = "Home Win Percentage (%)", range = c(0, 100))
      )
  })
  
  output$summary_table <- renderTable({
    stats <- calc_stats_q3()
    
    if(is.null(stats)) {
      return(data.frame(Message = "No data available with current filters"))
    }
    
    stats$by_rank %>%
      mutate(
        `Home Win %` = round(home_win_pct, 1),
        `Score Diff` = round(avg_score_diff, 1),
        `Home Points` = round(avg_home_points, 1),
        `Away Points` = round(avg_away_points, 1)
      ) %>%
      select(Scenario = rank_scenario, Games = games, 
             `Home Win %`, `Score Diff`, `Home Points`, `Away Points`)
  })
  
  output$findings_text_q3 <- renderUI({
    stats <- calc_stats_q3()
    
    if(is.null(stats)) {
      return(HTML("<p>Please run the analysis to see findings.</p>"))
    }
    
    overall <- stats$overall
    by_rank <- stats$by_rank
    strongest <- by_rank[which.max(by_rank$home_win_pct), ]
    weakest <- by_rank[which.min(by_rank$home_win_pct), ]
    
    HTML(paste0(
      "<h3>Key Findings: Home Field Advantage Analysis</h3>",
      "<div style='background-color: #f8f9fa; padding: 15px; border-radius: 5px;'>",
      "<p><strong>Overall Home Field Advantage:</strong> ", 
      round(overall$home_win_pct, 1), "% of games are won by the home team.</p>",
      
      "<p><strong>Rank Impact Analysis:</strong></p>",
      "<ul>",
      "<li><strong>Strongest home advantage:</strong> ", strongest$rank_scenario, 
      " (", round(strongest$home_win_pct, 1), "% win rate)</li>",
      "<li><strong>Weakest home advantage:</strong> ", weakest$rank_scenario, 
      " (", round(weakest$home_win_pct, 1), "% win rate)</li>",
      "<li><strong>Difference:</strong> ", 
      round(strongest$home_win_pct - weakest$home_win_pct, 1), " percentage points</li>",
      "</ul>",
      
      "<p><strong>Scoring Patterns:</strong></p>",
      "<ul>",
      "<li>Home teams average: ", round(overall$avg_home_points, 1), " points</li>",
      "<li>Away teams average: ", round(overall$avg_away_points, 1), " points</li>",
      "<li>Average margin: ", round(overall$avg_score_diff, 1), " points in favor of home teams</li>",
      "</ul>",
      
      "<p><strong>Conclusion:</strong> ",
      if(overall$home_win_pct > 55) {
        "There is <strong>strong evidence</strong> of home field advantage in college football, 
        especially when controlling for team rankings."
      } else if(overall$home_win_pct > 50) {
        "There is <strong>moderate evidence</strong> of home field advantage."
      } else {
        "There is <strong>limited evidence</strong> of home field advantage with current filters."
      },
      "</p>",
      "</div>"
    ))
  })
  
  # ========== DATA EXPLORER TAB ==========
  output$raw_data_table <- renderDT({
    datatable(
      cfb_scores %>%
        select(season, week, home, away, score_home, score_away, 
               conf_home, time_et, rank_home, rank_away) %>%
        head(18909),
      options = list(
        pageLength = 20,
        scrollX = TRUE,
        dom = 'Bfrtip'
      ),
      rownames = FALSE
    )
  })
}

# ====================================================
# 4. RUN THE COMPLETE APP
# ====================================================
shinyApp(ui = ui, server = server)

