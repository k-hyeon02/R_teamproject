# 라이브러리 로드
library(ggplot2)
library(jsonlite)
library(dplyr)
library(ggforce)

# 축구 필드 그리기 함수
draw_soccer_field <- function(side, field_dimen = c(120, 80)) {
  field_length <- field_dimen[1]
  field_width <- field_dimen[2]
  
  p <- ggplot() +
    # 필드 외곽선
    geom_rect(aes(xmin = 0, xmax = field_length, 
                  ymin = 0, ymax = field_width), 
              , color = "black") +
    
    # Home Away 진영표시
    {if (side == "home") {
      list(
        geom_rect(aes(xmin = 0, xmax = field_length / 2, ymin = 0, ymax = field_width),
                  fill = "lightblue", alpha = 0.2, color = NA),
        geom_rect(aes(xmin = field_length / 2, xmax = field_length, ymin = 0, ymax = field_width),
                  fill = "lightcoral", alpha = 0.2, color = NA)
      )
    } else if (side == "away") {
      list(
        geom_rect(aes(xmin = field_length / 2, xmax = field_length, ymin = 0, ymax = field_width),
                  fill = "lightblue", alpha = 0.2, color = NA),
        geom_rect(aes(xmin = 0, xmax = field_length / 2, ymin = 0, ymax = field_width),
                  fill = "lightcoral", alpha = 0.2, color = NA)
      )
    }} +
    
    # Center line
    geom_segment(aes(x = field_length / 2, y = 0, 
                     xend = field_length / 2, yend = field_width), color = "black") +
    
    # Center circle
    geom_circle(aes(x0 = field_length / 2, y0 = field_width / 2, r = 9.15), 
                color = "black", fill = NA) +
    
    # Center spot
    geom_point(aes(x = field_length / 2, y = field_width / 2), color = "black", size = 2) +
    
    # Penalty areas
    geom_rect(aes(xmin = 0, xmax = 16.5, ymin = (field_width - 40.3) / 2, 
                  ymax = (field_width + 40.3) / 2), color = "black", fill = NA) +
    geom_rect(aes(xmin = field_length - 16.5, xmax = field_length, 
                  ymin = (field_width - 40.3) / 2, ymax = (field_width + 40.3) / 2), 
              color = "black", fill = NA) +
    
    # Goalkeeper areas
    geom_rect(aes(xmin = 0, xmax = 5.5, ymin = (field_width - 18.32) / 2, 
                  ymax = (field_width + 18.32) / 2), color = "black", fill = NA) +
    geom_rect(aes(xmin = field_length - 5.5, xmax = field_length, 
                  ymin = (field_width - 18.32) / 2, ymax = (field_width + 18.32) / 2), 
              color = "black", fill = NA) +
    
    # Goal post
    geom_segment(aes(x = 0, y = (field_width - 7.32) / 2, 
                     xend = -2, yend = (field_width - 7.32) / 2), color = "black") +
    geom_segment(aes(x = 0, y = (field_width + 7.32) / 2, 
                     xend = -2, yend = (field_width + 7.32) / 2), color = "black") +
    geom_segment(aes(x = field_length, y = (field_width - 7.32) / 2, 
                     xend = field_length + 2, yend = (field_width - 7.32) / 2), color = "black") +
    geom_segment(aes(x = field_length, y = (field_width + 7.32) / 2, 
                     xend = field_length + 2, yend = (field_width + 7.32) / 2), color = "black") +
    
    # Set aspect ratio and limits
    coord_fixed(xlim = c(-5, field_length + 5), ylim = c(-5, field_width + 5)) +
    
    theme_void()
  
  return(p)
}

# shot map
draw_shot_map <- function(events_file_path, lineup_file_path, side = "home") {
  # 데이터 로드
  events_data <- fromJSON(events_file_path)
  lineup_data <- fromJSON(lineup_file_path)
  
  # 팀과 선발 명단 확인
  if (side == "home") {
    lineup_info <- lineup_data[1, ]
  } else if (side == "away") {
    lineup_info <- lineup_data[2, ]
  } else {
    stop("Invalid side. Choose 'home' or 'away'.")
  }
  
  side_team <- lineup_info$team_name
  
  # 슛 위치, 결과, 카테고리 추출
  team_shots <- events_data %>%
    filter(type$name == "Shot" & team$name == side_team)
  
  shot_locations <- team_shots$location
  shot_outcomes <- team_shots$shot$outcome$name
  
  shot_categories <- sapply(shot_outcomes, function(outcome) {
    if (outcome == "Goal") {
      return("Goal")
    } else if (outcome %in% c("Saved", "Post")) {
      return("On Target")
    } else {
      return("Off Target")
    }
  })
  
  # plot 위해 데이터프레임 생성
  shots_df <- data.frame(
    x = sapply(shot_locations, function(loc) loc[1]),
    y = sapply(shot_locations, function(loc) loc[2]),
    category = shot_categories
  )
  
  # 축구 필드
  field_plot <- draw_soccer_field(side)
  
  # 슛 카테고리 별로 색 지정
  category_colors <- c("Goal" = "green", "On Target" = "blue", "Off Target" = "red")
  
  # 슛 표시
  shot_plot <- field_plot +
    geom_point(data = shots_df, aes(x = x, y = y, color = category), 
               size = 4, alpha = 0.7) +
    scale_color_manual(values = category_colors, name = "Shot Outcome") +
    ggtitle(paste(side, "Team Shot Map:", side_team)) +
    theme(
      plot.title = element_text(hjust = 0.5, size = 16, face = "bold"),
      legend.position = "bottom"
    )
  
  print(shot_plot)
}

draw_shot_map(
  events_file_path = "C:/Users/user/local/GitHub/open-data/data/events/3773457.json",
  lineup_file_path = "C:/Users/user/local/GitHub/open-data/data/lineups/3773457.json",
  side = "home"
)

draw_shot_map(
  events_file_path = "C:/Users/user/local/GitHub/open-data/data/events/3773457.json",
  lineup_file_path = "C:/Users/user/local/GitHub/open-data/data/lineups/3773457.json",
  side = "away"
)
