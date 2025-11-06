library(jsonlite)
library(ggplot2)
library(dplyr)
library(gridExtra)

# JSON 데이터를 기반으로 경기 통계를 추출하는 함수
extract_match_data <- function(events_file_path) {
  events_data <- fromJSON(events_file_path)
  
  # 결과를 저장할 리스트 초기화
  teams <- list()
  
  # 각 이벤트 처리
  for (i in 1:nrow(events_data)) {
    event <- events_data[i, ]  # drop = TRUE로 벡터 형태로 가져오기
    
    # 'team' 항목에서 팀 이름 추출
    if (!is.null(event$team)) {
      team_name <- event$team$name
    }
    
    # 팀 통계 초기화 (팀 이름이 없으면 새로 만듦)
    if (!team_name %in% names(teams)) {
      teams[[team_name]] <- list(
        shots = 0,
        on_target = 0,
        fouls = 0,
        yellow_cards = 0,
        red_cards = 0,
        offsides = 0,
        corners = 0,
        passes = 0,
        pass_success = 0,
        pass_success_rate = 0
      )
    }
    
    # 이벤트 종류 추출
    event_type <- event$type$name
    
    # "Shot"인 경우
    if (event_type == "Shot") {
      teams[[team_name]]$shots <- teams[[team_name]]$shots + 1
      outcome <- event$shot$outcome$name
      if (outcome %in% c("Goal", "Saved", "Post")) {
        teams[[team_name]]$on_target <- teams[[team_name]]$on_target + 1
      }
    } 
    
    # "Pass"인 경우
    else if (event_type == "Pass") {
      teams[[team_name]]$passes <- teams[[team_name]]$passes + 1
      # 패스 성공 여부 확인
      if (is.null(event$pass$outcome)) {
        teams[[team_name]]$pass_success <- teams[[team_name]]$pass_success + 1
      } 
      
      # "Pass Offside" 확인
      outcome_name <- tryCatch(event$pass$outcome$name, error = function(e) NA)
      if (!is.na(outcome_name) && outcome_name == "Pass Offside") {
        teams[[team_name]]$offsides <- teams[[team_name]]$offsides + 1
      }
      
      # "Corner" 확인
      type_name <- tryCatch(event$pass$type$name, error = function(e) NA)
      if (!is.na(type_name) && type_name == "Corner") {
        teams[[team_name]]$corners <- teams[[team_name]]$corners + 1
      }
    }
    
    # "Foul Committed" 또는 "Bad Behaviour"인 경우
    else if (event_type %in% c("Foul Committed", "Bad Behaviour")) {
      teams[[team_name]]$fouls <- teams[[team_name]]$fouls + 1
      
      # 카드 정보 추출
      card_type1 <- if (!is.null(event$foul_committed$card)) {
        event$foul_committed$card$name
      } else {
        NA
      }
      
      card_type2 <- if (!is.null(event$bad_behaviour$card)) {
        event$bad_behaviour$card$name
      } else {
        NA
      }
      
      # Yellow Card 체크
      if (!is.na(card_type1) && card_type1 == "Yellow Card" || 
          !is.na(card_type2) && card_type2 == "Yellow Card") {
        teams[[team_name]]$yellow_cards <- teams[[team_name]]$yellow_cards + 1
      }
      
      # Red Card 체크
      if (!is.na(card_type1) && card_type1 %in% c("Red Card", "Second Yellow") || 
          !is.na(card_type2) && card_type2 %in% c("Red Card", "Second Yellow")) {
        teams[[team_name]]$red_cards <- teams[[team_name]]$red_cards + 1
      }
    } 
  }
  
  # 패스 성공률 계산
  for (team in names(teams)) {
    if (teams[[team]]$passes > 0) {
      teams[[team]]$pass_success_rate <- round((teams[[team]]$pass_success / teams[[team]]$passes) * 100, 2)
    }
  }
  
  return(list(teams = teams, team_names = unique(names(teams))))
}

# 파일 경로 설정
events_file_path <- "C:/Users/user/local/GitHub/open-data/data/events/3773457.json"
match_data <- extract_match_data(events_file_path)

# 결과 확인

# JSON 데이터를 기반으로 팀별 볼 점유율을 계산하는 함수
calculate_possession <- function(events_file_path) {
  event <- fromJSON(events_file_path)
  
  team_possession <- list()
  total_duration <- 0
  
  for (i in 1:nrow(event)) {
    
    # 점유 팀과 지속 시간 가져오기 (내부 데이터 프레임 접근)
    possession_team <- event$possession_team$name[i]
    
    # duration 값이 NA일 경우 0으로 처리
    duration <- ifelse(!is.na(event$duration[i]), event$duration[i], 0)
    
    # 총 지속 시간 갱신
    total_duration <- total_duration + duration
    
    # 팀 점유 시간 갱신
    if (is.null(team_possession[[possession_team]])) {
      team_possession[[possession_team]] <- 0
    }
    # 지속 시간을 더해줌
    team_possession[[possession_team]] <- team_possession[[possession_team]] + duration
  }
  
  # 점유율 계산
  possession_percentages <- sapply(team_possession, function(time) (time / total_duration) * 100)
  
  return(list(possession_percentages = possession_percentages, total_duration_minutes = total_duration / 60))
}

# 경기 통계를 표로 출력하는 함수
create_match_table <- function(data, team_names, possession_data) {
  rows <- data.frame(
    Category = c("Shots", "On Target", "Possession", "Passes", "Pass Accuracy", "Foul", 
                 "Yellow Card", "Red Card", "Offside", "Corners"),
    Team1 = c(data[[team_names[1]]]$shots, data[[team_names[1]]]$on_target, 
              paste0(round(possession_data$possession_percentages[team_names[1]], 2), "%"), 
              data[[team_names[1]]]$passes, 
              paste0(data[[team_names[1]]]$pass_success_rate, "%"),
              data[[team_names[1]]]$fouls, data[[team_names[1]]]$yellow_cards, 
              data[[team_names[1]]]$red_cards, data[[team_names[1]]]$offsides, 
              data[[team_names[1]]]$corners),
    Team2 = c(data[[team_names[2]]]$shots, data[[team_names[2]]]$on_target, 
              paste0(round(possession_data$possession_percentages[team_names[2]], 2), "%"), 
              data[[team_names[2]]]$passes, 
              paste0(data[[team_names[2]]]$pass_success_rate, "%"),
              data[[team_names[2]]]$fouls, data[[team_names[2]]]$yellow_cards, 
              data[[team_names[2]]]$red_cards, data[[team_names[2]]]$offsides, 
              data[[team_names[2]]]$corners)
  )
  
  # 표 출력
  grid.table(rows)
}

# 파일 경로
events_file_path <- "C:/Users/user/local/GitHub/open-data/data/events/3773457.json"

# 데이터 추출
match_data <- extract_match_data(events_file_path)
team_names <- match_data$team_names

# 점유율 계산
possession_data <- calculate_possession(events_file_path)

# 표 생성 및 출력
create_match_table(match_data$teams, team_names, possession_data)