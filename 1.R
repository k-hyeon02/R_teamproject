# 필요한 라이브러리 로드
library(jsonlite)
library(dplyr)
library(ggplot2)
library(progress)    # 진행 바 패키지

# 폴더 경로 설정
folder_path_laliga <- "C:/CODING/python/Infophy_TeamProject/Laliga_10_21"
folder_path_events <- "C:/Users/user/local/GitHub/open-data/data/events"

# 경기 결과를 로드하는 함수 정의
load_match_results <- function(folder_path_laliga) {
  # 폴더 내 모든 JSON 파일 목록 가져오기
  json_files <- list.files(folder_path_laliga, pattern = '\\.json$', full.names = TRUE)
  
  # match_results 리스트 초기화
  match_results <- list()
  
  # 각 JSON 파일을 읽어 match_id, 승리팀, 패배팀 추출
  for (file in json_files) {
    # JSON 파일 읽기 (에러 핸들링 추가)
    json_data <- tryCatch({
      fromJSON(file)
    }, error = function(e) {
      cat(sprintf("Error reading %s: %s\n", file, e$message))
      return(NULL)
    })
    
    # JSON 데이터가 NULL인 경우 건너뜀
    if (is.null(json_data)) next
    
    # JSON 데이터가 데이터프레임인지 리스트인지 확인
    if (is.data.frame(json_data)) {
      num_matches <- nrow(json_data)
    } else if (is.list(json_data)) {
      num_matches <- length(json_data)
    } else {
      next  # 예상치 못한 형식일 경우 건너뜀
    }
    
    # 각 경기에서 승리팀과 패배팀 추출
    for (i in 1:num_matches) {
      if (is.data.frame(json_data)) {
        match <- json_data[i, , drop = TRUE]
      } else {
        match <- json_data[[i]]
      }
      
      # 승리팀과 패배팀 결정
      if (match$home_score > match$away_score) {
        winner <- "Home"
        loser <- "Away"
      } else if (match$away_score > match$home_score) {
        winner <- "Away"
        loser <- "Home"
      } else {
        next  # 무승부인 경우 건너뜀
      }
      
      # match_id와 승리팀, 패배팀 저장
      match_results <- append(match_results, list(
        list(
          "match_id" = as.character(match$match_id), 
          "winner" = winner, 
          "loser" = loser
        )
      ))
    }
  }
  
  # 결과 반환
  return(match_results)
}

# 경기 결과 로드
match_results <- load_match_results(folder_path_laliga)

# 경기 이벤트 데이터를 추출하는 함수 정의
extract_match_data <- function(event_data) {
  # 결과를 저장할 리스트 초기화
  teams <- list()
  
  # 이벤트 데이터가 데이터프레임인지 리스트인지 확인
  if (!is.data.frame(event_data)) {
    event_data <- as.data.frame(event_data)
  }
  
  # 각 이벤트 처리
  for (i in 1:nrow(event_data)) {
    event <- event_data[i, , drop = TRUE]  # 벡터 형태로 가져오기
    
    # 'team' 항목에서 팀 이름 추출
    if (!is.null(event$team)) {
      team_name <- event$team$name
    } else {
      next  # 팀 정보가 없는 이벤트는 건너뜀
    }
    
    # 팀 통계 초기화 (팀 이름이 없으면 새로 만듦)
    if (!team_name %in% names(teams)) {
      teams[[team_name]] <- list(
        shots = 0,
        on_target = 0,
        passes = 0,
        pass_success = 0,
        pass_success_rate = 0,
        possession = 0  # 볼 소유 시간 추가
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
    }
    
    # "Possession"인 경우 (가정: 각 Possession 이벤트가 1초 지속)
    else if (event_type == "Possession") {
      teams[[team_name]]$possession <- teams[[team_name]]$possession + 1
    }
  }
  
  # 패스 성공률 계산
  for (team in names(teams)) {
    if (teams[[team]]$passes > 0) {
      teams[[team]]$pass_success_rate <- round((teams[[team]]$pass_success / teams[[team]]$passes) * 100, 2)
    } else {
      teams[[team]]$pass_success_rate <- NA  # 패스가 없을 경우 NA로 설정
    }
  }
  
  return(list(teams = teams, team_names = unique(names(teams))))
}

# 데이터 분석 함수 정의
analyze_data <- function(match_results, folder_path_events, stat_type) {
  # 리스트 초기화
  winning_stats <- vector("list", length(match_results))
  losing_stats <- vector("list", length(match_results))
  
  total_matches <- length(match_results)
  
  # 진행 바 초기화
  pb <- progress_bar$new(
    format = "  작업 진행 [:bar] :percent eta: :eta",
    total = total_matches,
    clear = FALSE,
    width = 60
  )
  on.exit(pb$terminate())
  
  # 각 경기 순회
  for (i in seq_along(match_results)) {
    match <- match_results[[i]]
    
    match_id <- as.character(match$match_id)
    event_file <- file.path(folder_path_events, paste0(match_id, ".json"))
    
    # 이벤트 파일 존재 여부 확인
    if (!file.exists(event_file)) {
      cat(sprintf("Warning: %s 에 대한 경기 파일이 존재하지 않습니다.\n", match_id))
      winning_stats[[i]] <- NA
      losing_stats[[i]] <- NA
      pb$tick()
      next
    }
    
    # 이벤트 데이터 읽기 (에러 핸들링 추가)
    event_data <- tryCatch({
      fromJSON(event_file)
    }, error = function(e) {
      cat(sprintf("Error reading %s: %s\n", event_file, e$message))
      return(NULL)
    })
    
    # 이벤트 데이터가 NULL인 경우 건너뜀
    if (is.null(event_data)) {
      winning_stats[[i]] <- NA
      losing_stats[[i]] <- NA
      pb$tick()
      next
    }
    
    # 경기 데이터에서 팀별 통계 추출
    teams_and_stats <- extract_match_data(event_data)
    teams <- teams_and_stats$teams
    team_names <- teams_and_stats$team_names
    
    # 팀 이름이 2개가 아닌 경우 경고 출력 및 NA 할당
    if (length(team_names) != 2) {
      cat(sprintf("Warning: %s 경기에서 두 팀의 정보가 정확하지 않습니다.\n", match_id))
      winning_stats[[i]] <- NA
      losing_stats[[i]] <- NA
      pb$tick()
      next
    }
    
    # 승리팀과 패배팀 결정
    if (match$winner == "Home") {
      winner_team <- team_names[1]
      loser_team <- team_names[2]
    } else {
      winner_team <- team_names[2]
      loser_team <- team_names[1]
    }
    
    # 승리팀과 패배팀의 stat_type 정보 추출
    winning_stat <- ifelse(!is.null(teams[[winner_team]][[stat_type]]), 
                           teams[[winner_team]][[stat_type]], NA)
    losing_stat <- ifelse(!is.null(teams[[loser_team]][[stat_type]]), 
                          teams[[loser_team]][[stat_type]], NA)
    
    winning_stats[[i]] <- winning_stat
    losing_stats[[i]] <- losing_stat
    
    # 진행 바 업데이트
    pb$tick()
  }
  
  # 리스트를 벡터로 변환하고 NA 제거
  winning_stats <- unlist(winning_stats)
  losing_stats <- unlist(losing_stats)
  
  # NA 제거
  valid_indices <- !is.na(winning_stats) & !is.na(losing_stats)
  winning_stats <- winning_stats[valid_indices]
  losing_stats <- losing_stats[valid_indices]
  
  # 결과 반환
  return(list(winning_stats = winning_stats, losing_stats = losing_stats))
}

# 분석 수행 함수 정의
perform_analysis <- function(winning_stats, losing_stats, title, xlabel) {
  # 유효한 데이터 포인트 수 출력
  cat(sprintf("승리팀 데이터 포인트 수: %d\n", sum(!is.na(winning_stats))))
  cat(sprintf("패배팀 데이터 포인트 수: %d\n", sum(!is.na(losing_stats))))
  
  # t-검정 수행
  test_result <- tryCatch({
    t.test(winning_stats, losing_stats)
  }, error = function(e) {
    cat(sprintf("t-test error: %s\n", e$message))
    return(NULL)
  })
  
  if (is.null(test_result)) {
    cat("t-test를 수행할 수 없습니다.\n")
    return(NULL)
  }
  
  # t-검정 결과 출력
  cat(sprintf("t-statistic: %.4f, p-value: %.4f\n", test_result$statistic, test_result$p.value))
  
  # 유의미한 차이 여부 출력
  if (!is.nan(test_result$p.value)) {
    if (test_result$p.value < 0.05) {
      cat("유의미한 차이가 존재합니다.\n")
    } else {
      cat("유의미한 차이가 존재하지 않습니다.\n")
    }
  } else {
    cat("t-test 결과가 유효하지 않습니다 (NaN).\n")
  }
  
  # 평균과 표준편차 계산
  win_mean <- mean(winning_stats, na.rm = TRUE)
  win_sd <- sd(winning_stats, na.rm = TRUE)
  lose_mean <- mean(losing_stats, na.rm = TRUE)
  lose_sd <- sd(losing_stats, na.rm = TRUE)
  
  # 평균과 표준편차 출력
  cat(sprintf("승리팀 평균: %.2f, 표준편차: %.2f\n", win_mean, win_sd))
  cat(sprintf("패배팀 평균: %.2f, 표준편차: %.2f\n", lose_mean, lose_sd))
  
  # 데이터 프레임 생성 (ggplot2 사용을 위해)
  df <- data.frame(
    stats = c(winning_stats, losing_stats),
    team = rep(c("Winning Team", "Losing Team"), times = c(length(winning_stats), length(losing_stats)))
  )
  
  # 유효한 데이터만 필터링
  df <- df %>% filter(!is.na(stats))
  
  # 데이터가 충분한지 확인
  if (nrow(df) < 2) {
    cat("데이터 포인트가 부족하여 그래프를 생성할 수 없습니다.\n")
    return(NULL)
  }
  
  # ggplot을 이용한 시각화
  p <- ggplot(df, aes(x = stats, fill = team)) +
    geom_histogram(aes(y = ..density..), alpha = 0.5, position = 'identity', bins = 15) +
    geom_density(alpha = 0.2) +
    labs(title = title, x = xlabel, y = "Density") +
    theme_minimal() +
    scale_fill_manual(values = c("Winning Team" = "blue", "Losing Team" = "red")) +
    theme(legend.title = element_blank(),
          plot.title = element_text(size = 16, face = "bold", hjust = 0.5)) +
    guides(fill = guide_legend(override.aes = list(alpha = 1)))
  
  # 정규 분포 곡선을 조건부로 추가
  if (win_sd > 0 && lose_sd > 0) {
    p <- p +
      stat_function(fun = dnorm, args = list(mean = win_mean, sd = win_sd), color = "blue", size = 1, inherit.aes = FALSE) +
      stat_function(fun = dnorm, args = list(mean = lose_mean, sd = lose_sd), color = "red", size = 1, inherit.aes = FALSE)
  } else {
    cat("표준편차가 0이거나 유효하지 않으므로 정규 분포 곡선을 그리지 않습니다.\n")
  }
  
  # 그래프 출력
  print(p)
}

# 분석을 위한 통계 타입 목록 설정
stat_types <- c("shots", "passes", "pass_success_rate", "possession")

# 각 통계 타입에 대해 분석 및 시각화 수행
for (stat in stat_types) {
  cat(sprintf("\n--- 분석 중: %s ---\n", stat))
  
  # 분석 함수 호출
  result <- analyze_data(match_results, folder_path_events, stat)
  
  # 결과가 NULL인 경우 다음 통계로 건너뜀
  if (is.null(result$winning_stats) || is.null(result$losing_stats)) {
    cat("해당 통계에 대한 분석을 건너뜁니다.\n")
    next
  }
  
  # 데이터 포인트 수 출력
  cat(sprintf("승리팀 유효 데이터: %d\n", sum(!is.na(result$winning_stats))))
  cat(sprintf("패배팀 유효 데이터: %d\n", sum(!is.na(result$losing_stats))))
  
  # 데이터 내용 출력 (첫 5개 샘플)
  cat("승리팀 데이터 샘플:", head(result$winning_stats, 5), "\n")
  cat("패배팀 데이터 샘플:", head(result$losing_stats, 5), "\n")
  
  # 유효한 데이터가 충분한지 확인
  if (sum(!is.na(result$winning_stats)) < 2 || sum(!is.na(result$losing_stats)) < 2) {
    cat("유효한 데이터 포인트가 부족하여 분석을 건너뜁니다.\n")
    next
  }
  
  # 그래프 제목과 x축 레이블 설정
  graph_title <- switch(stat,
                        "shots" = "Comparison of Winning and Losing Teams' Shots",
                        "passes" = "Comparison of Winning and Losing Teams' Passes",
                        "pass_success_rate" = "Comparison of Winning and Losing Teams' Pass Success Rate",
                        "possession" = "Comparison of Winning and Losing Teams' Possession")
  
  x_axis_label <- switch(stat,
                         "shots" = "Number of Shots",
                         "passes" = "Number of Passes",
                         "pass_success_rate" = "Pass Success Rate (%)",
                         "possession" = "Possession Time (seconds)")
  
  # perform_analysis 함수 호출
  perform_analysis(result$winning_stats, result$losing_stats, graph_title, x_axis_label)
}
