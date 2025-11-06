#%%
required_packages <- c("jsonlite", "dplyr", "purrr", "stringr", 
                       "ggplot2", "tidyr", "broom", "readr", 
                       "stats", "forcats", "car")

install.packages(required_packages)
lapply(required_packages, library, character.only = TRUE)
#%%
getwd()
setwd("C:/Users/insung/Desktop/5-1/R프로그래밍/")

# 폴더 경로 설정
matches_folder_path <- "C:/Users/insung/Desktop/5-1/R프로그래밍/data/matches"
events_folder_path <- "C:/Users/insung/Desktop/5-1/R프로그래밍/기말프로젝트/events"
lineups_folder_path <- "C:/Users/insung/Desktop/5-1/R프로그래밍/기말프로젝트/lineups"


# 1. matches 폴더내 라리가 경기 데이터프레임 생성
match_json_files <- list.files(matches_folder_path, pattern = "\\.json$", full.names = TRUE)

matches_info_list <- lapply(match_json_files, function(f) {
  data <- fromJSON(f, flatten = TRUE)
  if(is.data.frame(data)) {
    return(data)
  } else if(is.list(data)){
    return(bind_rows(data))
  } else {
    return(NULL)
  }
})

matches_df <- bind_rows(matches_info_list)
# La Liga 경기만 필터
laliga_matches_df <- matches_df %>% 
  filter(competition.competition_name == "La Liga")

# 전체 경기 수
total_laliga_matches <- nrow(laliga_matches_df)
cat("La Liga 전체 경기 수:", total_laliga_matches, "\n")

# 승리/패배 정보 파악
laliga_matches_df <- laliga_matches_df %>%
  mutate(
    Result = case_when(
      home_score > away_score ~ "Home Win",
      home_score < away_score ~ "Away Win",
      TRUE ~ "Draw"
    )
  )

# 승패 경기만 필터 (무승부 제외)
laliga_played_no_draw <- laliga_matches_df %>% 
  filter(Result %in% c("Home Win", "Away Win"))

# 승리 팀, 패배 팀 컬럼 추가
laliga_played_no_draw <- laliga_played_no_draw %>%
  mutate(
    winner_team = ifelse(Result == "Home Win", `home_team.home_team_name`, `away_team.away_team_name`),
    loser_team = ifelse(Result == "Home Win", `away_team.away_team_name`, `home_team.home_team_name`)
  )

# 이벤트 파일 목록 가져오기
event_files <- list.files(events_folder_path, pattern = "\\.json$", full.names = TRUE)

# La Liga 경기의 match_id 리스트
laliga_match_ids <- laliga_matches_df$match_id

# La Liga 경기와 매칭되는 이벤트 파일 필터
laliga_event_files <- event_files[basename(event_files) %in% paste0(laliga_match_ids, ".json")]

cat("La Liga 이벤트 파일 수:", length(laliga_event_files), "\n")


######################## Define Function ########################
#################################################################

#%%
assign_zone <- function(x_coordinate, direction, field_length = 120) {
  ifelse(direction == 1,
         ifelse(x_coordinate <= field_length / 3, "Defensive",
                ifelse(x_coordinate <= (2 * field_length / 3), "Midfield", "Attacking")),
         ifelse(x_coordinate >= (2 * field_length / 3), "Defensive",
                ifelse(x_coordinate >= (field_length / 3), "Midfield", "Attacking")))
}

# 패스 이벤트 처리 함수
process_pass_events <- function(events, home_team, away_team, direction_home = 1, direction_away = -1) {
  ev_df <- as_tibble(events)
  
  if("location" %in% names(ev_df) && is.list(ev_df$location)) {
    ev_df <- ev_df %>%
      unnest_wider(location, names_sep = "_") %>%
      rename(x = location_1, y = location_2)
  }
  
  pass_events <- ev_df %>%
    filter(type.name == "Pass", !is.na(x), !is.na(y))
  
  pass_events <- pass_events %>%
    mutate(
      direction = case_when(
        possession_team.name == home_team ~ direction_home,
        possession_team.name == away_team ~ direction_away,
        TRUE ~ NA_real_
      )
    ) %>%
    filter(!is.na(direction)) %>%
    # 벡터화된 assign_zone 사용
    mutate(zone = assign_zone(x, direction, field_length = 120))
  
  home_first <- pass_events %>% filter(possession_team.name == home_team, period == 1)
  home_second <- pass_events %>% filter(possession_team.name == home_team, period == 2)
  away_first <- pass_events %>% filter(possession_team.name == away_team, period == 1)
  away_second <- pass_events %>% filter(possession_team.name == away_team, period == 2)
  
  return(list(home_first = home_first, home_second = home_second, away_first = away_first, away_second = away_second))
}

calculate_spatial_possession <- function(home_df, away_df){
  zones <- c("Defensive", "Midfield", "Attacking")
  home_counts <- sapply(zones, function(z) sum(home_df$zone == z))
  away_counts <- sapply(zones, function(z) sum(away_df$zone == z))
  
  home_total <- sum(home_counts)
  away_total <- sum(away_counts)
  
  tibble(
    Zone = zones,
    Home = home_counts,
    Away = away_counts,
    Home_Perc = if(home_total > 0) (home_counts / home_total)*100 else 0,
    Away_Perc = if(away_total > 0) (away_counts / away_total)*100 else 0
  )
}


################################## Main Code ##################################
###############################################################################
#%%
# 모든 승패 경기에 대해 점유율 계산 및 기록
possession_records <- list()
error_files <- c()

for(i in seq_len(nrow(laliga_played_no_draw))) {
  match_info <- laliga_played_no_draw[i,]
  
  target_match_id <- match_info$match_id
  home_team <- match_info$`home_team.home_team_name`
  away_team <- match_info$`away_team.away_team_name`
  winner <- match_info$winner_team
  loser <- match_info$loser_team
  
  file_name <- paste0(target_match_id, ".json")
  file_path <- file.path(events_folder_path, file_name)
  
  if(!file.exists(file_path)) {
    error_files <- c(error_files, file_name)
    next
  }
  
  events <- fromJSON(file_path, flatten = TRUE)
  if(!is.data.frame(events)) {
    events <- bind_rows(events)
  }
  
  # direction 설정 (예: 홈좌->우, 어웨이 우->좌)
  direction_home <- 1
  direction_away <- -1
  
  pass_data <- process_pass_events(events, home_team, away_team, direction_home, direction_away)
  
  combined_home <- bind_rows(pass_data$home_first, pass_data$home_second)
  combined_away <- bind_rows(pass_data$away_first, pass_data$away_second)
  
  spatial_df <- calculate_spatial_possession(combined_home, combined_away)
  
  # 승리팀과 패배팀을 기준으로 구역별 점유율 측정 (승리팀/패배팀 시각으로 재구성)
  # Home_Perc는 홈팀 관점, Home팀이 승리팀이면 winner가 Home팀임
  # 승리팀/패배팀 중 어떤 팀이 홈인지 어웨이인지 체크
  
  winner_is_home <- ifelse(winner == home_team, TRUE, FALSE)
  
  # winner 관점의 소유율 (winner perc, loser perc) 구하기
  spatial_df <- spatial_df %>%
    mutate(
      Winner_Perc = if(winner_is_home) Home_Perc else Away_Perc,
      Loser_Perc = if(winner_is_home) Away_Perc else Home_Perc
    )
  
  possession_record <- spatial_df %>%
    select(Zone, Winner_Perc, Loser_Perc) %>%
    pivot_wider(names_from = Zone, values_from = c(Winner_Perc, Loser_Perc))
  
  possession_record <- possession_record %>% 
    mutate(match_id = target_match_id, winner_team = winner, loser_team = loser)
  
  possession_records[[length(possession_records)+1]] <- possession_record
}

possession_df <- bind_rows(possession_records)
possession_df
#%%
if(length(error_files) > 0) {
  cat("다음 파일에서 오류 발생:\n", error_files, "\n")
}

head(possession_df)
#%%

# 통계 검정
# 승리팀 vs 패배팀의 구역별 점유율 비교
# Zone: Defensive, Midfield, Attacking
zones <- c("Defensive","Midfield","Attacking")

# 승리팀/패배팀 퍼센트 컬럼명: Winner_Perc_Defensive, Loser_Perc_Defensive 등
perform_statistical_tests <- function(df, zones) {
  results <- list()
  
  for(z in zones) {
    winner_col <- paste0("Winner_Perc_", z)
    loser_col <- paste0("Loser_Perc_", z)
    
    winner_data <- df[[winner_col]]
    loser_data <- df[[loser_col]]

    
    # 정규성 검정 (Shapiro-Wilk)
    # 주의: 표본 수가 매우 작으면 정규성 검정 결과 해석이 어려울 수 있음
    # 여기서는 일단 p>0.05를 정규성 가정
    shapiro_winner <- shapiro.test(winner_data)
    shapiro_loser <- shapiro.test(loser_data)
    
    normal_winner <- (shapiro_winner$p.value > 0.05)
    normal_loser <- (shapiro_loser$p.value > 0.05)
    
    # 등분산성 검정 (Levene 테스트)
    # 두 집단 모두 정규분포를 만족해야 등분산성 검정을 의미 있게 해석 가능
    if(normal_winner && normal_loser) {
      print("두 그룹 모두 정규성을 만족하여 등분산성 체크를 진행합니다.. ")
      # 두 그룹 모두 정규성을 만족하는 경우에만 등분산성 체크
      levene_res <- leveneTest(y = c(winner_data, loser_data), 
                               group = rep(c("Winner","Loser"), 
                                           c(length(winner_data), length(loser_data))))
      equal_var <- (levene_res$`Pr(>F)`[1] > 0.05)
    } else {
      equal_var <- FALSE # 정규성 불만족 시 등분산성 검정 결과는 무의미
    }
    
    # 검정 선택
    if(normal_winner && normal_loser) {
      # 모두 정규분포 가정 가능
      if(equal_var) {
        print("등분산 가정 O   Student's t-test 진행..")
        test_res <- t.test(winner_data, loser_data, var.equal = TRUE)
        test_type <- "Independent T-Test (equal var)"
      } else {
        print("등분산 가정 X   Welch t-test 진행..")
        test_res <- t.test(winner_data, loser_data, var.equal = FALSE)
        test_type <- "Welch T-Test"
      }
    } else {
      print("비정규성을 보여   Mann-Whitney U 진행..")
      test_res <- wilcox.test(winner_data, loser_data, paired = FALSE, alternative = "two.sided")
      test_type <- "Mann-Whitney U"
    }
    
    results[[length(results)+1]] <- tibble(
      Zone = z,
      Test = test_type,
      Statistic = test_res$statistic,
      p_value = test_res$p.value
    )
  }
  
  results_df <- bind_rows(results)
  if(nrow(results_df) > 0) {
    # Bonferroni 보정
    results_df <- results_df %>%
      mutate(Corrected_p = p.adjust(p_value, method = "bonferroni")) %>%
      mutate(Significant = Corrected_p < 0.05)
  }
  
  return(results_df)
}


# shapiro.test()를 통해 승리팀, 패배팀 각각의 점유율 데이터 정규성 검사.
# 정규성을 만족하면 car::leveneTest()로 등분산성 검사.
# 정규성+등분산성 모두 만족 시 일반 t-test, 정규성만 만족하고 등분산성 불만족 시 Welch t-test.
# 정규성을 둘 중 하나라도 만족 못하면 Mann-Whitney U 검정 사용.
# 마지막으로 Bonferroni 보정 적용.

stat_results <- perform_statistical_tests(possession_df, zones)
cat("\n통계 검정 결과:\n")
print(stat_results)

#%%
# 승리팀 vs 패배팀 구역별 점유율 박스 플롯
plot_list <- list()  
for(z in zones){
  winner_col <- paste0("Winner_Perc_", z)
  loser_col <- paste0("Loser_Perc_", z)
  
  plot_df <- possession_df %>%
    select(match_id, winner_team, loser_team, !!winner_col, !!loser_col) %>%
    pivot_longer(cols = c(!!winner_col, !!loser_col), names_to = "Type", values_to = "Perc") %>%
    mutate(Type = ifelse(str_detect(Type, "Winner"), "Winner", "Loser"))
  
  p <- ggplot(plot_df, aes(x = Type, y = Perc)) +
    geom_boxplot() +
    geom_jitter(width = 0.2, alpha = 0.5) +
    labs(title = paste(z, "Zone Possession Percentage: Winner vs Loser"), 
         y = "Possession Percentage", x = "Team Type") +
    theme_minimal()
  
  print(p)
  plot_list[[z]] <- recordPlot()  # 플롯 기록 저장
}

# 저장된 플롯 확인
plot_list[[zones[1]]]  
plot_list[[zones[2]]]
plot_list[[zones[3]]]
