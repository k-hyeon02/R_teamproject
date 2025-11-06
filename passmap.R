# 필요한 라이브러리 로드
library(ggplot2)
library(jsonlite)
library(dplyr)
library(ggforce)
library(tidyr)
library(ggplot2)

# 축구장 레이아웃 그리는 함수
draw_pitch <- function(field_length = 120, field_width = 80) {
  ggplot() +
    # 필드 배경
    geom_rect(aes(xmin=0, xmax=field_length, ymin=0, ymax=field_width), 
              fill="palegreen3") +
    # 중앙선
    geom_segment(aes(x=field_length/2, xend=field_length/2, y=0, yend=field_width)) +
    # 센터 서클 (반지름 10)
    annotate("path",
             x=field_length/2 + 10*cos(seq(0,2*pi,length.out=100)),
             y=field_width/2 + 10*sin(seq(0,2*pi,length.out=100)),
             color="black") +
    # 왼쪽 페널티 박스
    geom_rect(aes(xmin=0, xmax=18, ymin=(field_width/2)-20.15, ymax=(field_width/2)+20.15),
              fill=NA, color="black") +
    # 왼쪽 골박스
    geom_rect(aes(xmin=0, xmax=6, ymin=(field_width/2)-9.16, ymax=(field_width/2)+9.16),
              fill=NA, color="black") +
    # 왼쪽 골대
    geom_segment(aes(x=0, xend=0, y=(field_width/2)-3.66, yend=(field_width/2)+3.66), 
                 color="black", size=1.2) +
    # 오른쪽 페널티 박스
    geom_rect(aes(xmin=field_length-18, xmax=field_length, ymin=(field_width/2)-20.15, ymax=(field_width/2)+20.15),
              fill=NA, color="black") +
    # 오른쪽 골박스
    geom_rect(aes(xmin=field_length-6, xmax=field_length, ymin=(field_width/2)-9.16, ymax=(field_width/2)+9.16),
              fill=NA, color="black") +
    # 오른쪽 골대
    geom_segment(aes(x=field_length, xend=field_length, y=(field_width/2)-3.66, yend=(field_width/2)+3.66), 
                 color="black", size=1.2) +
    # 왼쪽 코너
    geom_point(aes(x=0, y=0), color="black", size=3) +
    # 오른쪽 코너
    geom_point(aes(x=field_length, y=0), color="black", size=3) +
    # 오른쪽 상단 코너
    geom_point(aes(x=field_length, y=field_width), color="black", size=3) +
    # 왼쪽 상단 코너
    geom_point(aes(x=0, y=field_width), color="black", size=3) +
    # 네모 필드 테두리
    coord_fixed(ratio = 1) +
    theme_void()
}

# 패스 네트워크 그리기 함수
draw_pass_network <- function(events_file_path, lineup_file_path, side) {
  # 데이터 로드
  events_data <- fromJSON(events_file_path)
  lineup_data <- fromJSON(lineup_file_path)
  
  # 팀과 선발 명단 확인
  if (side == "home") {
    lineup_info <- lineup_data[1, ]
  } else if (side == "away") {
    lineup_info <- lineup_data[2, ]
  } else {
    stop("잘못된 사이드입니다. 'home' 또는 'away'를 선택하세요.")
  }
  
  team_name <- lineup_info$team_name
  lineup <- as.data.frame(lineup_info$lineup)
  
  starting_players <- c()
  
  # 선발 명단 (Starting XI) 추출
  for(i in 1:nrow(lineup)) {
    player <- lineup[i, ]
    
    start_reason <- player$positions[[1]]$start_reason
      
    # start_reason이 NULL이 아니고, "Starting XI"이 포함되어 있는지 확인 
    if("Starting XI" %in% start_reason) {
        starting_players <- c(starting_players, player$player_name)
    }
  }
  
  # 선택된 팀과 선수의 패스 필터링
  team_passes <- events_data %>%
    filter(type$name == "Pass") 
  
  # 각 선수의 패스 위치 수집
  player_positions <- team_passes %>%
    filter(player$name %in% starting_players) %>%
    mutate(
      # pass$recipient$name에 접근하여 NULL이 있는 경우 대체
      passer = player$name,
      start_x = sapply(location, function(x) x[[1]]),
      start_y = sapply(location, function(x) x[[2]]),
      recipient_name = ifelse(sapply(pass$recipient$name, is.null), "X", pass$recipient$name),
      end_x = sapply(pass$end_location, function(x) x[[1]]),
      end_y = sapply(pass$end_location, function(x) x[[2]])
    ) %>%
    select(passer, start_x, start_y, recipient_name, end_x, end_y)
  
  # 패스 카운트 계산
  pass_counter <- team_passes %>%
    mutate(
      passer = player$name,
      # pass$recipient$name에 접근하여 NULL이 있는 경우 대체
      recipient_name = ifelse(sapply(pass$recipient$name, is.null), "X", pass$recipient$name)
    ) %>%
    filter(passer %in% starting_players, recipient_name %in% starting_players) %>%
    count(passer, recipient_name)
  
  # 선수별 평균 위치 계산
  average_positions <- player_positions %>%
    group_by(passer) %>%
    summarise(
      avg_x = mean(c(start_x, end_x), na.rm = TRUE),
      avg_y = mean(c(start_y, end_y), na.rm = TRUE)
    )
  
  # 각 선수의 총 패스 수 계산 (보낸 패스 + 받은 패스)
  pass_counts_sent <- pass_counter %>%
    group_by(passer) %>%
    summarise(sent = sum(n))
  
  pass_counts_received <- pass_counter %>%
    group_by(recipient_name) %>%
    summarise(received = sum(n))
  
  pass_counts <- full_join(pass_counts_sent, pass_counts_received, 
                           by = c("passer" = "recipient_name")) %>%
    replace_na(list(sent = 0, received = 0)) %>%
    mutate(total = sent + received) %>%
    rename(player = passer)
  
  # 축구 필드 그리기
  field_plot <- draw_pitch()
  
  # 패스 연결선 그리기
  pass_lines <- pass_counter %>%
    left_join(average_positions, by = c("passer" = "passer")) %>%
    rename(passer_x = avg_x, passer_y = avg_y, count = n) %>%
    left_join(average_positions, by = c("recipient_name" = "passer")) %>%
    rename(recipient_x = avg_x, recipient_y = avg_y)
  
  # 필드에 패스 연결선 추가
  field_plot <- field_plot +
    geom_segment(data = pass_lines, 
                 aes(x = passer_x, y = passer_y, xend = recipient_x, yend = recipient_y, 
                     linewidth = count),  
                 color = "blue", alpha = 0.5) +
    scale_size(range = c(0.5, 2), name = "패스 수")
  
  pass_counts <- pass_counts %>%
    left_join(average_positions, by = c("player" = "passer"))
  
  # 선수 위치와 이름 표시
  field_plot <- field_plot +
    # 선수 위치 표시
    geom_point(data = average_positions, aes(x = avg_x, y = avg_y), 
               color = "red", size = 3, stroke = 1, shape = 21, fill = "yellow") +
    
    # 선수 이름 표시
    geom_text(data = average_positions, aes(x = avg_x, y = avg_y + 2, label = passer), 
              size = 3, hjust = 0.5, vjust = 0) +
    
    # 패스 수에 따른 노드 크기 조절
    geom_point(data = pass_counts, 
               aes(x = avg_x, y = avg_y, size = total),  # match 사용하지 않음
               color = "black", alpha = 0.5) +
    scale_size_continuous(range = c(3, 10), name = "총 패스 수") 
  
  # 최종 그래프 설정
  field_plot <- field_plot +
    ggtitle(paste(team_name, "Pass Network (Starting Xi)")) +
    theme(
      plot.title = element_text(hjust = 0.5, size = 16, face = "bold"),
      legend.position = "bottom"
    )
  
  # 플롯 출력
  print(field_plot)
}

draw_pass_network(
  events_file_path = "C:/Users/user/local/GitHub/open-data/data/events/3773457.json",
  lineup_file_path = "C:/Users/user/local/GitHub/open-data/data/lineups/3773457.json",
  side = "home"
)

draw_pass_network(
  events_file_path = "C:/Users/user/local/GitHub/open-data/data/events/3773457.json",
  lineup_file_path = "C:/Users/user/local/GitHub/open-data/data/lineups/3773457.json",
  side = "away"
)