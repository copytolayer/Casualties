# 국내 화학사고 인명피해 연구
# 02. 인명피해 기술통계와 양수 사건의 빈도분포

# 필요한 패키지 -------------------------------------------------------------
library(readr)
library(dplyr)

# 자료 불러오기 -------------------------------------------------------------
data_path <- "outputs/chemical_accidents_analysis.csv"
output_dir <- "outputs/r_validation"
dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)

accidents <- read_csv(data_path, show_col_types = FALSE)

# 직접·전체 인명피해 기술통계 -----------------------------------------------
summarize_casualties <- function(x, outcome_name) {
  positive_x <- x[x > 0]

  tibble(
    outcome = outcome_name,
    total_events = length(x),
    zero_events = sum(x == 0),
    positive_events = sum(x > 0),
    positive_rate = mean(x > 0),
    all_mean = mean(x),
    all_variance = var(x),
    all_max = max(x),
    positive_mean = mean(positive_x),
    positive_variance = var(positive_x),
    positive_max = max(positive_x),
    positive_variance_mean_ratio = var(positive_x) / mean(positive_x)
  )
}

casualty_summary <- bind_rows(
  summarize_casualties(accidents$direct_casualties, "직접 인명피해"),
  summarize_casualties(accidents$total_casualties, "전체 인명피해")
)

# 양수 사건에서 피해 인원수별 빈도 ------------------------------------------
direct_distribution <- accidents |>
  filter(direct_casualties > 0) |>
  count(casualty_count = direct_casualties, name = "events") |>
  mutate(
    outcome = "직접 인명피해",
    percent_of_positive_events = 100 * events / sum(events)
  ) |>
  dplyr::select(outcome, casualty_count, events, percent_of_positive_events)

total_distribution <- accidents |>
  filter(total_casualties > 0) |>
  count(casualty_count = total_casualties, name = "events") |>
  mutate(
    outcome = "전체 인명피해",
    percent_of_positive_events = 100 * events / sum(events)
  ) |>
  dplyr::select(outcome, casualty_count, events, percent_of_positive_events)

positive_distribution <- bind_rows(
  direct_distribution,
  total_distribution
)

# 결과 저장 -----------------------------------------------------------------
write_csv(
  casualty_summary,
  file.path(output_dir, "02_casualty_descriptives.csv")
)

write_csv(
  positive_distribution,
  file.path(output_dir, "02_positive_count_distribution.csv")
)

# 화면 출력 -----------------------------------------------------------------
cat("\n[표 1] 인명피해 기술통계\n")
print(casualty_summary, n = Inf, width = Inf)

cat("\n[표 2] 직접 인명피해 양수 사건의 인원수별 분포\n")
print(direct_distribution, n = Inf)

cat("\n[표 3] 전체 인명피해 양수 사건의 인원수별 분포\n")
print(total_distribution, n = Inf)

cat("\n확인 완료: 인명피해 기술통계와 양수 사건의 분포를 계산했습니다.\n")
