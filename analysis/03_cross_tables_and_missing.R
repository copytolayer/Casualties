# 국내 화학사고 인명피해 연구
# 03. 사고 특성별 교차분포와 결측치 점검

# 필요한 패키지 -------------------------------------------------------------
library(readr)
library(dplyr)

# 자료 불러오기 -------------------------------------------------------------
data_path <- "outputs/chemical_accidents_analysis.csv"
output_dir <- "outputs/r_validation"
dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)

accidents <- read_csv(data_path, show_col_types = FALSE)

# 범주별 사건 빈도와 인명피해 교차표를 만드는 함수 ---------------------------
make_cross_table <- function(data, group_variable, dimension_name) {
  data |>
    mutate(category = as.character(.data[[group_variable]])) |>
    group_by(category) |>
    summarise(
      total_events = n(),
      direct_zero_events = sum(direct_casualties == 0),
      direct_positive_events = sum(direct_casualties > 0),
      direct_positive_rate = mean(direct_casualties > 0),
      direct_casualties_sum = sum(direct_casualties),
      direct_mean_all_events = mean(direct_casualties),
      direct_mean_positive_events = if (
        any(direct_casualties > 0)
      ) mean(direct_casualties[direct_casualties > 0]) else NA_real_,
      direct_max = max(direct_casualties),
      total_positive_events = sum(total_casualties > 0),
      total_positive_rate = mean(total_casualties > 0),
      .groups = "drop"
    ) |>
    mutate(
      dimension = dimension_name,
      dataset_percent = 100 * total_events / nrow(data),
      .before = 1
    )
}

# 사고원인·사고유형·연도·시간대별 교차표 ------------------------------------
cause_table <- make_cross_table(accidents, "cause", "사고원인") |>
  arrange(desc(total_events))

type_table <- make_cross_table(accidents, "accident_type", "사고유형") |>
  arrange(desc(total_events))

year_table <- make_cross_table(accidents, "year", "연도") |>
  arrange(as.integer(category)) |>
  mutate(
    period_note = if_else(category == "2025", "1~4월 부분연도", "완전연도")
  )

time_table <- make_cross_table(accidents, "time_band", "시간대") |>
  mutate(
    category = factor(
      category,
      levels = c(
        "심야(00-05)", "오전(06-11)", "오후(12-17)",
        "저녁(18-23)", "시간결측"
      )
    )
  ) |>
  arrange(category) |>
  mutate(category = as.character(category))

cross_tables <- bind_rows(
  cause_table,
  type_table,
  year_table,
  time_table
)

# 전체 변수의 실제 결측치 점검 ----------------------------------------------
count_missing <- function(x) {
  if (is.character(x)) {
    sum(is.na(x) | trimws(x) == "")
  } else {
    sum(is.na(x))
  }
}

missing_audit <- tibble(
  variable = names(accidents),
  missing_count = vapply(accidents, count_missing, integer(1))
) |>
  mutate(
    missing_rate = missing_count / nrow(accidents),
    complete_count = nrow(accidents) - missing_count
  ) |>
  arrange(desc(missing_count), variable)

# 핵심 분석변수에서는 시간 미상 150건을 별도로 표시 ---------------------------
key_missing_audit <- tibble(
  variable = c("cause", "accident_type", "year", "time_band"),
  variable_label = c("사고원인", "사고유형", "연도", "시간대"),
  analysis_missing_count = c(
    sum(is.na(accidents$cause)),
    sum(is.na(accidents$accident_type)),
    sum(is.na(accidents$year)),
    sum(accidents$time_missing_flag == 1)
  ),
  analysis_missing_rate = analysis_missing_count / nrow(accidents),
  note = c(
    "결측 없음",
    "결측 없음",
    "결측 없음",
    "원자료의 소방접수시간이 없는 사건을 '시간결측' 범주로 유지"
  )
)

# 결과 저장 -----------------------------------------------------------------
write_csv(
  cross_tables,
  file.path(output_dir, "03_cross_distributions.csv")
)

write_csv(
  missing_audit,
  file.path(output_dir, "03_missing_audit_all_variables.csv")
)

write_csv(
  key_missing_audit,
  file.path(output_dir, "03_key_variable_missing.csv")
)

# 화면 출력 -----------------------------------------------------------------
cat("\n[표 1] 사고원인별 빈도와 직접 인명피해\n")
print(cause_table, n = Inf, width = Inf)

cat("\n[표 2] 사고유형별 빈도와 직접 인명피해\n")
print(type_table, n = Inf, width = Inf)

cat("\n[표 3] 연도별 빈도와 직접 인명피해\n")
print(year_table, n = Inf, width = Inf)

cat("\n[표 4] 시간대별 빈도와 직접 인명피해\n")
print(time_table, n = Inf, width = Inf)

cat("\n[표 5] 핵심 분석변수 결측 점검\n")
print(key_missing_audit, n = Inf, width = Inf)

cat("\n[표 6] 실제 결측치가 있는 전체 변수\n")
print(filter(missing_audit, missing_count > 0), n = Inf, width = Inf)

cat("\n확인 완료: 사고 특성별 교차분포와 결측치를 점검했습니다.\n")

# 연구의 한계: 소방접수시간 결측률의 시기별 차이
missing_by_period <- accidents |>
  mutate(period = if_else(year <= 2022, "2014-2022", "2023-2025.04")) |>
  group_by(period) |>
  summarise(n = n(), missing = sum(time_missing_flag), rate = missing / n, .groups = "drop") |>
  arrange(period)
stopifnot(all(missing_by_period$n == c(744, 282)),
          all(missing_by_period$missing == c(39, 111)))
write_csv(missing_by_period, file.path(output_dir, "03_missing_time_by_period.csv"))
