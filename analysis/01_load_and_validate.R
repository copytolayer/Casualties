# 국내 화학사고 인명피해 연구
# 01. 분석자료 불러오기와 기본 검증

# 필요한 패키지 -------------------------------------------------------------
library(readr)
library(dplyr)

# 경로 설정 -----------------------------------------------------------------
data_path <- "outputs/chemical_accidents_analysis.csv"
output_dir <- "outputs/r_validation"
dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)

# 자료 불러오기 -------------------------------------------------------------
accidents <- read_csv(
  data_path,
  show_col_types = FALSE,
  locale = locale(encoding = "UTF-8")
) |>
  mutate(accident_date = as.Date(accident_date))

# 핵심 검증표 작성 -----------------------------------------------------------
validation <- tibble(
  item = c(
    "사건 수",
    "변수 수",
    "최초 사고일",
    "최종 사고일",
    "직접 인명피해 0명 사건",
    "직접 인명피해 양수 사건",
    "전체 인명피해 0명 사건",
    "전체 인명피해 양수 사건",
    "직접 인명피해 결측 사건",
    "전체 인명피해 결측 사건"
  ),
  value = c(
    nrow(accidents),
    ncol(accidents),
    format(min(accidents$accident_date, na.rm = TRUE)),
    format(max(accidents$accident_date, na.rm = TRUE)),
    sum(accidents$direct_casualties == 0, na.rm = TRUE),
    sum(accidents$direct_casualties > 0, na.rm = TRUE),
    sum(accidents$total_casualties == 0, na.rm = TRUE),
    sum(accidents$total_casualties > 0, na.rm = TRUE),
    sum(is.na(accidents$direct_casualties)),
    sum(is.na(accidents$total_casualties))
  )
)

# 예상값과 일치하는지 자동 확인 ---------------------------------------------
stopifnot(
  nrow(accidents) == 1026,
  ncol(accidents) == 35,
  min(accidents$accident_date, na.rm = TRUE) == as.Date("2014-01-08"),
  max(accidents$accident_date, na.rm = TRUE) == as.Date("2025-04-28"),
  sum(accidents$direct_casualties == 0, na.rm = TRUE) == 652,
  sum(accidents$direct_casualties > 0, na.rm = TRUE) == 374,
  sum(accidents$total_casualties == 0, na.rm = TRUE) == 606,
  sum(accidents$total_casualties > 0, na.rm = TRUE) == 420,
  sum(is.na(accidents$direct_casualties)) == 0,
  sum(is.na(accidents$total_casualties)) == 0
)

# 결과 저장 및 화면 출력 ----------------------------------------------------
write_csv(
  validation,
  file.path(output_dir, "01_data_validation.csv")
)

print(validation, n = Inf)
cat("\n검증 완료: R에서 분석자료를 정확히 불러왔습니다.\n")
