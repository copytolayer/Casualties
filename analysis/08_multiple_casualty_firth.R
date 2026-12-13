# 국내 화학사고 인명피해 연구
# 08. 피해 발생사건에서 2명 이상 피해 여부의 Firth 로짓 보조검증

# 필요한 패키지 -------------------------------------------------------------
library(readr)
library(dplyr)
library(logistf)

# 자료 불러오기와 분석변수 생성 ---------------------------------------------
output_dir <- "outputs/r_validation"
dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)

source("analysis/model_data.R", local = TRUE, encoding = "UTF-8")
positive_accidents <- read_model_data() |>
  filter(direct_casualties > 0) |>
  droplevels() |>
  mutate(
    multiple_casualty = as.integer(direct_casualties >= 2)
  )

stopifnot(
  nrow(positive_accidents) == 374,
  sum(positive_accidents$multiple_casualty == 0) == 233,
  sum(positive_accidents$multiple_casualty == 1) == 141
)

# 사고유형별 1명·2명 이상 분포 ----------------------------------------------
type_distribution <- positive_accidents |>
  group_by(accident_type) |>
  summarise(
    positive_events = n(),
    one_casualty_events = sum(multiple_casualty == 0),
    multiple_casualty_events = sum(multiple_casualty == 1),
    multiple_casualty_rate = mean(multiple_casualty == 1),
    .groups = "drop"
  )

# Firth 로짓 보조모형 --------------------------------------------------------
multiple_formula <- multiple_casualty ~
  cause + accident_type + season + time_band +
  region_analysis + weekend + year_centered

multiple_model <- logistf(
  multiple_formula,
  data = positive_accidents,
  pl = FALSE
)

# 결과표 ---------------------------------------------------------------------
term_labels <- c(
  "(Intercept)" = "상수",
  "cause시설 결함" = "사고원인: 시설 결함",
  "cause운송차량" = "사고원인: 운송차량",
  "accident_type폭발" = "사고유형: 폭발",
  "accident_type화재" = "사고유형: 화재",
  "accident_type기타" = "사고유형: 기타",
  "season여름" = "계절: 여름",
  "season가을" = "계절: 가을",
  "season겨울" = "계절: 겨울",
  "time_band심야(00-05)" = "시간대: 심야(00-05)",
  "time_band오후(12-17)" = "시간대: 오후(12-17)",
  "time_band저녁(18-23)" = "시간대: 저녁(18-23)",
  "time_band시간결측" = "시간대: 시간결측",
  "region_analysis충청권" = "권역: 충청권",
  "region_analysis호남권" = "권역: 호남권",
  "region_analysis영남권" = "권역: 영남권",
  "region_analysis강원·제주권" = "권역: 강원·제주권",
  "weekend" = "주말",
  "year_centered" = "발생연도(2019=0)"
)

raw_terms <- names(coef(multiple_model))

multiple_results <- tibble(
  term = raw_terms,
  variable = unname(term_labels[raw_terms]),
  coefficient = unname(coef(multiple_model)),
  standard_error = sqrt(diag(multiple_model$var)),
  odds_ratio = exp(coefficient),
  ci_lower = exp(multiple_model$ci.lower),
  ci_upper = exp(multiple_model$ci.upper),
  p_value = multiple_model$prob
)

# 모형 진단 -----------------------------------------------------------------
observed <- positive_accidents$multiple_casualty
predicted <- multiple_model$predict
n_positive <- sum(observed == 1)
n_zero <- sum(observed == 0)

auc <- (
  sum(rank(predicted, ties.method = "average")[observed == 1]) -
    n_positive * (n_positive + 1) / 2
) / (n_positive * n_zero)

diagnostics <- tibble(
  sample_size = nrow(positive_accidents),
  one_casualty_events = n_zero,
  multiple_casualty_events = n_positive,
  observed_multiple_rate = mean(observed),
  mean_predicted_probability = mean(predicted),
  auc = auc,
  brier_score = mean((observed - predicted)^2),
  iterations = multiple_model$iter[1],
  maximum_absolute_score = unname(
    multiple_model$conv["max abs score"]
  )
)

# 결과 저장 -----------------------------------------------------------------
write_csv(
  type_distribution,
  file.path(output_dir, "08_multiple_casualty_by_type.csv")
)

write_csv(
  multiple_results,
  file.path(output_dir, "08_multiple_casualty_firth_results.csv")
)

write_csv(
  diagnostics,
  file.path(output_dir, "08_multiple_casualty_diagnostics.csv")
)

# 화면 출력 -----------------------------------------------------------------
cat("\n[분석대상]\n")
cat("직접 인명피해 발생사건: 374건\n")
cat("1명 피해: 233건, 2명 이상 피해: 141건\n")

cat("\n[표 1] 사고유형별 1명·2명 이상 피해 분포\n")
print(type_distribution, n = Inf, width = Inf)

cat("\n[표 2] 2명 이상 피해 여부 Firth 로짓 결과\n")
print(multiple_results, n = Inf, width = Inf)

cat("\n[표 3] 보조모형 진단\n")
print(diagnostics, n = Inf, width = Inf)

cat("\n확인 완료: 2명 이상 직접 인명피해의 Firth 로짓 보조검증을 마쳤습니다.\n")
