# 국내 화학사고 인명피해 연구
# 04. 직접 인명피해 발생 여부의 Firth 로짓 분석

# 필요한 패키지 -------------------------------------------------------------
library(readr)
library(dplyr)
library(logistf)

# 자료 불러오기와 분석변수 생성 ---------------------------------------------
output_dir <- "outputs/r_validation"
dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)

source("analysis/model_data.R", local = TRUE, encoding = "UTF-8")
accidents <- read_model_data()

# 모형식 ---------------------------------------------------------------------
firth_formula <- direct_any ~
  cause + accident_type + season + time_band +
  region_analysis + weekend + year_centered

# Firth 편향감소 로짓 추정 ---------------------------------------------------
# pl = FALSE는 기존 검증분석과 동일하게 Wald 신뢰구간과 p값을 계산한다.
firth_model <- logistf(
  firth_formula,
  data = accidents,
  pl = FALSE
)

# 결과표 ---------------------------------------------------------------------
term_labels <- c(
  "(Intercept)" = "상수",
  "cause시설 결함" = "사고원인: 시설 결함",
  "cause운송차량" = "사고원인: 운송차량",
  "cause자연재해" = "사고원인: 자연재해",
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

raw_terms <- names(coef(firth_model))

firth_results <- tibble(
  term = raw_terms,
  variable = unname(term_labels[raw_terms]),
  coefficient = unname(coef(firth_model)),
  standard_error = sqrt(diag(firth_model$var)),
  odds_ratio = exp(coefficient),
  ci_lower = exp(firth_model$ci.lower),
  ci_upper = exp(firth_model$ci.upper),
  p_value = firth_model$prob
)

# 판별력·보정 및 다중공선성 진단 --------------------------------------------
observed <- accidents$direct_any
predicted <- firth_model$predict
n_positive <- sum(observed == 1)
n_zero <- sum(observed == 0)

# 순위합을 이용한 AUC 계산
auc <- (
  sum(rank(predicted, ties.method = "average")[observed == 1]) -
    n_positive * (n_positive + 1) / 2
) / (n_positive * n_zero)

brier_score <- mean((observed - predicted)^2)

design_matrix <- model.matrix(firth_formula, data = accidents)[, -1, drop = FALSE]

vif_values <- vapply(
  seq_len(ncol(design_matrix)),
  function(j) {
    remaining <- design_matrix[, -j, drop = FALSE]
    r_squared <- summary(lm(design_matrix[, j] ~ remaining))$r.squared
    1 / (1 - r_squared)
  },
  numeric(1)
)

vif_table <- tibble(
  term = colnames(design_matrix),
  vif = vif_values
) |>
  arrange(desc(vif))

diagnostics <- tibble(
  sample_size = nrow(accidents),
  positive_events = n_positive,
  observed_positive_rate = mean(observed),
  mean_predicted_probability = mean(predicted),
  auc = auc,
  brier_score = brier_score,
  maximum_vif = max(vif_values),
  iterations = firth_model$iter[1],
  maximum_absolute_score = unname(firth_model$conv["max abs score"])
)

# 결과 저장 -----------------------------------------------------------------
write_csv(
  firth_results,
  file.path(output_dir, "04_firth_logit_results.csv")
)

write_csv(
  diagnostics,
  file.path(output_dir, "04_firth_logit_diagnostics.csv")
)

write_csv(
  vif_table,
  file.path(output_dir, "04_vif_diagnostics.csv")
)

# 화면 출력 -----------------------------------------------------------------
cat("\n[기준범주]\n")
cat(
  "사고원인=안전기준 미준수, 사고유형=누출, 계절=봄, ",
  "시간대=오전(06-11), 권역=수도권, 요일=평일\n",
  sep = ""
)
cat("발생연도는 2019년을 0으로 중심화했습니다.\n")

cat("\n[표 1] Firth 로짓 결과\n")
print(firth_results, n = Inf, width = Inf)

cat("\n[표 2] 모형 진단\n")
print(diagnostics, n = Inf, width = Inf)

cat("\n[표 3] VIF 상위 5개\n")
print(slice_head(vif_table, n = 5), n = Inf)

cat("\n확인 완료: 직접 인명피해 발생 여부의 Firth 로짓을 추정했습니다.\n")
