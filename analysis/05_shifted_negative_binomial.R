# 국내 화학사고 인명피해 연구
# 05. 직접 인명피해 규모의 이동 음이항 모형

# 필요한 패키지 -------------------------------------------------------------
library(readr)
library(dplyr)

# 자료 불러오기와 분석변수 생성 ---------------------------------------------
output_dir <- "outputs/r_validation"
dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)

source("analysis/model_data.R", local = TRUE, encoding = "UTF-8")
positive_accidents <- read_model_data() |>
  filter(direct_casualties > 0) |>
  droplevels() |>
  mutate(
    # 피해가 발생한 사건은 최소 1명이므로 첫 피해자를 빼서 0 이상으로 이동
    excess_casualties = direct_casualties - 1
  )

# 모형식 ---------------------------------------------------------------------
count_formula <- excess_casualties ~
  cause + accident_type + season + time_band +
  region_analysis + weekend + year_centered

# 비교모형: 이동 포아송 ------------------------------------------------------
shifted_poisson <- glm(
  count_formula,
  data = positive_accidents,
  family = poisson(link = "log")
)

# 본모형: 이동 음이항 NB2 ----------------------------------------------------
shifted_nb <- MASS::glm.nb(
  count_formula,
  data = positive_accidents,
  control = glm.control(maxit = 200, epsilon = 1e-10)
)

# 계수 결과표 ----------------------------------------------------------------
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

nb_coefficients <- coef(summary(shifted_nb))
raw_terms <- rownames(nb_coefficients)

nb_results <- tibble(
  term = raw_terms,
  variable = unname(term_labels[raw_terms]),
  coefficient = nb_coefficients[, "Estimate"],
  standard_error = nb_coefficients[, "Std. Error"],
  excess_irr = exp(coefficient),
  ci_lower = exp(coefficient - qnorm(0.975) * standard_error),
  ci_upper = exp(coefficient + qnorm(0.975) * standard_error),
  p_value_wald = nb_coefficients[, "Pr(>|z|)"]
)

# 포아송과 음이항의 적합도 비교 ---------------------------------------------
poisson_loglik <- as.numeric(logLik(shifted_poisson))
nb_loglik <- as.numeric(logLik(shifted_nb))
likelihood_ratio <- 2 * (nb_loglik - poisson_loglik)

# 포아송은 음이항의 alpha=0 경계에 있으므로 0.5를 적용한 경계보정 p값
boundary_p_value <- 0.5 * pchisq(
  likelihood_ratio,
  df = 1,
  lower.tail = FALSE
)

model_comparison <- tibble(
  model = c("이동 포아송(Y-1)", "이동 음이항(Y-1)"),
  log_likelihood = c(poisson_loglik, nb_loglik),
  aic = c(AIC(shifted_poisson), AIC(shifted_nb)),
  bic = c(BIC(shifted_poisson), BIC(shifted_nb)),
  alpha = c(0, 1 / shifted_nb$theta)
)

diagnostics <- tibble(
  positive_sample_size = nrow(positive_accidents),
  one_casualty_events = sum(positive_accidents$excess_casualties == 0),
  excess_mean = mean(positive_accidents$excess_casualties),
  excess_variance = var(positive_accidents$excess_casualties),
  excess_variance_mean_ratio =
    var(positive_accidents$excess_casualties) /
    mean(positive_accidents$excess_casualties),
  theta = shifted_nb$theta,
  alpha = 1 / shifted_nb$theta,
  likelihood_ratio_vs_poisson = likelihood_ratio,
  boundary_adjusted_p_value = boundary_p_value,
  model_converged = shifted_nb$converged
)

# 결과 저장 -----------------------------------------------------------------
write_csv(
  nb_results,
  file.path(output_dir, "05_shifted_nb_results.csv")
)

write_csv(
  model_comparison,
  file.path(output_dir, "05_count_model_comparison.csv")
)

write_csv(
  diagnostics,
  file.path(output_dir, "05_shifted_nb_diagnostics.csv")
)

# 화면 출력 -----------------------------------------------------------------
cat("\n[분석대상]\n")
cat("직접 인명피해가 1명 이상인 374건만 분석합니다.\n")
cat("자연재해 9건은 모두 무피해이므로 규모 단계 표본에는 없습니다.\n")
cat("종속변수는 직접 인명피해에서 첫 피해자 1명을 뺀 추가 피해자 수입니다.\n")

cat("\n[표 1] 이동 음이항 모형 결과\n")
print(nb_results, n = Inf, width = Inf)

cat("\n[표 2] 포아송과 음이항 적합도 비교\n")
print(model_comparison, n = Inf, width = Inf)

cat("\n[표 3] 규모모형 진단\n")
print(diagnostics, n = Inf, width = Inf)

cat("\n확인 완료: 직접 인명피해 규모의 이동 음이항 모형을 추정했습니다.\n")
