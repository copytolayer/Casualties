# 국내 화학사고 인명피해 연구
# 07. 사고유형별 조정예측

# 필요한 패키지 -------------------------------------------------------------
library(readr)
library(dplyr)
library(logistf)

# 자료 불러오기와 공통 변수 생성 --------------------------------------------
output_dir <- "outputs/r_validation"
dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)

source("analysis/model_data.R", local = TRUE, encoding = "UTF-8")
accidents <- read_model_data()

# 1단계 Firth 로짓 ----------------------------------------------------------
occurrence_formula <- direct_any ~
  cause + accident_type + season + time_band +
  region_analysis + weekend + year_centered

occurrence_model <- logistf(
  occurrence_formula,
  data = accidents,
  pl = FALSE
)

# 2단계 이동 음이항 ----------------------------------------------------------
positive_accidents <- accidents |>
  filter(direct_casualties > 0) |>
  droplevels() |>
  mutate(excess_casualties = direct_casualties - 1)

count_formula <- excess_casualties ~
  cause + accident_type + season + time_band +
  region_analysis + weekend + year_centered

count_model <- MASS::glm.nb(
  count_formula,
  data = positive_accidents,
  control = glm.control(maxit = 200, epsilon = 1e-10)
)

# 조정예측의 목표 모집단 -----------------------------------------------------
# 자연재해 9건은 모두 직접 피해자 0명여서 규모모형 계수를 추정할 수 없으므로,
# 두 단계를 결합한 사고유형 비교에서는 자연재해를 제외한 1,017건을 표준화한다.
target_occurrence <- accidents |>
  filter(cause != "자연재해")

target_count <- target_occurrence |>
  mutate(
    cause = factor(
      as.character(cause),
      levels = levels(positive_accidents$cause)
    )
  )

# 사고유형 한 수준에 대한 평균 조정예측과 델타방법 신뢰구간 ------------------
predict_one_type <- function(type_level, include = rep(TRUE, nrow(target_occurrence))) {
  occurrence_scenario <- target_occurrence[include, ]
  occurrence_scenario$accident_type <- factor(
    type_level,
    levels = levels(accidents$accident_type)
  )

  count_scenario <- target_count[include, ]
  count_scenario$accident_type <- factor(
    type_level,
    levels = levels(positive_accidents$accident_type)
  )

  occurrence_matrix <- model.matrix(
    occurrence_formula,
    data = occurrence_scenario
  )
  count_matrix <- model.matrix(
    delete.response(terms(count_model)),
    data = count_scenario
  )

  occurrence_probability <- as.vector(plogis(
    occurrence_matrix %*% coef(occurrence_model)
  ))
  expected_excess <- as.vector(exp(
    count_matrix %*% coef(count_model)
  ))
  conditional_count <- 1 + expected_excess
  unconditional_count <- occurrence_probability * conditional_count

  # 평균 조정 발생확률의 델타방법 표준오차
  occurrence_gradient <- colMeans(
    occurrence_matrix *
      (occurrence_probability * (1 - occurrence_probability))
  )
  occurrence_se <- sqrt(as.numeric(
    t(occurrence_gradient) %*%
      occurrence_model$var %*%
      occurrence_gradient
  ))

  # 발생 시 평균 기대인원의 델타방법 표준오차
  count_gradient <- colMeans(count_matrix * expected_excess)
  count_se <- sqrt(as.numeric(
    t(count_gradient) %*%
      vcov(count_model) %*%
      count_gradient
  ))

  # 두 단계 결합 기대인원의 델타방법 근사 표준오차
  combined_occurrence_gradient <- colMeans(
    occurrence_matrix *
      (
        conditional_count *
          occurrence_probability *
          (1 - occurrence_probability)
      )
  )
  combined_count_gradient <- colMeans(
    count_matrix *
      (occurrence_probability * expected_excess)
  )
  combined_variance <- as.numeric(
    t(combined_occurrence_gradient) %*%
      occurrence_model$var %*%
      combined_occurrence_gradient
  ) + as.numeric(
    t(combined_count_gradient) %*%
      vcov(count_model) %*%
      combined_count_gradient
  )
  combined_se <- sqrt(combined_variance)

  z <- qnorm(0.975)

  tibble(
    accident_type = type_level,
    standardization_sample = nrow(occurrence_scenario),
    adjusted_probability = mean(occurrence_probability),
    probability_ci_lower = pmax(
      0,
      adjusted_probability - z * occurrence_se
    ),
    probability_ci_upper = pmin(
      1,
      adjusted_probability + z * occurrence_se
    ),
    adjusted_conditional_count = mean(conditional_count),
    conditional_ci_lower = pmax(
      1,
      adjusted_conditional_count - z * count_se
    ),
    conditional_ci_upper = adjusted_conditional_count + z * count_se,
    adjusted_unconditional_count = mean(unconditional_count),
    unconditional_ci_lower = pmax(
      0,
      adjusted_unconditional_count - z * combined_se
    ),
    unconditional_ci_upper = adjusted_unconditional_count + z * combined_se
  )
}

adjusted_predictions <- bind_rows(lapply(
  levels(accidents$accident_type),
  predict_one_type
)) |>
  mutate(
    accident_type = factor(
      accident_type,
      levels = c("누출", "폭발", "화재", "기타")
    )
  )

# 결과 저장 -----------------------------------------------------------------
write_csv(
  adjusted_predictions,
  file.path(output_dir, "07_adjusted_predictions_by_type.csv")
)

# 표준화 대상만 달리한다. 추정된 회귀계수는 그대로 유지한다.
include <- target_occurrence$cause != "운송차량"
stopifnot(nrow(target_occurrence) == 1017, sum(include) == 833,
          !any(!include & target_occurrence$accident_type == "폭발"))
restricted <- bind_rows(lapply(
  levels(accidents$accident_type), predict_one_type, include = include
))
stopifnot(all(round(restricted$adjusted_unconditional_count, 2) ==
                c(0.81, 2.13, 1.44, 1.24)))
write_csv(restricted, file.path(output_dir, "07_excluding_transport_target.csv"))
print(adjusted_predictions, n = Inf, width = Inf)
