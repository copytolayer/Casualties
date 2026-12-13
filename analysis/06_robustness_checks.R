# 국내 화학사고 인명피해 연구
# 06. 발생·규모 모형의 강건성 분석

# 필요한 패키지 -------------------------------------------------------------
library(readr)
library(dplyr)
library(logistf)

# 자료 불러오기와 공통 변수 생성 --------------------------------------------
output_dir <- "outputs/r_validation"
dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)

source("analysis/model_data.R", local = TRUE, encoding = "UTF-8")
accidents <- read_model_data() |>
  mutate(
    period = cut(
      year,
      breaks = c(2013, 2016, 2019, 2022, 2025),
      labels = c("2014-2016", "2017-2019", "2020-2022", "2023-2025")
    )
  )

common_predictors <- c(
  "cause", "accident_type", "season", "time_band",
  "region_analysis", "weekend"
)

# 결과 추출 함수 -------------------------------------------------------------
extract_firth <- function(data, outcome, specification, use_period = FALSE) {
  work <- droplevels(data)
  time_term <- if (use_period) "period" else "year_centered"
  model_formula <- reformulate(
    c(common_predictors, time_term),
    response = outcome
  )

  model <- logistf(model_formula, data = work, pl = FALSE)
  terms <- names(coef(model))

  tibble(
    stage = "발생",
    specification = specification,
    method = "Firth 로짓",
    outcome = outcome,
    sample_size = nrow(work),
    positive_events = sum(work[[outcome]] == 1),
    term = terms,
    estimate = unname(coef(model)),
    standard_error = sqrt(diag(model$var)),
    ratio = exp(estimate),
    ci_lower = exp(model$ci.lower),
    ci_upper = exp(model$ci.upper),
    p_value = model$prob
  )
}

extract_standard_logit <- function(data, outcome, specification) {
  work <- droplevels(data)
  model_formula <- reformulate(
    c(common_predictors, "year_centered"),
    response = outcome
  )

  model <- glm(model_formula, data = work, family = binomial(link = "logit"))
  coefficients <- coef(summary(model))

  tibble(
    stage = "발생",
    specification = specification,
    method = "일반 로짓",
    outcome = outcome,
    sample_size = nrow(work),
    positive_events = sum(work[[outcome]] == 1),
    term = rownames(coefficients),
    estimate = coefficients[, "Estimate"],
    standard_error = coefficients[, "Std. Error"],
    ratio = exp(estimate),
    ci_lower = exp(estimate - qnorm(0.975) * standard_error),
    ci_upper = exp(estimate + qnorm(0.975) * standard_error),
    p_value = coefficients[, "Pr(>|z|)"]
  )
}

extract_shifted_nb <- function(
    data,
    count_outcome,
    specification,
    use_period = FALSE,
    remove_extreme = FALSE
) {
  work <- data |>
    filter(.data[[count_outcome]] > 0)

  if (remove_extreme) {
    work <- work |>
      filter(.data[[count_outcome]] < 20)
  }

  work <- work |>
    droplevels() |>
    mutate(excess_count = .data[[count_outcome]] - 1)

  time_term <- if (use_period) "period" else "year_centered"
  model_formula <- reformulate(
    c(common_predictors, time_term),
    response = "excess_count"
  )

  # 우선 널리 쓰이는 MASS::glm.nb로 추정한다.
  model <- suppressWarnings(
    MASS::glm.nb(
      model_formula,
      data = work,
      control = glm.control(maxit = 200, epsilon = 1e-10)
    )
  )

  if (isTRUE(model$converged)) {
    coefficients <- coef(summary(model))
    beta <- coefficients[, "Estimate"]
    standard_error <- coefficients[, "Std. Error"]
    theta <- model$theta
    log_likelihood <- as.numeric(logLik(model))
    model_aic <- AIC(model)
    estimation_method <- "이동 음이항(MASS)"
    convergence_code <- 0L
    model_converged <- TRUE
  } else {
    # 일부 민감도 표본에서는 glm.nb의 내부 IRLS가 같은 값 주변을 반복한다.
    # 이 경우 동일한 NB2 로그우도를 BFGS로 직접 최대화한다.
    design_matrix <- model.matrix(model_formula, data = work)
    response <- work$excess_count

    negative_loglikelihood <- function(parameters) {
      beta_parameters <- parameters[seq_len(ncol(design_matrix))]
      log_theta <- parameters[ncol(design_matrix) + 1]
      theta_value <- exp(log_theta)
      linear_predictor <- as.vector(design_matrix %*% beta_parameters)
      mean_value <- exp(pmin(linear_predictor, 30))

      -sum(dnbinom(
        response,
        size = theta_value,
        mu = mean_value,
        log = TRUE
      ))
    }

    starting_beta <- coef(model)
    starting_beta[!is.finite(starting_beta)] <- 0
    starting_theta <- ifelse(
      is.finite(model$theta) && model$theta > 0,
      model$theta,
      1
    )

    direct_fit <- optim(
      par = c(starting_beta, log(starting_theta)),
      fn = negative_loglikelihood,
      method = "BFGS",
      hessian = TRUE,
      control = list(maxit = 10000, reltol = 1e-12)
    )

    covariance_matrix <- tryCatch(
      solve(direct_fit$hessian),
      error = function(e) MASS::ginv(direct_fit$hessian)
    )

    beta <- direct_fit$par[seq_len(ncol(design_matrix))]
    names(beta) <- colnames(design_matrix)
    standard_error <- sqrt(diag(covariance_matrix))[seq_along(beta)]
    names(standard_error) <- names(beta)
    theta <- exp(direct_fit$par[ncol(design_matrix) + 1])
    log_likelihood <- -direct_fit$value
    model_aic <- -2 * log_likelihood + 2 * length(direct_fit$par)
    estimation_method <- "이동 음이항(직접최적화)"
    convergence_code <- direct_fit$convergence
    model_converged <- direct_fit$convergence == 0
  }

  terms <- names(beta)
  z_value <- beta / standard_error
  p_value <- 2 * pnorm(abs(z_value), lower.tail = FALSE)

  list(
    coefficients = tibble(
      stage = "규모",
      specification = specification,
      method = estimation_method,
      outcome = count_outcome,
      sample_size = nrow(work),
      positive_events = NA_integer_,
      term = terms,
      estimate = unname(beta),
      standard_error = unname(standard_error),
      ratio = exp(estimate),
      ci_lower = exp(estimate - qnorm(0.975) * standard_error),
      ci_upper = exp(estimate + qnorm(0.975) * standard_error),
      p_value = p_value
    ),
    model_summary = tibble(
      stage = "규모",
      specification = specification,
      estimation_method = estimation_method,
      outcome = count_outcome,
      sample_size = nrow(work),
      alpha = 1 / theta,
      aic = model_aic,
      convergence_code = convergence_code,
      converged = model_converged
    )
  )
}

# 1. 발생 단계 강건성 분석 ---------------------------------------------------
logit_results <- bind_rows(
  extract_firth(
    accidents,
    "direct_any",
    "주 분석: 직접피해"
  ),
  extract_firth(
    filter(accidents, year <= 2024),
    "direct_any",
    "2014-2024 완전연도"
  ),
  extract_firth(
    filter(accidents, time_missing_flag == 0),
    "direct_any",
    "시간 관측사건"
  ),
  extract_firth(
    accidents,
    "total_any",
    "전체 인명피해"
  ),
  extract_firth(
    accidents,
    "direct_any",
    "연도 구간 더미",
    use_period = TRUE
  ),
  extract_standard_logit(
    filter(accidents, cause != "자연재해"),
    "direct_any",
    "자연재해 제외 일반 로짓"
  )
)

# 2. 규모 단계 강건성 분석 ---------------------------------------------------
nb_main <- extract_shifted_nb(
  accidents,
  "direct_casualties",
  "주 분석: 직접피해"
)

nb_complete_years <- extract_shifted_nb(
  filter(accidents, year <= 2024),
  "direct_casualties",
  "2014-2024 완전연도"
)

nb_observed_time <- extract_shifted_nb(
  filter(accidents, time_missing_flag == 0),
  "direct_casualties",
  "시간 관측사건"
)

nb_total <- extract_shifted_nb(
  accidents,
  "total_casualties",
  "전체 인명피해"
)

nb_period <- extract_shifted_nb(
  accidents,
  "direct_casualties",
  "연도 구간 더미",
  use_period = TRUE
)

nb_no_extreme <- extract_shifted_nb(
  accidents,
  "direct_casualties",
  "20명 이상 대형사고 제외",
  remove_extreme = TRUE
)

nb_objects <- list(
  nb_main,
  nb_complete_years,
  nb_observed_time,
  nb_total,
  nb_period,
  nb_no_extreme
)

count_results <- bind_rows(lapply(nb_objects, `[[`, "coefficients"))
count_model_summary <- bind_rows(lapply(nb_objects, `[[`, "model_summary"))

# 핵심 계수만 모은 비교표 ----------------------------------------------------
key_terms <- c(
  "cause시설 결함",
  "cause운송차량",
  "accident_type폭발",
  "accident_type화재",
  "time_band오후(12-17)",
  "year_centered",
  "period2017-2019",
  "period2020-2022",
  "period2023-2025"
)

key_robustness <- bind_rows(logit_results, count_results) |>
  filter(term %in% key_terms) |>
  mutate(
    effect_measure = if_else(stage == "발생", "OR", "추가피해 IRR")
  ) |>
  dplyr::select(
    stage,
    specification,
    method,
    outcome,
    sample_size,
    term,
    effect_measure,
    ratio,
    ci_lower,
    ci_upper,
    p_value
  )

# 결과 저장 -----------------------------------------------------------------
write_csv(
  logit_results,
  file.path(output_dir, "06_all_logit_robustness.csv")
)

write_csv(
  count_results,
  file.path(output_dir, "06_all_count_robustness.csv")
)

write_csv(
  count_model_summary,
  file.path(output_dir, "06_count_model_summary.csv")
)

write_csv(
  key_robustness,
  file.path(output_dir, "06_key_robustness_summary.csv")
)

# 화면 출력 -----------------------------------------------------------------
cat("\n[표 1] 발생 단계 핵심 강건성 결과\n")
print(
  filter(
    key_robustness,
    stage == "발생",
    term %in% c(
      "cause시설 결함", "cause운송차량", "accident_type폭발",
      "accident_type화재", "time_band오후(12-17)", "year_centered"
    )
  ),
  n = Inf,
  width = Inf
)

cat("\n[표 2] 규모 단계 핵심 강건성 결과\n")
print(
  filter(
    key_robustness,
    stage == "규모",
    term %in% c("accident_type폭발", "year_centered")
  ),
  n = Inf,
  width = Inf
)

cat("\n[표 3] 규모모형별 표본과 분산계수\n")
print(count_model_summary, n = Inf, width = Inf)

cat("\n확인 완료: 발생·규모 모형의 강건성 분석을 마쳤습니다.\n")
