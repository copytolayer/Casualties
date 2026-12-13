# 국내 화학사고 인명피해 연구
# 05b. 영절단 후보모형의 R 재현 및 이동모형과의 적합도 비교

library(readr)
library(dplyr)

output_dir <- "outputs/r_validation"
dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)

source("analysis/model_data.R", local = TRUE, encoding = "UTF-8")
positive_accidents <- read_model_data() |>
  filter(direct_casualties > 0) |>
  droplevels()

count_formula <- direct_casualties ~
  cause + accident_type + season + time_band +
  region_analysis + weekend + year_centered

x <- model.matrix(count_formula, data = positive_accidents)
y <- positive_accidents$direct_casualties
n <- length(y)
p <- ncol(x)

clamp <- function(value, lower = -18, upper = 18) {
  pmax(lower, pmin(upper, value))
}

# 영절단 포아송 -------------------------------------------------------------
ztp_nll <- function(beta) {
  mu <- exp(clamp(drop(x %*% beta)))
  log_normalizer <- log(-expm1(-mu))
  value <- -sum(dpois(y, lambda = mu, log = TRUE) - log_normalizer)
  if (is.finite(value)) value else 1e100
}

poisson_start <- coef(glm(count_formula, data = positive_accidents, family = poisson()))
ztp_fit <- optim(
  par = poisson_start,
  fn = ztp_nll,
  method = "BFGS",
  control = list(maxit = 20000, reltol = 1e-12)
)

# 영절단 NB2 ----------------------------------------------------------------
ztnb_nll <- function(parameters) {
  beta <- parameters[seq_len(p)]
  log_size <- parameters[p + 1]
  if (!is.finite(log_size) || log_size < -30 || log_size > 30) return(1e100)

  size <- exp(log_size)
  mu <- exp(clamp(drop(x %*% beta)))
  log_p0 <- dnbinom(0, size = size, mu = mu, log = TRUE)
  log_normalizer <- log(-expm1(log_p0))
  value <- -sum(
    dnbinom(y, size = size, mu = mu, log = TRUE) - log_normalizer
  )
  if (is.finite(value)) value else 1e100
}

ztnb_candidates <- lapply(
  c(2, 0, -2, -5),
  function(log_size_start) {
    optim(
      par = c(ztp_fit$par, log_size_start),
      fn = ztnb_nll,
      method = "BFGS",
      control = list(maxit = 50000, reltol = 1e-12)
    )
  }
)

ztnb_fit <- ztnb_candidates[[which.min(vapply(
  ztnb_candidates,
  function(model) model$value,
  numeric(1)
))]]

ztnb_size <- exp(ztnb_fit$par[p + 1])
ztnb_alpha <- 1 / ztnb_size

shifted_comparison <- read_csv(
  file.path(output_dir, "05_count_model_comparison.csv"),
  show_col_types = FALSE
) |>
  transmute(
    model,
    log_likelihood,
    aic,
    bic,
    alpha,
    converged = TRUE
  )

comparison <- bind_rows(
  tibble(
    model = "영절단 포아송",
    log_likelihood = -ztp_fit$value,
    aic = 2 * p + 2 * ztp_fit$value,
    bic = log(n) * p + 2 * ztp_fit$value,
    alpha = NA_real_,
    converged = ztp_fit$convergence == 0
  ),
  tibble(
    model = "영절단 음이항",
    log_likelihood = -ztnb_fit$value,
    aic = 2 * (p + 1) + 2 * ztnb_fit$value,
    bic = log(n) * (p + 1) + 2 * ztnb_fit$value,
    alpha = ztnb_alpha,
    converged = ztnb_fit$convergence == 0
  ),
  shifted_comparison
)

write_csv(
  comparison,
  file.path(output_dir, "05_all_count_model_comparison_R.csv")
)

cat("\n[표] R에서 재현한 규모단계 후보모형 비교\n")
print(comparison, n = Inf, width = Inf)
cat("\n영절단 후보모형까지 R에서 재현했습니다.\n")
