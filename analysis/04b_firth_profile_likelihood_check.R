# 04b. Firth 로짓의 Wald 추론과 프로파일 벌점우도 추론 비교
#
# 배경: 04_firth_logit.R은 pl = FALSE로 Wald 신뢰구간·p값을 산출한다.
#       그러나 Firth 로짓을 사용하는 이유 자체가 희소범주와 완전분리이며,
#       Heinze & Schemper는 이 상황에서 Wald 추론이 신뢰하기 어렵고
#       프로파일 벌점우도 추론을 사용할 것을 권고한다. logistf의 기본값도
#       pl = TRUE이다.
#
# 목적: 두 추론방식의 오즈비·신뢰구간·유의확률을 대조하여 결론이 바뀌는지 확인한다.
# 출력: outputs/r_validation/04b_firth_inference_comparison.csv

suppressPackageStartupMessages({
  library(readr)
  library(dplyr)
  library(logistf)
})

source("analysis/model_data.R", local = TRUE, encoding = "UTF-8")
accidents <- read_model_data()

f <- direct_any ~ cause + accident_type + season + time_band +
  region_analysis + weekend + year_centered

fit_wald <- logistf(f, data = accidents, pl = FALSE)
fit_pl   <- logistf(f, data = accidents, pl = TRUE)

comparison <- tibble(
  term          = names(coef(fit_wald)),
  or_wald       = exp(coef(fit_wald)),
  wald_lower    = exp(fit_wald$ci.lower),
  wald_upper    = exp(fit_wald$ci.upper),
  p_wald        = fit_wald$prob,
  or_pl         = exp(coef(fit_pl)),
  pl_lower      = exp(fit_pl$ci.lower),
  pl_upper      = exp(fit_pl$ci.upper),
  p_pl          = fit_pl$prob
) |>
  mutate(
    # 유의성 판정이 5% 기준에서 뒤집히는지
    flips = (p_wald < .05) != (p_pl < .05)
  )

cat("\n[Firth 로짓] Wald 대 프로파일 벌점우도 추론 비교\n\n")
print(as.data.frame(comparison |>
  mutate(across(where(is.numeric), \(x) round(x, 4)))), row.names = FALSE)

cat("\n유의성 판정이 뒤바뀐 항:",
    ifelse(any(comparison$flips),
           paste(comparison$term[comparison$flips], collapse = ", "),
           "없음"), "\n")

cat("\n계수 추정치는 두 방식에서 동일하다(추정법이 아니라 추론법의 차이).\n")
cat("최대 |OR 차이|:", round(max(abs(comparison$or_wald - comparison$or_pl)), 8), "\n")

dir.create("outputs/r_validation", showWarnings = FALSE, recursive = TRUE)
write_csv(comparison, "outputs/r_validation/04b_firth_inference_comparison.csv")
cat("\n저장: outputs/r_validation/04b_firth_inference_comparison.csv\n")
