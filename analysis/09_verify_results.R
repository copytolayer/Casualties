# 09. 논문에 보고한 주요 수치의 재현 확인
# 프로젝트 최상위 폴더에서 Rscript analysis/09_verify_results.R 로 별도 실행할 수 있다.
# 기존 출력만 읽는다. 원자료 또는 모형을 바꾼 경우에는 먼저 전 단계를 다시 실행한다.

verify_results <- function(directory = "outputs/r_validation") {
  fail <- function(...) stop(sprintf(...), call. = FALSE)

  read_result <- function(name) {
    path <- file.path(directory, paste0(name, ".csv"))
    if (!file.exists(path)) fail("결과 파일이 없습니다: %s", path)
    df <- read.csv(path, fileEncoding = "UTF-8", stringsAsFactors = FALSE,
                   check.names = FALSE)
    if (!nrow(df) || anyDuplicated(names(df))) fail("결과표 형식 오류: %s", path)
    df
  }

  # 파일 내 정렬 방식이 달라져도 항목 이름으로 정확히 한 행씩 찾는다.
  rows <- function(df, key, expected) {
    ids <- df[[key]]
    if (is.null(ids) || anyNA(ids) || anyDuplicated(ids))
      fail("행 식별자 %s 누락 또는 중복", key)
    idx <- match(expected, ids)
    if (anyNA(idx)) fail("%s 누락: %s", key, paste(expected[is.na(idx)], collapse = ", "))
    df[idx, , drop = FALSE]
  }

  # 건수는 정확히 일치해야 하며 추정치는 보고 자리수의 반 단위까지만 허용한다.
  check <- function(label, actual, expected, tol = 0) {
    if (!is.numeric(actual) || length(actual) != length(expected) || any(!is.finite(actual)))
      fail("%s: 수치가 누락되었거나 유한한 숫자가 아닙니다.", label)
    bad <- which(abs(actual - expected) > tol + 1e-8)
    if (length(bad)) {
      i <- bad[1]
      fail("%s [%d]: 계산값 %.9g, 기준값 %.9g (허용오차 %g)",
           label, i, actual[i], expected[i], tol)
    }
  }

  # 표 2~3: 무피해 사건을 포함한 전체 표본과 피해 발생 표본을 구분한다.
  desc <- rows(read_result("02_casualty_descriptives"), "outcome",
               c("직접 인명피해", "전체 인명피해"))
  check("전체 사고 수", desc$total_events, c(1026, 1026))
  check("피해자 0명", desc$zero_events, c(652, 606))
  check("피해자 1명 이상", desc$positive_events, c(374, 420))
  check("평균 피해자 수", desc$all_mean, c(0.869, 1.095), 0.0005)
  check("피해 발생 시 평균", desc$positive_mean, c(2.385, 2.674), 0.0005)
  check("피해 발생 시 분산", desc$positive_variance, c(21.503, 31.399), 0.0005)
  types <- c("누출", "폭발", "화재", "기타")
  cross <- read_result("03_cross_distributions")
  by_type <- rows(subset(cross, dimension == "사고유형"), "category", types)
  check("유형별 사고 수", by_type$total_events, c(824, 77, 77, 48))
  check("유형별 직접 피해 발생", by_type$direct_positive_events, c(265, 55, 35, 19))
  check("유형별 직접 피해자 합계", by_type$direct_casualties_sum, c(606, 155, 86, 45))

  # 표 4: 발생 오즈비와 피해 발생 시 추가 피해자 수(Y-1)의 비는 다른 지표이다.
  terms <- c("accident_type폭발", "year_centered")
  occurrence <- read_result("04_firth_logit_results")
  logit <- rows(occurrence, "term", terms)
  count <- rows(read_result("05_shifted_nb_results"), "term", terms)
  check("폭발·발생연도 OR", logit$odds_ratio, c(3.483, 1.008), 0.0005)
  check("폭발·발생연도 추가 피해 IRR", count$excess_irr, c(2.061, 0.855), 0.0005)
  check("발생모형 p", logit$p_value, c(0.000008, 0.726), 0.0005)
  check("규모모형 p", count$p_value_wald, c(0.017, 0.000003), 0.0005)
  inference <- rows(read_result("04b_firth_inference_comparison"), "term", occurrence$term)
  check("Firth 계수 개수", nrow(inference), 20)
  check("Wald 검정 재계산", inference$p_wald, occurrence$p_value, 1e-6)
  if (is.null(inference$p_pl) || any(!is.finite(inference$p_pl)) ||
      any((inference$p_wald < 0.05) != (inference$p_pl < 0.05)))
    fail("프로파일 벌점우도 검정 결과 누락 또는 Wald 검정과 유의성 판단 불일치")

  diagnostics <- read_result("05_shifted_nb_diagnostics")
  check("추가 피해자 수 평균", diagnostics$excess_mean, 1.385, 0.0005)
  check("이동 음이항 분산모수", diagnostics$alpha, 2.978, 0.0005)
  check("우도비 통계량", diagnostics$likelihood_ratio_vs_poisson, 733.157, 0.0005)
  fits <- rows(read_result("05_all_count_model_comparison_R"), "model",
               c("이동 음이항(Y-1)", "영절단 음이항", "이동 포아송(Y-1)", "영절단 포아송"))
  if (!isTRUE(diagnostics$model_converged) || !identical(fits$converged, rep(TRUE, 4)))
    fail("후보모형의 수렴 상태를 확인하세요.")
  # 영절단 음이항의 분산모수는 경계 근처에서 불안정하므로 AIC로 비교한다.
  check("후보모형 AIC", fits$aic, c(1035.192, 1036.169, 1766.349, 1627.267), 0.001)

  # 민감도 분석: 연도를 3년 단위로 구분한 경우도 포함한다.
  sensitivity <- read_result("06_key_robustness_summary")
  explosion <- subset(sensitivity, term == "accident_type폭발")
  specs <- c("2014-2024 완전연도", "시간 관측사건", "전체 인명피해", "연도 구간 더미")
  occ <- rows(subset(explosion, stage == "발생"), "specification",
              c(specs, "자연재해 제외 일반 로짓"))
  size <- rows(subset(explosion, stage == "규모"), "specification",
               c(specs, "20명 이상 대형사고 제외"))
  check("민감도 분석 발생 표본", occ$sample_size, c(987, 876, 1026, 1026, 1017))
  check("민감도 분석 규모 표본", size$sample_size, c(350, 296, 420, 374, 369))
  check("민감도 분석 폭발 OR", occ$ratio, c(3.482, 3.305, 5.120, 3.326, 3.592), 0.0005)
  check("민감도 분석 폭발 IRR", size$ratio, c(1.962, 1.885, 2.408, 1.740, 2.723), 0.00051)
  check("민감도 분석 규모 p", size$p_value, c(0.031, 0.047, 0.008, 0.070, 0), 0.0005)
  trimmed <- subset(sensitivity, stage == "규모" & term == "year_centered" &
                      specification == "20명 이상 대형사고 제외")
  check("대형사고 제외 연도 IRR", trimmed$ratio, 0.932, 0.0005)

  # 표 5: 사고별 발생확률과 조건부 평균의 곱을 평균한 값이 사고당 평균이다.
  pred <- rows(read_result("07_adjusted_predictions_by_type"), "accident_type", types)
  check("공통 표준화 대상", pred$standardization_sample, rep(1017, 4))
  check("조정 발생확률(%)", 100 * pred$adjusted_probability, c(34.0, 58.9, 44.6, 35.3), 0.05)
  check("피해 발생 시 평균", pred$adjusted_conditional_count, c(2.07, 3.20, 2.82, 3.07), 0.005)
  check("사고당 평균", pred$adjusted_unconditional_count, c(0.69, 1.88, 1.25, 1.07), 0.005)

  multiple <- rows(read_result("08_multiple_casualty_by_type"), "accident_type", types)
  check("2명 이상 피해 사고", multiple$multiple_casualty_events, c(85, 34, 11, 11))
  aux <- rows(read_result("08_multiple_casualty_firth_results"), "term", "accident_type폭발")
  check("2명 이상 피해 OR", aux$odds_ratio, 2.862, 0.0005)
  check("2명 이상 피해 OR 하한", aux$ci_lower, 1.515, 0.0005)
  check("2명 이상 피해 OR 상한", aux$ci_upper, 5.408, 0.0005)
  message("검증 완료: 표 2~5와 민감도·보조 분석의 주요 수치가 기준값과 일치합니다.")
  invisible(TRUE)
}

verify_results()
