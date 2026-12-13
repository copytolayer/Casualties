# 프로젝트 최상위 폴더에서 Rscript --vanilla run_all.R [원본.csv] [--figures]
run_all <- function(raw_path = "data/raw/chemical_accidents_20250430.csv",
                    figures = FALSE) {
  if (!file.exists("analysis/00_prepare.R")) {
    stop("Casualties.Rproj가 있는 폴더에서 실행하세요.")
  }
  if (!file.exists(raw_path) || dir.exists(raw_path)) {
    stop("2025-04-30판 원본 CSV가 필요합니다. README의 실행 방법을 참고하세요.")
  }
  if (getRversion() < "4.2.0") stop("R 4.2 이상이 필요합니다.")
  required <- c("readr", "dplyr", "MASS", "logistf", if (figures) "ggplot2")
  missing <- required[!vapply(required, requireNamespace, logical(1), quietly = TRUE)]
  if (length(missing)) stop("먼저 설치할 패키지: ", paste(missing, collapse = ", "))
  options_old <- options(contrasts = c("contr.treatment", "contr.poly"),
                         readr.show_col_types = FALSE)
  on.exit(options(options_old), add = TRUE)
  scripts <- c(
    "00_prepare.R",
    "01_load_and_validate.R",
    "02_casualty_distribution.R",
    "03_cross_tables_and_missing.R",
    "04_firth_logit.R",
    "04b_firth_profile_likelihood_check.R",
    "05_shifted_negative_binomial.R",
    "05b_zero_truncated_model_comparison.R",
    "06_robustness_checks.R",
    "07_adjusted_predictions.R",
    "08_multiple_casualty_firth.R",
    "09_verify_results.R",
    if (figures) "figures.R"
  )
  for (script in scripts) {
    message("\n>>> ", script)
    # 단계별로 독립적인 환경을 사용하고 결과 파일로만 다음 단계에 전달한다.
    target <- new.env(parent = globalenv())
    target$raw_path <- raw_path
    source(file.path("analysis", script), local = target, encoding = "UTF-8")
  }
  writeLines(capture.output(sessionInfo()), "outputs/sessionInfo.txt")
  message("완료: outputs/r_validation/ 에서 결과를 확인하세요.")
  invisible(TRUE)
}

if (sys.nframe() == 0L) {
  args <- commandArgs(trailingOnly = TRUE)
  paths <- args[args != "--figures"]
  if (length(paths) > 1L) stop("사용법: Rscript run_all.R [원본.csv] [--figures]")
  if (length(paths)) run_all(paths[1L], "--figures" %in% args) else run_all(figures = "--figures" %in% args)
}
