# 표 1. 모든 모형에서 같은 기준범주와 연도 중심화를 사용한다.
# 첫 수준: 안전기준 미준수, 누출, 봄, 오전, 수도권. 주말 지표는 평일 = 0.
read_model_data <- function(data_path = "outputs/chemical_accidents_analysis.csv") {
  cases <- readr::read_csv(data_path, show_col_types = FALSE) |>
    mutate(
      accident_date = as.Date(accident_date),
      cause = factor(
        cause,
        levels = c("안전기준 미준수", "시설 결함", "운송차량", "자연재해")
      ),
      accident_type = factor(
        accident_type,
        levels = c("누출", "폭발", "화재", "기타")
      ),
      season = factor(season, levels = c("봄", "여름", "가을", "겨울")),
      time_band = factor(
        time_band,
        levels = c(
          "오전(06-11)", "심야(00-05)", "오후(12-17)",
          "저녁(18-23)", "시간결측"
        )
      ),
      region_analysis = dplyr::recode(
        region_group,
        "강원권" = "강원·제주권",
        "제주권" = "강원·제주권"
      ),
      region_analysis = factor(
        region_analysis,
        levels = c("수도권", "충청권", "호남권", "영남권", "강원·제주권")
      ),
      weekend = as.integer(as.POSIXlt(accident_date)$wday %in% c(0, 6)),
      year_centered = year - 2019
    )
  fields <- c("cause", "accident_type", "season", "time_band",
              "region_analysis", "weekend", "year_centered", "direct_any",
              "total_any", "direct_casualties", "total_casualties")
  if (anyNA(cases[fields])) stop("모형 변수에 결측치나 미등록 범주가 있습니다.")
  cases
}
