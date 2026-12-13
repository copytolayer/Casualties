# 00. 화학물질안전원 「화학 사고 정보」 2025-04-30판 → 분석자료
# 원본의 20개 열은 순서대로 보존하고, 회귀 및 민감도 분석에 쓰는 15개 열을 더한다.
# 원본과 행 단위 분석자료는 로컬에서만 사용한다.

if (!exists("raw_path", inherits = TRUE)) {
  raw_path <- "data/raw/chemical_accidents_20250430.csv"
}
if (!file.exists(raw_path)) {
  stop("2025-04-30판 원본 CSV가 없습니다. README의 원자료 준비 절차를 확인하세요.")
}

# 자동 형 변환으로 연번이나 시각이 바뀌지 않도록 모든 열을 문자로 읽는다.
raw_data <- readr::read_csv(
  raw_path, locale = readr::locale(encoding = "CP949"),
  col_types = readr::cols(.default = "c"), trim_ws = FALSE,
  na = character(), show_col_types = FALSE
)
readr::stop_for_problems(raw_data)
expected_headers <- c(
  "순번", "연번", "사고일자", "소방접수시간", "사고업체명", "주소", "시도", "시군구",
  "사고내용", "사고원인", "사고유형", "제1사고물질", "제2사고물질", "제3사고물질",
  "사망_직접", "사망_기타", "부상_직접", "부상_기타", "환경피해", "재산피해"
)
if (!identical(names(raw_data), expected_headers) || nrow(raw_data) != 1026L) {
  stop("원본 열 이름 또는 사고 건수가 다릅니다. 2025-04-30판 CP949 CSV를 사용하세요.")
}
names(raw_data) <- c(
  "source_no", "case_id", "accident_date", "fire_report_time", "company_name",
  "address", "province", "district", "accident_description", "cause", "accident_type",
  "chemical_1", "chemical_2", "chemical_3", "direct_deaths", "other_deaths",
  "direct_injuries", "other_injuries", "environmental_damage", "property_damage"
)

# 사상자 수의 결측·형식 오류는 0으로 대체하지 않는다.
count_cols <- c("direct_deaths", "other_deaths", "direct_injuries", "other_injuries")
for (col in count_cols) {
  if (!all(grepl("^[0-9]+$", raw_data[[col]]))) stop("인원수 오류: ", col)
  raw_data[[col]] <- as.integer(raw_data[[col]])
}
dates <- as.Date(raw_data$accident_date, format = "%Y-%m-%d")
times <- raw_data$fire_report_time
stopifnot(
  !anyDuplicated(raw_data$case_id), all(nzchar(raw_data$case_id)),
  !anyNA(dates), min(dates) == as.Date("2014-01-08"), max(dates) == as.Date("2025-04-28"),
  sum(times == "") == 150L,
  all(times == "" | grepl("^([01]?[0-9]|2[0-3]):[0-5][0-9]:[0-5][0-9]$", times))
)

# 강원·제주권 통합은 모형 추정 단계에서만 수행한다.
region_map <- c(
  서울 = "수도권", 경기 = "수도권", 인천 = "수도권",
  대전 = "충청권", 세종 = "충청권", 충북 = "충청권", 충남 = "충청권",
  광주 = "호남권", 전북 = "호남권", 전남 = "호남권",
  부산 = "영남권", 대구 = "영남권", 울산 = "영남권", 경북 = "영남권", 경남 = "영남권",
  강원 = "강원권", 제주 = "제주권"
)
stopifnot(all(raw_data$province %in% names(region_map)))

# 시간대는 사고 발생 시각이 아니라 소방접수시간을 기준으로 계산한다.
accidents <- dplyr::mutate(
  raw_data,
  year = as.integer(format(dates, "%Y")),
  month = as.integer(format(dates, "%m")),
  season = dplyr::case_when(
    month %in% 3:5 ~ "봄", month %in% 6:8 ~ "여름",
    month %in% 9:11 ~ "가을", TRUE ~ "겨울"
  ),
  hour = as.integer(sub(":.*$", "", dplyr::na_if(fire_report_time, ""))),
  time_band = dplyr::case_when(
    is.na(hour) ~ "시간결측", hour < 6 ~ "심야(00-05)",
    hour < 12 ~ "오전(06-11)", hour < 18 ~ "오후(12-17)", TRUE ~ "저녁(18-23)"
  ),
  time_missing_flag = as.integer(is.na(hour)),
  region_group = unname(region_map[province]),
  direct_casualties = direct_deaths + direct_injuries,
  direct_any = as.integer(direct_casualties > 0),
  total_casualties = direct_casualties + other_deaths + other_injuries,
  total_any = as.integer(total_casualties > 0),
  complete_year_flag = as.integer(year %in% 2014:2024),
  partial_2025_flag = as.integer(year == 2025),
  natural_disaster_flag = as.integer(cause == "자연재해"),
  direct_ge20_flag = as.integer(direct_casualties >= 20)
)

dir.create("outputs", showWarnings = FALSE)
readr::write_excel_csv(
  accidents, "outputs/chemical_accidents_analysis.csv",
  na = "", quote = "needed", eol = "\r\n"
)
