# 선택 실행: 표 5의 조정예측과 95% 신뢰구간을 그림으로 저장한다.
library(ggplot2)
output_dir <- "outputs/r_validation"
figure_dir <- file.path(output_dir, "figures")
dir.create(figure_dir, recursive = TRUE, showWarnings = FALSE)
adjusted_predictions <- readr::read_csv(
  file.path(output_dir, "07_adjusted_predictions_by_type.csv"), show_col_types = FALSE
)
adjusted_predictions$accident_type <- factor(
  adjusted_predictions$accident_type, levels = c("누출", "폭발", "화재", "기타")
)

# 공통 그림 서식 -------------------------------------------------------------
plot_theme <- theme_minimal(
  base_size = 13,
  base_family = Sys.getenv("CASUALTIES_FONT", switch(Sys.info()[["sysname"]],
    Darwin = "AppleGothic", Windows = "Malgun Gothic", "Noto Sans CJK KR"))
) +
  theme(
    panel.grid.minor = element_blank(),
    plot.title = element_text(face = "bold"),
    plot.caption = element_text(hjust = 0, colour = "grey35")
  )

# 그림 1: 조정 발생확률 ------------------------------------------------------
probability_plot <- ggplot(
  adjusted_predictions,
  aes(x = accident_type, y = adjusted_probability)
) +
  geom_col(fill = "#2F6B8A", width = 0.65) +
  geom_errorbar(
    aes(ymin = probability_ci_lower, ymax = probability_ci_upper),
    width = 0.15
  ) +
  geom_text(
    aes(label = sprintf("%.1f%%", 100 * adjusted_probability)),
    vjust = -0.7,
    size = 4
  ) +
  scale_y_continuous(
    limits = c(0, 0.72),
    labels = function(x) paste0(round(100 * x), "%"),
    expand = expansion(mult = c(0, 0.02))
  ) +
  labs(
    title = "사고유형별 조정 직접 인명피해 발생확률",
    x = "사고유형",
    y = "조정 발생확률",
    caption = "주: 사고원인·계절·시간대·권역·주말·연도를 통제한 평균 조정예측. 오차막대는 95% 신뢰구간."
  ) +
  plot_theme

# 그림 2: 발생 시 조정 평균 피해자 수 ---------------------------------------------
conditional_plot <- ggplot(
  adjusted_predictions,
  aes(x = accident_type, y = adjusted_conditional_count)
) +
  geom_col(fill = "#C76D3A", width = 0.65) +
  geom_errorbar(
    aes(ymin = conditional_ci_lower, ymax = conditional_ci_upper),
    width = 0.15
  ) +
  geom_text(
    aes(label = sprintf("%.2f명", adjusted_conditional_count)),
    vjust = -0.7,
    size = 4
  ) +
  scale_y_continuous(
    limits = c(0, max(adjusted_predictions$conditional_ci_upper) * 1.12),
    expand = expansion(mult = c(0, 0.02))
  ) +
  labs(
    title = "인명피해 발생 시 사고유형별 조정 평균 피해자 수",
    x = "사고유형",
    y = "조정 평균 피해자 수(명)",
    caption = "주: 첫 피해자 1명과 이동 음이항모형의 추가 피해 기대값을 합산. 오차막대는 95% 신뢰구간."
  ) +
  plot_theme

# 그림 3: 두 단계 결합 사고당 조정 평균 피해자 수 --------------------------------
unconditional_plot <- ggplot(
  adjusted_predictions,
  aes(x = accident_type, y = adjusted_unconditional_count)
) +
  geom_col(fill = "#4F8A5B", width = 0.65) +
  geom_errorbar(
    aes(ymin = unconditional_ci_lower, ymax = unconditional_ci_upper),
    width = 0.15
  ) +
  geom_text(
    aes(label = sprintf("%.2f명", adjusted_unconditional_count)),
    vjust = -0.7,
    size = 4
  ) +
  scale_y_continuous(
    limits = c(0, max(adjusted_predictions$unconditional_ci_upper) * 1.12),
    expand = expansion(mult = c(0, 0.02))
  ) +
  labs(
    title = "사고유형별 사고 1건당 조정 평균 직접 피해자 수",
    x = "사고유형",
    y = "사고 1건당 조정 평균 피해자 수(명)",
    caption = "주: Firth 로짓 발생확률과 이동 음이항 조건부 기대인원을 결합. 오차막대는 델타방법 근사 95% 신뢰구간."
  ) +
  plot_theme

ggsave(
  file.path(figure_dir, "07_adjusted_probability.png"),
  probability_plot,
  width = 8,
  height = 5.5,
  dpi = 220,
  bg = "white"
)

ggsave(
  file.path(figure_dir, "07_adjusted_conditional_count.png"),
  conditional_plot,
  width = 8,
  height = 5.5,
  dpi = 220,
  bg = "white"
)

ggsave(
  file.path(figure_dir, "07_adjusted_unconditional_count.png"),
  unconditional_plot,
  width = 8,
  height = 5.5,
  dpi = 220,
  bg = "white"
)
