library(nasapower)
library(ggplot2)
library(dplyr)
library(lubridate)
library(purrr)
library(tidyr)

# --- 1. 路径配置 (与 02 脚本保持一致) ---
base_dir   <- ".."  # 假设在 script 目录下运行
result_dir <- file.path(base_dir, "results")
if (!dir.exists(result_dir)) dir.create(result_dir, recursive = TRUE)

# --- 2. 核心数据获取函数 (NASA POWER API) ---
get_cold_days_data <- function(city_name, lon, lat, target_months = c(7, 8, 9)) {
  message(paste("Accessing NASA POWER for:", city_name, "..."))
  
  # 获取 1981-2020 日尺度数据
  daily_raw <- get_power(
    community = "ag",
    lonlat = c(lon, lat),
    pars = "T2M_MIN",
    dates = c("1981-01-01", "2020-12-31"),
    temporal_api = "daily"
  )
  
  # 数据处理逻辑：筛选 JAS 月份并统计冷害天数
  summary_df <- daily_raw %>%
    filter(MM %in% target_months) %>% 
    group_by(YEAR) %>%
    summarise(
      ColdDays = sum(T2M_MIN <= 20, na.rm = TRUE),
      Mean_Tmin = mean(T2M_MIN, na.rm = TRUE)
    ) %>%
    mutate(City = city_name) %>%
    rename(Year = YEAR)
  
  return(summary_df)
}

# --- 3. 任务配置 (站点信息) ---
tasks <- list(
  list(name="Heilongjiang", lon=132.62, lat=47.25),  
  list(name="Beijing",      lon=116.22, lat=40.11),
  list(name="Hunan",        lon=111.68, lat=29.03),
  list(name="Phonsavan",    lon=103.22, lat=19.45),
  list(name="Karawang",     lon=107.30, lat=-6.31)
)

# --- 4. 批量运行与统计计算 ---
all_data <- map_dfr(tasks, ~ get_cold_days_data(.x$name, .x$lon, .x$lat))

# 计算回归斜率 (每十年的变化天数)
stats_info <- all_data %>%
  group_by(City) %>%
  do(model = lm(ColdDays ~ Year, data = .)) %>%
  mutate(
    slope = coef(model)[2] * 10,
    p_val = summary(model)$coefficients[2, 4],
    sig_label = case_when(p_val < 0.05 ~ "*", p_val < 0.01 ~ "**", TRUE ~ ""),
    label = paste0("Slope: ", round(slope, 2), " d/dec ", sig_label)
  ) %>%
  select(City, label, slope)

all_data <- left_join(all_data, stats_info, by = "City")

# --- 5. 集中绘制趋势分面图 ---
# 设置全局统一 Y 轴上限
global_max_y <- max(all_data$ColdDays, na.rm = TRUE)
city_levels <- c("Heilongjiang", "Beijing", "Hunan", "Phonsavan", "Karawang")
all_data$City <- factor(all_data$City, levels = city_levels)

p_cold <- ggplot(all_data, aes(x = Year, y = ColdDays)) +
  # 柱状图：展示年度波动
  geom_col(fill = "#3a9fba", alpha = 0.6, width = 0.7) + 
  # 趋势线：展示长期演变
  geom_smooth(method = "lm", color = "#8e4642", linetype = "solid", se = FALSE, linewidth = 1) +
  facet_wrap(~ City, ncol = 2, scales = "fixed") + 
  # 斜率标注
  geom_text(aes(x = 1990, y = global_max_y * 0.95, label = label), 
            size = 3.5, fontface = "italic", color = "black") +
  scale_x_continuous(breaks = seq(1980, 2020, 10)) +
  scale_y_continuous(limits = c(0, global_max_y + 10), expand = c(0, 0)) +
  labs(
    title = "Historical Trends of Cold Stress Days (Tmin <= 20°C)",
    subtitle = "Rice Growing Season: July-September (1981-2020)",
    x = "Year", y = "Number of Days (JAS)",
    caption = "Data Source: NASA POWER (Daily 2m Min Temp)"
  ) +
  theme_bw() +
  theme(
    strip.background = element_rect(fill = "grey95"),
    strip.text = element_text(face = "bold"),
    panel.grid.minor = element_blank(),
    plot.title = element_text(face = "bold", size = 14)
  )

# 保存 PDF
ggsave(file.path(result_dir, "Fig_Cold_Stress_Trends_JAS.pdf"), p_cold, width = 10, height = 12)

# --- 6. 变异系数与不稳定性分析 ---
cv_summary <- all_data %>%
  group_by(City) %>%
  summarise(
    Mean_Days = mean(ColdDays, na.rm = TRUE),
    SD_Days   = sd(ColdDays, na.rm = TRUE),
    CV_Percent = (SD_Days / Mean_Days) * 100,
    Slope_Decade = first(slope)
  ) %>%
  arrange(desc(CV_Percent))

# 导出 CSV 统计表
write.csv(cv_summary, file.path(result_dir, "Table_ColdStress_Variability.csv"), row.names = FALSE)

cat("\n--- Analysis Complete. Summary Statistics: ---\n")
print(cv_summary)