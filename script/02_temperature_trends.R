library(terra)
library(ggplot2)
library(dplyr)
library(tidyr)
library(broom)

# --- 1. 配置路径 (使用相对路径) ---
base_dir   <- ".."  # 回退到根目录
data_dir   <- file.path(base_dir, "data", "rawdata") 
result_dir <- file.path(base_dir, "results")

if (!dir.exists(result_dir)) dir.create(result_dir, recursive = TRUE)

# --- 2. 核心提取函数 ---

# 提取全球季节性平均值
get_global_seasonal_avg <- function(var_type, target_months = c(7,8,9)) {
  # 修正匹配模式：加入 wc2.1_ 前缀
  pattern_str <- paste0("wc2.1_cruts4.09_2.5m_", var_type, "_.*\\.tif$")
  all_files <- list.files(data_dir, pattern = pattern_str, full.names = TRUE)
  
  if (length(all_files) == 0) {
    warning(paste("No files found for:", var_type))
    return(NULL)
  }
  
  file_info <- data.frame(
    path = all_files,
    year = as.numeric(regmatches(basename(all_files), regexpr("\\d{4}", basename(all_files)))),
    month = as.numeric(sub(".*-(\\d{2})\\.tif$", "\\1", basename(all_files)))
  ) %>% 
    filter(year >= 1980, year <= 2020, month %in% target_months)
  
  years <- unique(file_info$year)
  res <- lapply(years, function(yr) {
    yr_files <- file_info$path[file_info$year == yr]
    if (length(yr_files) < length(target_months)) return(NULL)
    
    s_season <- mean(rast(yr_files), na.rm = TRUE)
    val <- global(s_season, fun = "mean", na.rm = TRUE)[1,1]
    
    # CRU数据单位处理 (若原始数据放大10倍则还原)
    if(!is.na(val) && abs(val) > 70) val <- val / 10 
    
    return(data.frame(Year = yr, Value = val, Variable = toupper(var_type), City = "Global Average"))
  })
  return(bind_rows(res))
}

# 提取特定站点数据
get_city_data <- function(city_name, lon, lat, var_type, target_months = c(7,8,9)) {
  pattern_str <- paste0("wc2.1_cruts4.09_2.5m_", var_type, "_.*\\.tif$")
  all_files <- list.files(data_dir, pattern = pattern_str, full.names = TRUE)
  
  if (length(all_files) == 0) return(NULL)
  
  file_info <- data.frame(
    path = all_files,
    year = as.numeric(regmatches(basename(all_files), regexpr("\\d{4}", basename(all_files)))),
    month = as.numeric(sub(".*-(\\d{2})\\.tif$", "\\1", basename(all_files)))
  ) %>% 
    filter(year >= 1980, year <= 2020, month %in% target_months)
  
  point <- vect(matrix(c(lon, lat), ncol=2), crs="EPSG:4326")
  years <- unique(file_info$year)
  
  res <- lapply(years, function(yr) {
    yr_files <- file_info$path[file_info$year == yr]
    if (length(yr_files) < length(target_months)) return(NULL)
    
    s_avg <- mean(rast(yr_files), na.rm = TRUE)
    # 提取点位数据，buffer=5000 表示周围5km均值以增加稳健性
    v <- as.numeric(terra::extract(s_avg, point, buffer = 5000, fun = mean, na.rm = TRUE)[1, -1])
    
    if(!is.na(v) && abs(v) > 70) v <- v / 10 
    
    return(data.frame(Year = yr, Value = v, Variable = toupper(var_type), City = city_name))
  })
  return(bind_rows(res))
}

# --- 3. 运行数据收集 ---
config <- list(
  list(name="Heilongjiang", lon=132.62, lat=47.25),
  list(name="Beijing",      lon=116.22, lat=40.11),
  list(name="Hunan",        lon=111.68, lat=29.03),
  list(name="Phonsavan",    lon=103.22, lat=19.45),
  list(name="Karawang",     lon=107.30, lat=-6.31)
)

all_data_list <- list()
for(var in c("tmin", "tmax")) {
  message(paste("Processing variable:", var))
  all_data_list[[paste0("global_", var)]] <- get_global_seasonal_avg(var)
  for(item in config) {
    all_data_list[[paste0(item$name, "_", var)]] <- get_city_data(item$name, item$lon, item$lat, var)
  }
}

combined_all <- bind_rows(all_data_list) %>% filter(!is.na(Value))

# --- 4. 可视化配置 ---
earth_colors <- c(
  "Global Average" = "#000000",
  "Beijing"        = "#A63603", 
  "Heilongjiang"   = "#238B45", 
  "Hunan"          = "#810F7C", 
  "Phonsavan"      = "#045A8D", 
  "Karawang"       = "#8C510A"  
)

city_levels <- c("Global Average", "Heilongjiang", "Beijing", "Hunan", "Phonsavan", "Karawang")

# --- 5. 生成趋势线图 ---
for(v in c("TMIN", "TMAX")) {
  plot_df <- combined_all %>% 
    filter(Variable == v) %>%
    mutate(City = factor(City, levels = city_levels))
  
  p <- ggplot(plot_df, aes(x = Year, y = Value, color = City)) +
    geom_line(aes(linewidth = (City == "Global Average")), alpha = 0.8) +
    scale_y_continuous(limits = c(0, 35), breaks = seq(0, 35, 5)) +
    scale_x_continuous(breaks = seq(1980, 2020, 10)) +
    scale_linewidth_manual(values = c("TRUE" = 1.2, "FALSE" = 0.6), guide = "none") +
    scale_color_manual(values = earth_colors) +
    labs(title = paste(v, "Surface Temperature Trends (JAS)"),
         subtitle = "Data source: CRU TS v4.09 downscaled via WorldClim 2.1",
         x = "Year", y = "Temperature (°C)", color = NULL) +
    theme_bw() +
    theme(legend.position = "bottom", panel.grid.minor = element_blank()) +
    guides(color = guide_legend(nrow = 1))

  ggsave(file.path(result_dir, paste0("Fig_Trend_JAS_", v, ".pdf")), plot = p, width = 10, height = 6)
}

# --- 6. 统计分析与柱状图 ---
stats_df <- combined_all %>%
  group_by(Variable, City) %>%
  do(tidy(lm(Value ~ Year, data = .))) %>%
  filter(term == "Year") %>%
  mutate(
    Warming_Rate_10yr = estimate * 10,
    sig_label = case_when(
      p.value < 0.01 ~ "**",
      p.value < 0.05 ~ "*",
      TRUE ~ ""
    ),
    City = factor(City, levels = city_levels)
  )

p_stats <- ggplot(stats_df, aes(x = City, y = Warming_Rate_10yr, fill = Variable)) +
  geom_col(position = position_dodge(width = 0.8), width = 0.7, color = "black", linewidth = 0.2) +
  geom_text(aes(label = sig_label), 
            position = position_dodge(width = 0.8), 
            vjust = ifelse(stats_df$Warming_Rate_10yr > 0, -0.2, 1.2), size = 5) +
  scale_fill_manual(values = c("TMIN" = "#1B7837", "TMAX" = "#A56574")) + 
  labs(title = "Decadal Warming Rates (JAS, 1980-2020)",
       y = "Warming Rate (°C / 10yr)", x = NULL) +
  theme_bw() +
  theme(axis.text.x = element_text(angle = 30, hjust = 1))

ggsave(file.path(result_dir, "Fig_Stats_Warming_Rates.pdf"), plot = p_stats, width = 10, height = 6)

# --- 7. 导出汇总数据 ---
final_summary_table <- stats_df %>%
  select(Variable, City, Slope_Yearly = estimate, Warming_Rate_10yr, P_Value = p.value, Significance = sig_label) %>%
  arrange(Variable, City)

write.csv(final_summary_table, file.path(result_dir, "Temperature_Trend_Summary.csv"), row.names = FALSE)

message("Analysis Complete. Results saved in: ", result_dir)