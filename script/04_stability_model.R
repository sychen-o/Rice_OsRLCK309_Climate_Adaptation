# 加载必要的库
library(terra)
library(ggplot2)
library(dplyr)
library(broom)

# --- 1. 配置路径  ---
base_dir   <- ".." 
data_dir   <- file.path(base_dir, "data", "rawdata") 
result_dir <- file.path(base_dir, "results")

# 自动创建结果目录
if (!dir.exists(result_dir)) dir.create(result_dir, recursive = TRUE)

# --- 2. 数据提取函数 ---
get_seasonal_data <- function(mode = "city", city_name = NULL, lon = NULL, lat = NULL, target_months = c(7,8,9)) {

  month_pattern <- paste(sprintf("%02d", target_months), collapse = "|")
  
  # 修改点：匹配实际的文件名格式 wc2.1_cruts...
  pattern_str <- paste0("wc2.1_cruts4.09_2.5m_tmin_.*-(", month_pattern, ")\\.tif$")
  
  all_files <- list.files(data_dir, pattern = pattern_str, full.names = TRUE)
  
  if (length(all_files) == 0) {
    warning(paste("未在", data_dir, "找到匹配的文件，请检查路径。"))
    return(NULL)
  }
  
  file_info <- data.frame(
    path = all_files,
    # 提取年份：匹配 4 位数字
    year = as.numeric(regmatches(basename(all_files), regexpr("\\d{4}", basename(all_files)))),
    # 提取月份：匹配文件名末尾的两位数字
    month = as.numeric(sub(".*-(\\d{2})\\.tif$", "\\1", basename(all_files)))
  ) %>% filter(year >= 1980, year <= 2020)
  
  years <- sort(unique(file_info$year))
  res_list <- list()
  
  if(mode == "city") {
    point <- vect(matrix(c(lon, lat), ncol=2), crs="EPSG:4326")
    message(paste("Processing City:", city_name))
  } else {
    message("Processing Global Average...")
  }
  
  for (yr in years) {
    yr_files <- file_info %>% filter(year == yr)
    if (nrow(yr_files) < length(target_months)) next
    
    s_seasonal <- mean(rast(yr_files$path), na.rm = TRUE)
    
    if(mode == "city") {
      temp_val <- as.numeric(terra::extract(s_seasonal, point, buffer = 5000, fun = mean, na.rm = TRUE)[1, -1])
      current_name <- city_name
    } else {
      temp_val <- as.numeric(global(s_seasonal, fun = "mean", na.rm = TRUE)[1,1])
      current_name <- "Global_Average"
    }
    
    # 自动纠正 CRU 数据缩放倍数
    if(!is.na(temp_val) && abs(temp_val) > 70) temp_val <- temp_val / 10
    
    res_list[[length(res_list) + 1]] <- data.frame(Year = yr, tmin = temp_val, City = current_name)
  }
  
  return(bind_rows(res_list))
}

# --- 3. 运行任务 ---

config <- list(
  list(name="Beijing",      lon=116.22, lat=40.11),
  list(name="Heilongjiang", lon=132.62, lat=47.25),
  list(name="Hunan",        lon=111.68, lat=29.03),
  list(name="Phonsavan",    lon=103.22, lat=19.45),
  list(name="Karawang",     lon=107.30, lat=-6.31)
)

all_cities_df <- data.frame() 

for(item in config) {
  city_df <- get_seasonal_data(mode = "city", city_name = item$name, lon = item$lon, lat = item$lat)
  if(!is.null(city_df)) all_cities_df <- rbind(all_cities_df, city_df)
}

global_result <- get_seasonal_data(mode = "global")
combined_df <- bind_rows(all_cities_df, global_result)

# --- 4. 计算与保存 ---
if(nrow(combined_df) > 0) {
  cv_summary <- combined_df %>%
    group_by(City) %>%
    summarise(
      Mean_Tmin  = mean(tmin, na.rm = TRUE),
      SD_Tmin    = sd(tmin, na.rm = TRUE),
      CV_Percent = (sd(tmin, na.rm = TRUE) / mean(tmin, na.rm = TRUE)) * 100
    ) %>%
    arrange(desc(abs(CV_Percent)))

  print(cv_summary)
  
  write.csv(cv_summary, file.path(result_dir, "Tmin_JAS_Global_City_CV.csv"), row.names = FALSE)
}