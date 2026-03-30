library(terra)
library(ggplot2)
library(dplyr)
library(tidyterra)
library(ggnewscale)
library(scatterpie)
library(tidyr)
library(scales) 

# --- 1. 配置路径与范围 (已修改为相对路径) ---
data_dir      <- "../data/rawdata"   # 使用相对路径向上跳一级
result_dir    <- "../results"        # 结果存放在同级 results
raw_data_path <- file.path(data_dir, "rawdata.csv")

# 自动创建结果目录，防止报错
if (!dir.exists(result_dir)) dir.create(result_dir, recursive = TRUE)

# 定义目标区域范围 [xmin, xmax, ymin, ymax]
target_extent <- ext(80, 150, -10, 60)

# --- 2. 准备背景气候数据 ---
# 修改匹配模式，确保能识别 wc2.1_cruts 开头的文件
all_files <- list.files(data_dir, pattern = "wc2.1_cruts.*\\.tif$", full.names = TRUE)

# 增加安全检查：如果没找到文件则停止执行
if (length(all_files) == 0) stop("未在数据目录中找到 .tif 气候文件，请检查路径。")

file_info <- data.frame(
  path = all_files,
  # 优化正则匹配，兼容更多命名格式
  year = as.numeric(regmatches(basename(all_files), regexpr("\\d{4}", basename(all_files)))),
  month = as.numeric(sub(".*-(\\d{2})\\.tif$", "\\1", basename(all_files)))
) %>% filter(year >= 1980, year <= 2020, month %in% c(7, 8, 9))

message(paste("正在处理并裁剪", nrow(file_info), "个气候背景数据文件..."))
tmin_stack <- rast(file_info$path)
tmin_cropped <- crop(tmin_stack, target_extent)
tmin_mean <- mean(tmin_cropped, na.rm = TRUE)

# 单位处理 (CRU 原始数据常以 0.1°C 为单位，转换回 °C)
if(global(tmin_mean, "max", na.rm=TRUE) > 70) tmin_mean <- tmin_mean / 10

# --- 3. 样本数据筛选与提取 ---
samples <- read.csv(raw_data_path) %>%
  filter(longitude >= 80 & longitude <= 150, 
         latitude >= -10 & latitude <= 60)

points_vect <- vect(samples, geom = c("longitude", "latitude"), crs = "EPSG:4326")
extracted_values <- terra::extract(tmin_mean, points_vect)
# 注意：extract 返回的第一列是 ID，第二列才是值
samples$extracted_tmin <- extracted_values[, 2]

# --- 4. 绘制区域分布图 ---
t_min_val <- as.numeric(global(tmin_mean, "min", na.rm = TRUE))
t_max_val <- as.numeric(global(tmin_mean, "max", na.rm = TRUE))

p_map <- ggplot() +
  geom_spatraster(data = tmin_mean) +
  scale_fill_gradientn(
    colors = c("#5B99C2", "#91CFE2", "#C6E8F0", "#F6F6A0", "#FDCF76", "#F99A48"),
    values = rescale(c(t_min_val, 15, 17, 19, 21, 23, 25, t_max_val)),
    name = "Mean Tmin (°C)",
    na.value = "transparent"
  ) +
  new_scale_fill() + 
  geom_jitter(data = samples, 
              aes(x = longitude, y = latitude, fill = genotype), 
              shape = 21, size = 1.5, alpha = 0.9, color = "black", stroke = 0.4,
              width = 0.6, height = 0.6) +  
  scale_fill_manual(values = c("Hap1" = "#dce056", "Hap2" = "#41c3a5", "Hap3" = "#2382e1"),
                    name = "Genotype") +
  coord_sf(xlim = c(80, 150), ylim = c(-10, 60), expand = FALSE) +
  labs(
    title = "Rice Sample Distribution vs. Night-time Tmin",
    subtitle = "JAS Average (1980-2020) | 15-25°C Range Enhanced",
    x = "Longitude", y = "Latitude"
  ) +
  theme_bw() +
  theme(panel.grid = element_blank())

ggsave(file.path(result_dir, "Regional_Rice_Tmin_Map_JAS.pdf"), p_map, width = 10, height = 8)

# --- 5. 基因型内部的 Tmin 分布分析 ---
hap_tmin_dist <- samples %>%
  filter(!is.na(extracted_tmin)) %>%
  mutate(tmin_bin = cut(extracted_tmin, 
                        breaks = c(-Inf, 17, 19, 21, 23, Inf), 
                        labels = c("< 17°C", "17-19°C", "19-21°C", "21-23°C", "> 23°C"),
                        include.lowest = TRUE)) %>%
  group_by(genotype, tmin_bin) %>%
  summarise(count = n(), .groups = 'drop') %>%
  group_by(genotype) %>%
  mutate(proportion = count / sum(count))

earth_colors <- c("< 17°C"="#4A5D23", "17-19°C"="#A68630", "19-21°C"="#D9B382", "21-23°C"="#8C4433", "> 23°C"="#59302D")

p_tmin_bars <- ggplot(hap_tmin_dist, aes(x = genotype, y = proportion, fill = tmin_bin)) +
  geom_col(position = "fill", width = 0.7, color = "white", linewidth = 0.3) +
  geom_text(aes(label = ifelse(proportion > 0.04, percent(proportion, accuracy = 1), "")), 
            position = position_stack(vjust = 0.5), size = 3.5, color = "white", fontface = "bold") +
  scale_y_continuous(labels = percent, expand = expansion(mult = c(0, 0.05))) +
  scale_fill_manual(values = earth_colors, name = "Mean Tmin Range") +
  labs(title = "Tmin Environmental Preference (JAS)", x = "Genotype", y = "Proportion (%)") +
  theme_minimal() +
  theme(legend.position = "bottom")

ggsave(file.path(result_dir, "Genotype_Tmin_Preference_Bars.pdf"), p_tmin_bars, width = 9, height = 7)

message("分析完成，结果已保存至 results 目录。")