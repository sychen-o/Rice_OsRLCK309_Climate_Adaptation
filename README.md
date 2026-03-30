# Rice_OsRLCK309_Climate_Adaptation

这是一个用于解析水稻基因 **OsRLCK309** 及其单倍型（Haplotypes）在气候驱动下演化机制的分析流程。本项目整合了 1980-2020 年的历史气候数据与全球水稻样本的遗传分布信息。

## 研究背景
本项目重点关注水稻生长季（7月-9月，JAS）的最低温（Tmin）压力。通过建立趋势回归模型和基因型-环境关联分析（GEA），揭示了不同单倍型在应对全球变暖及夜间低温压力下的地理分布偏好。

## 目录结构
```text
.
├── data/
│   └── rawdata/           # 原始数据存放处 (TIFF栅格, CSV样本, 地图矢量包)
├── script/                # 分析脚本 (Python & R)
│   ├── 01_rice_map.py     # 研究区域与采样点地理制图
│   ├── 02_temp_trends.R   # 1980-2020 增温率与趋势分析
│   ├── 03_cold_stress.R   # 基于 NASA POWER 的冷害天数统计
│   ├── 04_stability.R     # 气温稳定性 (CV) 建模
│   └── 05_gea_analysis.R  # 基因型-环境关联空间挖掘
├── results/               # 自动生成的结果图表 (PDF, CSV)
└── README.md              # 项目说明文档

环境要求
Python (v3.9+)
主要用于地理空间制图。所需库：
geopandas, matplotlib, pandas, shapely

R (v4.3+)
主要用于气候栅格计算与统计建模。所需库：
terra, ggplot2, dplyr, tidyterra, nasapower, broom, scales

## 快速开始

### 1. 环境准备 (建议)
在开始前，请确保安装了所有必要的依赖：
# R 环境安装
Rscript -e "install.packages(c('terra', 'ggplot2', 'dplyr', 'tidyterra', 'nasapower', 'broom', 'scales'))"

# Python 环境安装
pip install geopandas matplotlib pandas shapely rasterio

### 2. 运行分析
请在项目根目录 (Rice_OsRLCK309_Climate_Adaptation/) 下按顺序执行：

# 步骤 1: 地理制图
python3 script/01_rice_map.py

# 步骤 2: 气象趋势与冷害分析 (1980-2020)
Rscript script/02_temperature_trends.R
Rscript script/03_cold_stress.R

# 步骤 3: 稳定性建模与 GEA 关联
Rscript script/04_stability.R
Rscript script/05_gea_analysis.R

数据来源
WorldClim 2.1 / CRU TS v4.09: 历史月尺度气温数据 (2.5 arc-minutes)。

NASA POWER: 每日 2m 气象监测数据 (用于冷害天数统计)。

Natural Earth: 公共领域矢量地图数据。

原始的气候数据（.tif 文件）因容量限制而未包含在本库中。请从 【WorldClim/CRU】 下载这些文件，并在运行脚本前将其放置于 data/rawdata/ 目录下。

联系方式
作者: [陈思宇]

机构: [JC Club]

邮箱: [sychen2005@suda.stu.edu.cn]
