import matplotlib.pyplot as plt
import geopandas as gpd
import pandas as pd
from shapely.geometry import Point
import os

# --- 1. 路径处理 ---
script_dir = os.path.dirname(os.path.abspath(__file__))
# 定义项目根目录 
root_dir = os.path.dirname(script_dir)
# 定义数据目录
data_dir = os.path.join(root_dir, "data", "rawdata")
# 定义结果输出目录
result_dir = os.path.join(root_dir, "results")

if not os.path.exists(result_dir):
    os.makedirs(result_dir)

# --- 2. 准备样本数据 ---
data = {
    'City': ['Karawang', 'Beijing', 'Heilongjiang', 'Hunan', 'Phonsavan'],
    'Lat': [-6.31, 40.11, 47.25, 29.03, 19.45],
    'Lon': [107.30, 116.22, 132.62, 111.68, 103.22]
}
df = pd.DataFrame(data)
geometry = [Point(xy) for xy in zip(df['Lon'], df['Lat'])]
gdf = gpd.GeoDataFrame(df, geometry=geometry, crs="EPSG:4326")

# --- 3. 读取本地地图数据 (不再依赖网络) ---
# 使用我们之前提取到 rawdata 的地图压缩包
shapefile_path = os.path.join(data_dir, "ne_110m_admin_0_countries.zip")

try:
    # GeoPandas 可以直接读取 zip 压缩包内的矢量数据
    world = gpd.read_file(f"zip://{shapefile_path}")
except Exception as e:
    print(f"错误: 无法读取本地地图数据，请确认文件存在于 {shapefile_path} \n{e}")
    exit()

# --- 4. 绘图配置 ---
plt.rcParams['pdf.fonttype'] = 42
plt.rcParams['font.family'] = 'sans-serif'

fig, ax = plt.subplots(figsize=(12, 7))
ax.set_facecolor('#f0f8ff') # 浅蓝色背景代表海洋

# 绘制陆地
world.plot(ax=ax, color='#ffffff', edgecolor='#666666', linewidth=0.4)

# 绘制水稻样点
gdf.plot(ax=ax, color='#d90429', markersize=60, edgecolors='black', linewidth=0.5, zorder=5)

# 动态添加标注
for x, y, label in zip(gdf.geometry.x, gdf.geometry.y, gdf.City):
    ax.annotate(label, xy=(x, y), xytext=(5, 5), 
                textcoords="offset points", fontsize=9, 
                fontweight='bold', color='#2b2d42')

# 设置显示范围 (东亚及东南亚核心区)
ax.set_xlim(80, 160)
ax.set_ylim(-20, 60)

# 设置轴标签
ax.set_xlabel("Longitude", fontsize=10)
ax.set_ylabel("Latitude", fontsize=10)
ax.set_title('Geographic Distribution of Selected Rice Research Sites', fontsize=12, pad=15)

# --- 5. 保存结果 ---
save_path = os.path.join(result_dir, '01_rice_map.pdf')
plt.savefig(save_path, format='pdf', bbox_inches='tight', dpi=300)

print(f"脚本运行成功！")