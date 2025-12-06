# 安装和加载必要的包
if (!require("raster")) install.packages("raster")
if (!require("sf")) install.packages("sf")
if (!require("ggplot2")) install.packages("ggplot2")
if (!require("cowplot")) install.packages("cowplot")
if (!require("dplyr")) install.packages("dplyr")


library(raster)
library(sf)
library(ggplot2)
library(cowplot)
library(dplyr)




setwd("F:/05paper/1data/00writedata/3WA/1正确")

# 读取 LAI 栅格
lai_files <- list.files(pattern = "\\.tif$", full.names = TRUE)
lai_stack <- stack(sort(lai_files))

# 读取世界边界
world_path <- "F:/05paper/1data/00writedata/0绘图/4边界/word_wn.shp"
world <- st_read(world_path, quiet = TRUE)

# 罗宾逊投影
robin_proj <- "+proj=robin +lon_0=0 +x_0=0 +y_0=0 +datum=WGS84 +units=m +no_defs"
world_robin <- st_transform(world, robin_proj)

# 创建罗宾逊投影的外框
create_robin_outline <- function() {
  lons <- seq(-180, 180, by = 1)
  lats <- rep(c(-90, 90), each = length(lons))
  lons <- c(lons, lons)
  
  # 创建上下边界
  top_boundary <- data.frame(lon = seq(-180, 180, by = 1), lat = 90)
  bottom_boundary <- data.frame(lon = seq(-180, 180, by = 1), lat = -90)
  
  # 创建左右边界
  left_boundary <- data.frame(lon = -180, lat = seq(-90, 90, by = 1))
  right_boundary <- data.frame(lon = 180, lat = seq(-90, 90, by = 1))
  
  # 合并所有边界点
  boundary_points <- rbind(top_boundary, right_boundary, bottom_boundary, left_boundary)
  
  # 转换为sf对象
  boundary_sf <- st_as_sf(boundary_points, coords = c("lon", "lat"), crs = 4326)
  boundary_robin <- st_transform(boundary_sf, robin_proj)
  
  # 创建凸包作为外框
  outline <- st_convex_hull(st_union(boundary_robin))
  return(outline)
}

robin_outline <- create_robin_outline()

# 经纬线
meridians <- seq(-180, 180, 30)
parallels <- seq(-60, 90, 30)
grid_lines <- expand.grid(lon = meridians, lat = parallels)
grid_sf <- st_as_sf(grid_lines, coords = c("lon", "lat"), crs = 4326)
grid_robin <- st_transform(grid_sf, robin_proj)

# 趋势计算
time <- 1:nlayers(lai_stack)

calc_trend <- function(x) {
  if (sum(!is.na(x)) < 3) return(c(NA, NA))
  x_valid <- x[!is.na(x)]
  t_valid <- time[!is.na(x)]
  if (sd(x_valid) == 0) return(c(0,1))
  fit <- lm(x_valid ~ t_valid)
  c(coef(fit)[2], summary(fit)$coefficients[2,4])
}

cat("计算趋势...\n")
trend_stack <- calc(lai_stack, calc_trend)
slope_raster <- trend_stack[[1]]
pval_raster <- trend_stack[[2]]

# 提取数据
slope_df <- as.data.frame(slope_raster, xy = TRUE)
pval_df <- as.data.frame(pval_raster, xy = TRUE)
df <- merge(slope_df, pval_df, by = c("x", "y"))
names(df) <- c("x", "y", "slope", "pval")
df$significant <- df$pval < 0.05

# 计算显著性像素比例
sig_pct <- round(sum(df$significant, na.rm = TRUE) / sum(!is.na(df$significant)) * 100, 1)

# 投影
df_sf <- st_as_sf(df, coords = c("x", "y"), crs = 4326)
df_robin <- st_transform(df_sf, robin_proj)
coords <- st_coordinates(df_robin)
df_plot <- cbind(data.frame(x = coords[,1], y = coords[,2]), st_drop_geometry(df_robin))

# 颜色
#custom_colors <- c(
#"#08519C", "#3182BD", "#6BAED6", "#9ECAE1", "#C6DBEF",
#"#FFFFFF",
#"#FCBBA1", "#FC9272", "#FB6A4A", "#EF3B2C", "#CB181D"
#)
# 调整颜色顺序为：红（正趋势）→ 白 → 蓝（负趋势）
#custom_colors <- c(
#"#CB181D", "#EF3B2C", "#FB6A4A", "#FC9272", "#FCBBA1",  # 红色系（暖色）
#"#FFFFFF",                                              # 白色（中性）
#"#C6DBEF", "#9ECAE1", "#6BAED6", "#3182BD", "#08519C"   # 蓝色系（冷色）
#)
# 定义颜色梯度（红→白→蓝）
custom_colors <- c(
  # 红色系（暖色）
  "#99000D", "#CB181D", "#EF3B2C", "#FB6A4A", "#FC9272",
  
  "#FDD0B8",  # 极浅粉红
  "#C4E1FF",  # 极浅蓝
  
  # 蓝色系（冷色）
  "#7BAFD4", "#5A8EC9", "#3A7EBE", "#1A6EB3", "#004D8B"
)

slope_limit <- 20

# 1. 首先设置全局主题（只需设置一次）
theme_set(
  theme_void() +
    theme(
      text = element_text(family = "serif"),  # 全局设置serif字体
      plot.title = element_text(size = 35, hjust = 0.5, face = "bold"),
      panel.background = element_rect(fill = "white", color = NA),
      plot.background = element_rect(fill = "white", color = NA),
      legend.position = "bottom",
      legend.margin = margin(t = 10, b = 10)
    )
)

# 2. 主图（自动继承全局字体设置）
main_plot <- ggplot() +
  geom_tile(data = df_plot[!is.na(df_plot$slope), ], 
            aes(x = x, y = y, fill = slope),
            width = 50000, height = 50000) +
  
  geom_sf(data = robin_outline, 
          fill = NA, color = "black", linewidth = 1.2) +
  
  geom_sf(data = world_robin, 
          fill = NA, color = "black", linewidth = 0.8) +
  
  scale_fill_gradientn(
    colors = custom_colors,
    limits = c(-slope_limit, slope_limit),
    guide = guide_colorbar(
      title = expression(WA~Trend~(mm~a^-1)),
      title.position = "top",
      title.hjust = 1.2,
      barwidth = unit(16, "cm"),
      barheight = unit(1.0, "cm"),
      title.theme = element_text(size = 35),
      label.theme = element_text(size = 30)
    )
  ) +
  labs(title = "Historical WA Trend")

# 3. 小图（自动继承全局字体设置）
sig_plot <- ggplot() +
  geom_sf(data = robin_outline, fill = "white", color = "black", linewidth = 1.0) +
  geom_sf(data = world_robin, fill = "white", color = "black", linewidth = 0.5) +
  geom_tile(data = df_plot[df_plot$significant, ], 
            aes(x = x, y = y), fill = "grey30", alpha = 0.6, 
            width = 50000, height = 50000) +
  
  annotate("text",
           x = -Inf,     # 贴紧左侧边界
           y = Inf,      # 贴紧上边界
           label = paste0(sig_pct, "%"),
           hjust = -0.3, # 负值使文本向左溢出（可视情况调整）
           vjust = 5.5,  # 正值使文本向下移动（可视情况调整）
           size = 8,
           color = "black",
           family = "serif",  # 关键修改：指定serif字体
           fontface = "bold") +
  theme_void() +
  theme(
    text = element_text(family = "serif"),  # 全局serif字体
    legend.position = "none",
    panel.background = element_rect(fill = "transparent", color = NA),
    plot.background = element_rect(fill = "transparent", color = NA),
    plot.margin = margin(10, 10, 10, 10)  # 增加边距确保标签可见
  )

# 4. 组合图（不再需要单独设置字体）
final_plot <- ggdraw() +
  draw_plot(main_plot) +
  draw_plot(sig_plot, 
            x = 0.05, y = 0.1, 
            width = 0.35, height = 0.35)


# 保存
ggsave("图1dWAI_Trend_Map_H.png", final_plot, width = 12, height = 8, dpi = 300)
cat("保存至: 44年WA_Trend_Map_H.png\n")

print(final_plot)

cat("\n=== 统计信息 ===\n")
cat("全局平均 LAI 趋势:", slope_df, "per year\n")
cat("显著像素比例:", sig_pct, "%\n")

# 导出WA斜率TIF文件
output_dir <- "F:/05paper/1data/000国庆绘图/图1"
if (!dir.exists(output_dir)) {
  dir.create(output_dir, recursive = TRUE)
}

# 导出斜率栅格
output_path <- file.path(output_dir, "图1d历史WA斜率.tif")
writeRaster(slope_raster, output_path, overwrite = TRUE)

cat("LAI斜率栅格已保存至:", output_path, "\n")

