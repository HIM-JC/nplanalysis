# 加载所需的包
library(ggplot2)  
library(pheatmap)  
library(readxl)
library(ComplexHeatmap)
library(circlize)

# 读取数据
d = read.csv("E:/一洋文章/数据/Proteomics/Proteomic data.csv", row.names = 1) 

# 数据预处理
d[is.na(d)] <- 0
d = t(d)  

# 标准化数据
d_scaled <- as.data.frame(scale(d))
d = scale(d)  
d = t(d)  
d = as.data.frame(d)  

# 移除全是NA的行
d <- d[!rowSums(is.na(d)) == ncol(d), ]  
d[is.na(d)] <- 0

# 创建注释信息
annotation_col = data.frame(
  GROUP = factor(
    c(rep("F123", 3), rep("F456", 3), rep("T123", 3), rep("T456", 3)), 
    levels = c("F123", "F456", "T123", "T456")
  )
) 
row.names(annotation_col) <- colnames(d)  

# 创建颜色方案
col1 <- colorRampPalette(c("#2C6DA5", "white", "#ff5151"))

# 定义注释颜色
annotation_colors <- list(
  GROUP = c(
    F123 = "#66C2A5",  # 蓝绿色
    F456 = "#FC8D62",  # 橙色
    T123 = "#7570B3",  # 深紫色
    T456 = "#E78AC3"   # 粉色
  )
)

# 创建热图注释
ha <- HeatmapAnnotation(
  df = annotation_col,
  col = annotation_colors,
  annotation_name_side = "left"
)

# 绘制热图（让包自动优化）
heatmap <- Heatmap(
  as.matrix(d),  
  cluster_rows = TRUE,  
  cluster_columns = FALSE,  
  show_column_names = FALSE,
  show_row_names = FALSE,
  top_annotation = ha,  
  column_title = NULL,  
  show_heatmap_legend = TRUE,  
  heatmap_legend_param = list(
    title = "Expression", 
    color_bar = "continuous", 
    legend_height = unit(3, "cm"), 
    legend_width = unit(1, "cm")
  ),
  col = col1(400)
)

# 绘制最终热图
draw(
  heatmap, 
  heatmap_legend_side = "right", 
  annotation_legend_side = "bottom",
  merge_legend = TRUE
)

# 保存为PDF
pdf("E:/一洋文章/数据/Proteomics/Proteomic data_heatmap.pdf", width = 10, height = 6)
draw(
  heatmap, 
  heatmap_legend_side = "right", 
  annotation_legend_side = "bottom",
  merge_legend = TRUE
)
dev.off()


# PCA分析
# 使用转置后的数据，行为样本，列为蛋白
pca_data <- t(d)  # 转置数据，使行为样本

# 执行PCA分析
pca_result <- prcomp(pca_data, scale. = TRUE, center = TRUE)

# 计算方差解释度
pca_var <- pca_result$sdev^2
pca_var_per <- round(pca_var/sum(pca_var)*100, 1)

# 创建分组信息
sample_names <- colnames(d)
group_info <- data.frame(
  Sample = sample_names,
  Group = factor(
    c(rep("G1", 3), rep("G2", 3), rep("G3", 3), rep("G4", 3)),
    levels = c("G1", "G2", "G3", "G4")
  )
)

# 提取PCA坐标
pca_coords <- as.data.frame(pca_result$x)
pca_coords$Sample <- rownames(pca_coords)
pca_coords <- merge(pca_coords, group_info, by = "Sample")

# 定义颜色方案
group_colors <- c(
  G1 = "#66C2A5",  # 蓝绿色
  G2 = "#FC8D62",  # 橙色  
  G3 = "#7570B3",  # 深紫色
  G4 = "#E78AC3"   # 粉色
)

# 绘制PCA图（去掉文字标签）
pca_plot <- ggplot(pca_coords, aes(x = PC1, y = PC2, color = Group)) +
  geom_point(size = 4, alpha = 0.8) +
  scale_color_manual(values = group_colors) +
  labs(
    x = paste0("PC1 (", pca_var_per[1], "%)"),
    y = paste0("PC2 (", pca_var_per[2], "%)"),
    title = "PCA Analysis of Proteomic Data",
    color = "Group"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(hjust = 0.5, size = 14, face = "bold"),
    panel.grid.major = element_line(color = "grey90"),
    panel.grid.minor = element_blank(),
    legend.position = "right"
  ) +
  stat_ellipse(level = 0.95, linetype = 2, size = 0.5)  # 添加95%置信椭圆

# 显示PCA图
print(pca_plot)

# 保存PCA图为PDF
pdf("E:/一洋文章/数据/Proteomics/Proteomic data_PCA.pdf", width = 8, height = 6)
print(pca_plot)
dev.off()

# 保存PCA图为PDF
pdf("E:/一洋文章/数据/Proteomics/Proteomic data_PCA.pdf", width = 8, height = 6)
print(pca_plot)
dev.off()

# 保存PCA图为PDF
pdf("E:/一洋文章/数据/Proteomics/Proteomic data_PCA.pdf", width = 8, height = 6)
print(pca_plot)
dev.off()

# 保存PCA图为PDF
pdf("E:/一洋文章/数据/Proteomics/Proteomic data_PCA.pdf", width = 8, height = 6)
print(pca_plot)
dev.off()

