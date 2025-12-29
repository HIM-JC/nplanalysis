# 加载所需的包
library(ggplot2)
library(reshape2)
library(ggforce)  # 用于绘制圆形

# 读取数据
data <- read.csv("E:/一洋文章/数据/Proteomics/Proteomic data.csv", row.names = 1)

# 将数据转换为二进制矩阵（检测到=1，未检测到=0）
binary_data <- as.matrix(!is.na(data) & data > 0)
binary_data <- binary_data * 1  # 转换为0和1

# 计算Jaccard相似性矩阵的函数
calculate_jaccard <- function(binary_matrix) {
  n_samples <- ncol(binary_matrix)
  jaccard_matrix <- matrix(0, nrow = n_samples, ncol = n_samples)
  colnames(jaccard_matrix) <- colnames(binary_matrix)
  rownames(jaccard_matrix) <- colnames(binary_matrix)
  
  for (i in 1:n_samples) {
    for (j in 1:n_samples) {
      # 计算两个样本的交集和并集
      intersection <- sum(binary_matrix[, i] & binary_matrix[, j])
      union <- sum(binary_matrix[, i] | binary_matrix[, j])
      
      # 计算Jaccard指数
      if (union == 0) {
        jaccard_matrix[i, j] <- 0
      } else {
        jaccard_matrix[i, j] <- intersection / union
      }
    }
  }
  return(jaccard_matrix)
}

# 计算Jaccard相似性矩阵
jaccard_matrix <- calculate_jaccard(binary_data)

# 将矩阵转换为长格式
jaccard_melted <- melt(jaccard_matrix)
colnames(jaccard_melted) <- c("Sample1", "Sample2", "Jaccard")

# 转换为因子以保持正确的顺序
jaccard_melted$Sample1 <- factor(jaccard_melted$Sample1, levels = colnames(jaccard_matrix))
jaccard_melted$Sample2 <- factor(jaccard_melted$Sample2, levels = rev(colnames(jaccard_matrix)))

# 添加数值标签位置信息
jaccard_melted$x_pos <- as.numeric(jaccard_melted$Sample1)
jaccard_melted$y_pos <- as.numeric(jaccard_melted$Sample2)

# 绘制圆形热图（无数字标签版本）
p <- ggplot(jaccard_melted, aes(x = Sample1, y = Sample2)) +
  # 绘制圆形，半径与Jaccard值成正比
  geom_circle(aes(x0 = x_pos, y0 = y_pos, r = Jaccard * 0.35, fill = Jaccard), 
              color = "black", linewidth = 0.3) +
  # 设置颜色梯度
  scale_fill_gradient2(low = "white", mid = "yellow", high = "red",
                       midpoint = 0.5, 
                       limits = c(0, 1),
                       name = "Jaccard Index",
                       guide = guide_colorbar(barwidth = 1, barheight = 10)) +
  # 坐标轴设置
  scale_x_discrete(expand = expansion(mult = 0.15)) +
  scale_y_discrete(expand = expansion(mult = 0.15)) +
  coord_fixed(ratio = 1) +  # 保持1:1比例
  # 标题和标签
  labs(title = "Sample Similarity Heatmap (Jaccard Index)",
       subtitle = "Circle size and color represent Jaccard similarity",
       x = "", 
       y = "") +
  # 主题设置 - 去除所有边框
  theme_minimal() +
  theme(
    plot.title = element_text(hjust = 0.5, face = "bold", size = 14),
    plot.subtitle = element_text(hjust = 0.5, size = 10, color = "gray40"),
    axis.text.x = element_text(angle = 45, hjust = 1, size = 10, face = "bold"),
    axis.text.y = element_text(size = 10, face = "bold"),
    axis.title = element_text(face = "bold"),
    panel.grid.major = element_blank(),
    panel.grid.minor = element_blank(),
    panel.border = element_blank(),  # 去除面板边框
    plot.background = element_blank(),  # 去除绘图区域背景边框
    panel.background = element_blank(),  # 去除面板背景边框
    plot.margin = margin(1, 1, 1, 1, "cm"),
    legend.position = "right",
    legend.title = element_text(face = "bold", size = 10),
    legend.text = element_text(size = 9),
    legend.background = element_blank(),  # 去除图例背景边框
    legend.key = element_blank()  # 去除图例键边框
  )

# 显示图形
print(p)

# 保存图形
ggsave("E:/一洋文章/数据/Proteomics/Jaccard_circular_heatmap_clean.png", 
       plot = p, 
       width = 12, 
       height = 10, 
       dpi = 300,
       bg = "white")

# 可选：保存高分辨率PDF版本
ggsave("E:/一洋文章/数据/Proteomics/Jaccard_circular_heatmap_clean.pdf", 
       plot = p, 
       width = 12, 
       height = 10)

# 输出Jaccard矩阵统计信息
cat("Jaccard相似性矩阵统计:\n")
cat("最小值:", min(jaccard_matrix), "\n")
cat("最大值:", max(jaccard_matrix), "\n")
cat("平均值:", mean(jaccard_matrix), "\n")
cat("中位数:", median(jaccard_matrix), "\n")

# 保存Jaccard矩阵数据
write.csv(jaccard_matrix, "E:/一洋文章/数据/Proteomics/Jaccard_similarity_matrix.csv")

cat("\n图形已保存到: E:/一洋文章/数据/Proteomics/Jaccard_circular_heatmap_clean.png\n")

# 计算每个样本鉴定的蛋白数目
protein_counts <- colSums(binary_data)

# 将结果转换为数据框便于查看和保存
protein_counts_df <- data.frame(
  Sample = names(protein_counts),
  Protein_Count = protein_counts,
  row.names = NULL
)

# 按蛋白数目降序排列
protein_counts_df <- protein_counts_df[order(-protein_counts_df$Protein_Count), ]

# 显示结果
cat("各样本鉴定蛋白数目统计:\n")
print(protein_counts_df)

# 基本统计信息
cat("\n鉴定蛋白数目统计摘要:\n")
cat("最小值:", min(protein_counts), "\n")
cat("最大值:", max(protein_counts), "\n")
cat("平均值:", round(mean(protein_counts), 1), "\n")
cat("中位数:", median(protein_counts), "\n")
cat("标准差:", round(sd(protein_counts), 1), "\n")

# 保存结果到CSV文件
write.csv(protein_counts_df, 
          "E:/一洋文章/数据/Proteomics/protein_counts_per_sample.csv", 
          row.names = FALSE)

# 可视化鉴定蛋白数目分布
library(ggplot2)

p_count <- ggplot(protein_counts_df, aes(x = reorder(Sample, -Protein_Count), y = Protein_Count)) +
  geom_bar(stat = "identity", fill = "steelblue", alpha = 0.8) +
  geom_text(aes(label = Protein_Count), vjust = -0.5, size = 3) +
  labs(title = "各样本鉴定蛋白数目",
       x = "样本",
       y = "蛋白数目") +
  theme_minimal() +
  theme(
    plot.title = element_text(hjust = 0.5, face = "bold", size = 14),
    axis.text.x = element_text(angle = 45, hjust = 1, size = 8),
    axis.text.y = element_text(size = 9),
    panel.grid.major = element_blank(),
    panel.grid.minor = element_blank()
  )

# 显示图形
print(p_count)

# 保存图形
ggsave("E:/一洋文章/数据/Proteomics/protein_counts_barplot.png", 
       plot = p_count, 
       width = 12, 
       height = 8, 
       dpi = 300)

# 可选：创建水平条形图（当样本名称较长时更清晰）
p_count_horizontal <- ggplot(protein_counts_df, aes(x = Protein_Count, y = reorder(Sample, Protein_Count))) +
  geom_bar(stat = "identity", fill = "steelblue", alpha = 0.8) +
  geom_text(aes(label = Protein_Count), hjust = -0.2, size = 3) +
  labs(title = "各样本鉴定蛋白数目",
       x = "蛋白数目",
       y = "样本") +
  theme_minimal() +
  theme(
    plot.title = element_text(hjust = 0.5, face = "bold", size = 14),
    axis.text = element_text(size = 9)
  )

# 显示水平条形图
print(p_count_horizontal)

# 保存水平条形图
ggsave("E:/一洋文章/数据/Proteomics/protein_counts_barplot_horizontal.png", 
       plot = p_count_horizontal, 
       width = 10, 
       height = 8, 
       dpi = 300)

cat("\n蛋白数目统计结果已保存到: E:/一洋文章/数据/Proteomics/protein_counts_per_sample.csv\n")
cat("可视化图形已保存到: E:/一洋文章/数据/Proteomics/protein_counts_barplot*.png\n")