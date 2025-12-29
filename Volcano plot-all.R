#Fe3O4@TPP_H2O2 vs Fe3O4@TPP-volcano_plot 保存602x455
library(limma)
library(ggVolcano)
library(ggrepel)
library(latex2exp)

data <- read.csv(file = "E:/一洋文章/数据/33.csv")
data <- add_regulate(data, log2FC_name = "logFC",
                     fdr_name = "adj.P.Val", log2FC = 2.322, fdr = 0.05)

p <- ggvolcano(data, x = "log2FoldChange", y = "padj",
               log2FC_cut = 2.322, FDR_cut = 0.05,
               output = FALSE,
               label = "X",
               label_number = 0,
               legend_position = "DR",
               fills = c("#999999", "#999999", "#DA9599"),
               colors = c("#999999", "#999999", "#DA9599"),
               )

p <- p + theme(
  # --- 文字加粗 ---
  plot.title = element_text(size = 18, face = "bold"),      # 主标题加粗
  axis.text = element_text(size = 18, face = "bold"),       # 坐标轴刻度加粗
  axis.title = element_text(size = 22, face = "bold"),      # 坐标轴标题加粗
  legend.text = element_text(size = 16, face = "bold"),     # 图例文字加粗
  legend.title = element_text(size = 16, face = "bold"),    # 图例标题加粗
  
  # --- 边框加粗（仅坐标轴）---
  axis.line = element_line(linewidth = 1.5, color = "black"),  # 坐标轴线加粗
  axis.ticks = element_line(linewidth = 1.2),               # 坐标轴刻度加粗
  
  # --- 图例调整 ---
  legend.position = "right",  # 图例位置 ("none", "left", "right", "bottom", "top", 或 c(x,y)坐标)
  legend.justification = "center",  # 图例对齐方式
  legend.margin = margin(0, 0, 0, -50),  # 图例外边距
  legend.box.margin = margin(0, 0, 0, 0),  # 图例框外边距
  legend.spacing = unit(0.4, "cm"),  # 图例项间距
  
  # --- 去掉图例边框和背景 ---
  legend.background = element_blank(),                      # 去掉图例背景
  legend.key = element_blank(),                             # 去掉图例键（颜色方块）的边框
  legend.box.background = element_blank(),                  # 去掉图例外框
  
  # --- 去掉其他边框和背景 ---
  panel.background = element_blank(),                       # 去掉绘图区背景
  panel.border = element_blank(),                           # 去掉绘图区边框
  panel.grid.major = element_blank(),                       # 去掉主网格线
  panel.grid.minor = element_blank(),                       # 去掉次网格线
  plot.background = element_blank(),                         # 去掉整个图的背景
  aspect.ratio = 16/16
)

print(p)




#Fe3O4_H2O2 vs Fe3O4-volcano_plot
data <- read.csv(file = "E:/一洋文章/数据/22.csv")
data <- add_regulate(data, log2FC_name = "logFC",
                     fdr_name = "adj.P.Val", log2FC = 2.322, fdr = 0.05)

p <- ggvolcano(data, x = "log2FoldChange", y = "padj",
               log2FC_cut = 2.322, FDR_cut = 0.05,
               output = FALSE,
               label = "X",
               label_number = 0,
               legend_position = "DR",
               fills = c("#999999", "#999999", "#61AACD"),
               colors = c("#999999", "#999999", "#61AACD"),
)

p <- p + theme(
  # --- 文字加粗 ---
  plot.title = element_text(size = 18, face = "bold"),      # 主标题加粗
  axis.text = element_text(size = 18, face = "bold"),       # 坐标轴刻度加粗
  axis.title = element_text(size = 22, face = "bold"),      # 坐标轴标题加粗
  legend.text = element_text(size = 16, face = "bold"),     # 图例文字加粗
  legend.title = element_text(size = 16, face = "bold"),    # 图例标题加粗
  
  # --- 边框加粗（仅坐标轴）---
  axis.line = element_line(linewidth = 1.5, color = "black"),  # 坐标轴线加粗
  axis.ticks = element_line(linewidth = 1.2),               # 坐标轴刻度加粗
  
  # --- 图例调整 ---
  legend.position = "right",  # 图例位置 ("none", "left", "right", "bottom", "top", 或 c(x,y)坐标)
  legend.justification = "center",  # 图例对齐方式
  legend.margin = margin(0, 0, 0, -50),  # 图例外边距
  legend.box.margin = margin(0, 0, 0, 0),  # 图例框外边距
  legend.spacing = unit(0.4, "cm"),  # 图例项间距
  
  # --- 去掉图例边框和背景 ---
  legend.background = element_blank(),                      # 去掉图例背景
  legend.key = element_blank(),                             # 去掉图例键（颜色方块）的边框
  legend.box.background = element_blank(),                  # 去掉图例外框
  
  # --- 去掉其他边框和背景 ---
  panel.background = element_blank(),                       # 去掉绘图区背景
  panel.border = element_blank(),                           # 去掉绘图区边框
  panel.grid.major = element_blank(),                       # 去掉主网格线
  panel.grid.minor = element_blank(),                       # 去掉次网格线
  plot.background = element_blank(),                         # 去掉整个图的背景
  aspect.ratio = 16/16
)

print(p)



#Fe3O4_H2O2 vs Fe3O4-volcano_plot
data <- read.csv(file = "E:/一洋文章/数据/22.csv")
data <- add_regulate(data, log2FC_name = "logFC",
                     fdr_name = "adj.P.Val", log2FC = 2.322, fdr = 0.05)

p <- ggvolcano(data, x = "log2FoldChange", y = "padj",
               log2FC_cut = 2.322, FDR_cut = 0.05,
               output = FALSE,
               label = "X",
               label_number = 0,
               legend_position = "DR",
               fills = c("#999999", "#999999", "#61AACD"),
               colors = c("#999999", "#999999", "#61AACD"),
)

p <- p + theme(
  # --- 文字加粗 ---
  plot.title = element_text(size = 18, face = "bold"),      # 主标题加粗
  axis.text = element_text(size = 18, face = "bold"),       # 坐标轴刻度加粗
  axis.title = element_text(size = 22, face = "bold"),      # 坐标轴标题加粗
  legend.text = element_text(size = 16, face = "bold"),     # 图例文字加粗
  legend.title = element_text(size = 16, face = "bold"),    # 图例标题加粗
  
  # --- 边框加粗（仅坐标轴）---
  axis.line = element_line(linewidth = 1.5, color = "black"),  # 坐标轴线加粗
  axis.ticks = element_line(linewidth = 1.2),               # 坐标轴刻度加粗
  
  # --- 图例调整 ---
  legend.position = "right",  # 图例位置 ("none", "left", "right", "bottom", "top", 或 c(x,y)坐标)
  legend.justification = "center",  # 图例对齐方式
  legend.margin = margin(0, 0, 0, -50),  # 图例外边距
  legend.box.margin = margin(0, 0, 0, 0),  # 图例框外边距
  legend.spacing = unit(0.4, "cm"),  # 图例项间距
  
  # --- 去掉图例边框和背景 ---
  legend.background = element_blank(),                      # 去掉图例背景
  legend.key = element_blank(),                             # 去掉图例键（颜色方块）的边框
  legend.box.background = element_blank(),                  # 去掉图例外框
  
  # --- 去掉其他边框和背景 ---
  panel.background = element_blank(),                       # 去掉绘图区背景
  panel.border = element_blank(),                           # 去掉绘图区边框
  panel.grid.major = element_blank(),                       # 去掉主网格线
  panel.grid.minor = element_blank(),                       # 去掉次网格线
  plot.background = element_blank(),                         # 去掉整个图的背景
  aspect.ratio = 16/16
)

print(p)



#Fe3O4@TPP_H2O2 vs Fe3O4_H2O2-volcano_plot
data <- read.csv(file = "E:/一洋文章/数据/11.csv")
data <- add_regulate(data, log2FC_name = "logFC",
                     fdr_name = "adj.P.Val", log2FC = 1, fdr = 0.05)

p <- ggvolcano(data, x = "log2FoldChange", y = "padj",
               log2FC_cut = 1, FDR_cut = 0.05,
               output = FALSE,
               label = "X",
               label_number = 0,
               legend_position = "DR",
               fills = c( "#61AACD", "#999999", "#DA9599"),
               colors = c("#61AACD", "#999999",  "#DA9599"),
)

p <- p + theme(
  # --- 文字加粗 ---
  plot.title = element_text(size = 18, face = "bold"),      # 主标题加粗
  axis.text = element_text(size = 18, face = "bold"),       # 坐标轴刻度加粗
  axis.title = element_text(size = 22, face = "bold"),      # 坐标轴标题加粗
  legend.text = element_text(size = 16, face = "bold"),     # 图例文字加粗
  legend.title = element_text(size = 16, face = "bold"),    # 图例标题加粗
  
  # --- 边框加粗（仅坐标轴）---
  axis.line = element_line(linewidth = 1.5, color = "black"),  # 坐标轴线加粗
  axis.ticks = element_line(linewidth = 1.2),               # 坐标轴刻度加粗
  
  # --- 图例调整 ---
  legend.position = "right",  # 图例位置 ("none", "left", "right", "bottom", "top", 或 c(x,y)坐标)
  legend.justification = "center",  # 图例对齐方式
  legend.margin = margin(0, 0, 0, -50),  # 图例外边距
  legend.box.margin = margin(0, 0, 0, 0),  # 图例框外边距
  legend.spacing = unit(0.4, "cm"),  # 图例项间距
  
  # --- 去掉图例边框和背景 ---
  legend.background = element_blank(),                      # 去掉图例背景
  legend.key = element_blank(),                             # 去掉图例键（颜色方块）的边框
  legend.box.background = element_blank(),                  # 去掉图例外框
  
  # --- 去掉其他边框和背景 ---
  panel.background = element_blank(),                       # 去掉绘图区背景
  panel.border = element_blank(),                           # 去掉绘图区边框
  panel.grid.major = element_blank(),                       # 去掉主网格线
  panel.grid.minor = element_blank(),                       # 去掉次网格线
  plot.background = element_blank(),                         # 去掉整个图的背景
  aspect.ratio = 16/16
)

print(p)


