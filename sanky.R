
library(networkD3)
links = read.csv('E:/一洋文章/数据/links1.csv')
nodes = read.csv('E:/一洋文章/数据/nodes1.csv')
# Plot
custom_color_scale <- 'd3.scaleOrdinal()
  .domain(["color1","color2","color3","color4","color5","color6","color7","color8","color9","color10","color11","color12","color13","color14","color15","color16","color17"])
  .range(["#C56D88","#776686","#6E9CB3","#54B156","#905C28","#E78556","#F57C6E","#F2B56F","#F2A7DA","#FAE69E","#956D6D","#71B7ED","#B8AEED","#84C3B7","#88D8DB","#E26C60","#4086A0"]);'
sankeyNetwork(Links = links, Nodes = nodes, Source = "source",
              Target = "target", Value = "value", NodeID = "name",colourScale = custom_color_scale,NodeGroup = "group",      # 指定节点分组列
              LinkGroup = "type",       # 指定连接线分组列
              units = "TWh", fontSize = 12, nodeWidth = 10,nodePadding = 10,width=400,height = 400)

