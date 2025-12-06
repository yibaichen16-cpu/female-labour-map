getwd()
setwd("/Users/baozhixiaochengzi/Desktop")
#数据清洗
library(tidyverse)
# 读取原始数据
df_raw <- read_csv("labour-female-data.csv")
# 删除冗余字段，只保留国家代码、名称和年份数据
df_clean <- df_raw %>%
  select(REF_AREA, REF_AREA_LABEL, matches("^\\d{4}$")) %>%
  rename(Country_Code = REF_AREA,
         Country = REF_AREA_LABEL)
# 转换为长格式
df_long <- df_clean %>%
  pivot_longer(cols = matches("^\\d{4}$"),
               names_to = "Year",
               values_to = "Female_LFPR") %>%
  mutate(Year = as.integer(Year))

#绘制交互式地图
library(plotly)      # 交互式可视化
# 使用 plotly 绘制交互式地图
fig <- plot_ly(
  data = df_long,
  type = "choropleth",              # 地图类型
  locations = ~Country_Code,        # 使用国家代码匹配地理位置
  z = ~Female_LFPR,                 # 颜色映射的数值（女性劳动参与率）
  text = ~Country,                  # 鼠标悬停显示国家名称
  colorscale = "Purples",            # 颜色渐变（浅绿到深绿）
  frame = ~Year,                    # 动画帧：年份
  marker = list(line = list(color = "rgb(180,180,180)", width = 0.5))
) %>%
  layout(
    title = "Female Labor Force Participation Rate (1990–2024)",
    geo = list(
      showframe = FALSE,            # 不显示地图边框
      showcoastlines = TRUE,        # 显示海岸线
      projection = list(type = "equirectangular") # 投影方式
    )
  )
# 显示图表
fig

#绘制全球平均趋势图
library(tidyverse)
library(ggplot2)
ggplot(df_world, aes(x = Year, y = Global_LFPR)) +
  geom_line(color = "#2C7BB6", size = 0.9) +
  geom_point(color = "#2C7BB6", size = 2) +
  labs(
    title = "Global LFPR (Female, 1990–2024)",
    x = "Year",
    y = "Participation Rate (%)"
  ) +
  theme_minimal(base_size = 13, base_family = "Arial") +
  theme(
    plot.title = element_text(size = 12, hjust = 0.5),
    axis.title = element_text(size = 11),
    axis.text = element_text(size = 10)
  )

#绘制中国趋势图
# 筛选中国数据
df_china <- df_long %>% filter(Country == "China")
# 绘图
ggplot(df_china, aes(x = Year, y = Female_LFPR)) +
  geom_line(color = "#D7191C", size = 0.9) +         # 红色趋势线
  geom_point(color = "#D7191C", size = 2) +          # 数据点
  labs(
    title = "Female Labor Force Participation Rate in China (1990–2024)",
    x = "Year",
    y = "Participation Rate (%)"
  ) +
  theme_minimal(base_size = 13, base_family = "Arial") +  # 使用 Arial 字体
  theme(
    plot.title = element_text(size = 12, hjust = 0.5),     # 标题居中，字号适中
    axis.title = element_text(size = 11),
    axis.text = element_text(size = 10)
  )

#做和GDP的correlation
# 读取 GDP 数据
df_gdp_raw<- read_csv("world-gdp.csv")
# 清洗 GDP 数据：只保留国家代码、名称和年份列
# 假设 GDP 数据和 LFPR 一样是宽格式（1990–2024 每年一列）
df_gdp_clean <- df_gdp_raw %>%
  select(Country_Code = REF_AREA, Country = REF_AREA_LABEL, matches("^\\d{4}$")) %>%
  pivot_longer(cols = matches("^\\d{4}$"),
               names_to = "Year",
               values_to = "GDP") %>%
  mutate(Year = as.integer(Year)) %>%
  filter(Year >= 1990 & Year <= 2024)
# 合并 LFPR 数据和 GDP 数据
df_combined <- df_long %>%
  left_join(df_gdp_clean, by = c("Country_Code", "Year"))
#  删除缺失值行
df_combined_clean <- df_combined %>%
  filter(!is.na(Female_LFPR), !is.na(GDP))
# 查看结果结构
glimpse(df_combined_clean)
names(df_combined_clean)
df_combined_clean <- df_combined %>%
  mutate(Country = coalesce(Country.x, Country.y)) %>%  # 优先用 Country.x，如果是 NA 就用 Country.y
  select(Country_Code, Country, Year, Female_LFPR, GDP) %>%
  filter(!is.na(Female_LFPR), !is.na(GDP))


fig <- plot_ly(
  data = df_combined_clean,
  x = ~Female_LFPR,                 # 横轴：女性劳动参与率
  y = ~GDP,                  # 纵轴：GDP 年增长率
  text = ~Country,                  # 鼠标悬停显示国家名称
  frame = ~Year,                    # 时间轴动画：年份
  type = "scatter",
  mode = "markers",
  marker = list(size = 8, opacity = 0.7,
                color = ~Female_LFPR, colorscale = "Viridis") # 按参与率着色
) %>%
  layout(
    title = "Female LFPR vs GDP  (1990–2024)",
    xaxis = list(title = "Female Labor Force Participation Rate (%)"),
    yaxis = list(title = "GDP"),
    hovermode = "closest"
  )

# 显示交互图
fig

library(dplyr)
library(plotly)

# 假设你的数据框叫 df_combined_clean
# 里面有变量：Country, Year, Female_LFPR, GDP

# 过滤中国和美国的数据
df_subset <- df_combined_clean %>%
  filter(Country %in% c("China", "United States"))

# 交互式散点图
fig <- plot_ly(
  data = df_subset,
  x = ~Female_LFPR,                 # 横轴：女性劳动参与率
  y = ~GDP,                         # 纵轴：GDP（总值或人均）
  text = ~paste("Country:", Country,
                "<br>Year:", Year,
                "<br>LFPR:", round(Female_LFPR,1), "%",
                "<br>GDP:", round(GDP,0)),
  frame = ~Year,                    # 时间轴动画：年份
  type = "scatter",
  mode = "markers",
  color = ~Country,                 # 按国家着色
  marker = list(size = 10, opacity = 0.7)
) %>%
  layout(
    title = "Female LFPR vs GDP (China & USA, 1990–2024)",
    xaxis = list(title = "Female Labor Force Participation Rate (%)"),
    yaxis = list(title = "GDP"),
    hovermode = "closest"
  )

fig

#2024年各个国家对比图
library(tidyverse)
library(ggplot2)

# 筛选 2024 年数据并选取前 20 国家
df_top20 <- df_long %>%
  filter(Year == 2024, !is.na(Female_LFPR)) %>%
  slice_max(Female_LFPR, n = 20) %>%
  arrange(Female_LFPR)

# 绘图
ggplot(df_top20, aes(x = reorder(Country, Female_LFPR), y = Female_LFPR)) +
  geom_bar(stat = "identity", fill = "#2C7BB6", width = 0.7) +
  coord_flip() +
  labs(
    title = "Top 20 Countries by Female Labor Force Participation Rate (2024)",
    x = "Country",
    y = "Participation Rate (%)"
  ) +
  theme_minimal(base_size = 13, base_family = "Arial") +
  theme(
    plot.title = element_text(size = 12, hjust = 0.5),
    axis.title = element_text(size = 11),
    axis.text = element_text(size = 10)
  )

#主要强国
# 选择主要强国 + 2024 年数据
major_countries <- c("China", "United States", "United Kingdom", 
                     "Australia", "Japan", "Germany", "France",
                     "Canada", "India")

df_major <- df_long %>%
  filter(Year == 2024, Country %in% major_countries, !is.na(Female_LFPR)) %>%
  arrange(desc(Female_LFPR))

ggplot(df_major, aes(x = reorder(Country, Female_LFPR), y = Female_LFPR)) +
  geom_bar(stat = "identity", fill = "#2C7BB6", width = 0.7) +
  coord_flip() +
  labs(
    title = "FLFP Rate in Major Economies (2024)",
    x = "Country",
    y = "Participation Rate (%)"
  ) +
  theme_minimal(base_size = 13, base_family = "Arial") +
  theme(
    plot.title = element_text(size = 12, hjust = 0.5),
    axis.title = element_text(size = 11),
    axis.text = element_text(size = 10)
  )

#时间序列，折线图
# 世界平均趋势，作为基准对比
df_world <- df_long %>%
  filter(!is.na(Female_LFPR)) %>%
  group_by(Year) %>%
  summarise(World_Avg = mean(Female_LFPR, na.rm = TRUE))

# 中国和美国数据
df_china_us <- df_long %>%
  filter(Country %in% c("China", "United States"), !is.na(Female_LFPR)) %>%
  select(Country, Year, Female_LFPR)

# 绘制折线图
ggplot() +
  # 世界平均线（灰色）
  geom_line(data = df_world, aes(x = Year, y = World_Avg),
            color = "grey40", size = 1, linetype = "solid") +
  # 中国（红色）
  geom_line(data = df_china_us %>% filter(Country == "China"),
            aes(x = Year, y = Female_LFPR, color = "China"), size = 1.2) +
  # 美国（蓝色）
  geom_line(data = df_china_us %>% filter(Country == "United States"),
            aes(x = Year, y = Female_LFPR, color = "United States"), size = 1.2) +
  scale_color_manual(values = c("China" = "red", "United States" = "skyblue")) +
  labs(
    title = "Female Labor Force Participation Rate (1990–2024)",
    x = "Year",
    y = "Participation Rate (%)",
    color = "Country"
  ) +
  theme_minimal(base_size = 13, base_family = "Arial") +
  theme(
    plot.title = element_text(size = 12, hjust = 0.5),
    axis.title = element_text(size = 11),
    axis.text = element_text(size = 10),
    legend.position = "bottom"
  )

