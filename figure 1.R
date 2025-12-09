#figure 1. of the paper 
# soil temperature, soil moisture, soil conductivity

library(randomForest)

library(tidyverse)
library(viridis)

library(readxl)#read excel
library(rcompanion)#check variance
library(car)#anova
library(emmeans)#multiple comparison
library(multcomp)#multiple comparison
library(multcompView)#multiple comparison
library(dplyr)#getting the means and standard error
library(ggthemes) #畫圖
library(ggplot2) #畫圖
library(scales) #畫圖
install.packages("ggbreak")
install.packages("Hmisc")
Hmisc
library(ggbreak)
library(cowplot)#排圖
library(ggpubr) #存圖
library(patchwork)  # Make sure this is loaded

#step 1. input the microclimate data

microclimate_data_2024 <- read_excel("C:/Users/hp/Desktop/all_microclimate_data_2024_to_2025.xlsx",
                                     sheet = "2024_microclimate_data")

spring<-c("2024 spring")
fall <- c("2024 fall")

microclimate_data_2024_spring <- microclimate_data_2024 %>%
  filter (`growing season` == spring)

microclimate_data_2024_fall <- microclimate_data_2024 %>%
  filter (`growing season` == fall)

microclimate_data_2024_spring_and_fall <- microclimate_data_2024_spring %>%
  bind_rows(microclimate_data_2024_fall)


microclimate_data_2024_spring_and_fall <- bind_rows(microclimate_data_2024_spring, microclimate_data_2024_fall)

plot_2024_spring_and_fall_soil_moisture<-
  ggplot(microclimate_data_2024_spring_and_fall, aes(x = as.Date(Date))) +
  # Soil moisture
  stat_summary(aes(y = daily_mean_soil_moisture,  fill = `growing season`),
               fun.data = mean_cl_normal, geom = "ribbon", alpha = 0.2) +
  stat_summary(aes(y = daily_mean_soil_moisture, color = `growing season`),
               fun = mean, geom = "line",  size = 0.8) +
  
  # Add shaded rectangle for growing period (example for spring)
  annotate("rect", xmin = as.Date("2024-04-11"), xmax = as.Date("2024-07-09"), ymin = -Inf, ymax = Inf,
           alpha = 0.05, fill = "#006600") +
  annotate("rect", xmin = as.Date("2024-08-14"), xmax = as.Date("2024-11-08"), ymin = -Inf, ymax = Inf,
           alpha = 0.05, fill = "#867052") +
  
  # Axes
  scale_x_date(date_breaks = "28 days", date_labels = "%m/%d") +
  scale_y_continuous(name = "", limits = c(0, 50))+
  
  # Labels and theme
  labs(title = "", x = "") +
  theme_classic(base_size = 10, base_family = "sans") +
  theme(
    plot.title = element_text(size = 10, face = "bold", hjust = 0.5),
    axis.title = element_text(size = 10),
    axis.title.x = element_text(size = 10),
    axis.text.x = element_text(size = 10),
    axis.text.y = element_text(size = 10),
    legend.position = "none"
  )+ 
  scale_color_manual(values = c("2024 spring" = "#006600", "2024 fall" = "#867052")) +
  scale_fill_manual(values = c("2024 spring" = "#006600", "2024 fall" = "#867052")) +
  # 💥 關鍵！斷軸的設定（休耕期 7/15～8/12）
  scale_x_break(c(as.Date("2024-07-10"), as.Date("2024-08-13")), scales = 1) +
  labs(x = "", y = "Soil Moisture (%)") +
  coord_cartesian(clip = "off") +
  theme(
    axis.title.x.top = element_blank(),       # 移除上方 x 軸標題
    axis.text.x.top = element_blank(),        # 移除上方 x 軸刻度文字
    axis.ticks.x.top = element_blank(),        # 移除上方 x 軸刻度線
    axis.line.x.top = element_blank()
  )+
  scale_y_continuous(limits = c(0, 50))


plot_2024_spring_and_fall_soil_EC<-
  ggplot(microclimate_data_2024_spring_and_fall, aes(x = as.Date(Date))) +
  # Soil moisture
  stat_summary(aes(y = daily_mean_soil_conductivity,  fill = `growing season`),
               fun.data = mean_cl_normal, geom = "ribbon", alpha = 0.2) +
  stat_summary(aes(y = daily_mean_soil_conductivity, color = `growing season`),
               fun = mean, geom = "line",  size = 0.8) +
  
  # Add shaded rectangle for growing period (example for spring)
  annotate("rect", xmin = as.Date("2024-04-11"), xmax = as.Date("2024-07-09"), ymin = -Inf, ymax = Inf,
           alpha = 0.05, fill = "#006600") +
  annotate("rect", xmin = as.Date("2024-08-14"), xmax = as.Date("2024-11-08"), ymin = -Inf, ymax = Inf,
           alpha = 0.05, fill = "#867052") +
  
  # Axes
  scale_x_date(date_breaks = "28 days", date_labels = "%m/%d") +
  scale_y_continuous(name = "", limits = c(0, 0.7))+
  
  # Labels and theme
  labs(title = "", x = "Date") +
  theme_classic(base_size = 10, base_family = "sans") +
  theme(
    plot.title = element_text(size = 10, face = "bold", hjust = 0.5),
    axis.title = element_text(size = 10),
    axis.title.x = element_text(size = 10),
    axis.text.x = element_text(size = 10),
    axis.text.y = element_text(size = 10),
    legend.position = "none"
  )+ 
  scale_color_manual(values = c("2024 spring" = "#006600", "2024 fall" = "#867052")) +
  scale_fill_manual(values = c("2024 spring" = "#006600", "2024 fall" = "#867052")) +
  # 💥 關鍵！斷軸的設定（休耕期 7/15～8/12）
  scale_x_break(c(as.Date("2024-07-10"), as.Date("2024-08-13")), scales = 1) +
  labs(x = "", y = "Soil EC (dS/m)") +
  coord_cartesian(clip = "off") +
  theme(
    axis.title.x.top = element_blank(),       # 移除上方 x 軸標題
    axis.text.x.top = element_blank(),        # 移除上方 x 軸刻度文字
    axis.ticks.x.top = element_blank(),        # 移除上方 x 軸刻度線
    axis.line.x.top = element_blank()
  )


plot_2024_soil_moisture_and_conductivity<-plot_grid(plot_2024_spring_and_fall_soil_moisture, 
                                                    plot_2024_spring_and_fall_soil_EC, ncol = 1,
                                                    labels = c("A", "C"))

microclimate_data_2024_spring_and_fall$`growing season` <- factor(microclimate_data_2024_spring_and_fall$`growing season`,
                                                                  levels = c("2024 spring","2024 fall"))

# 1. 計算每個季節的平均值
mean_data <- microclimate_data_2024_spring_and_fall %>%
  group_by(`growing season`) %>%
  summarise(mean_moisture = mean(daily_mean_soil_moisture, na.rm = TRUE))




ec_mean_data <- microclimate_data_2024_spring_and_fall %>%
  group_by(`growing season`) %>%
  summarise(mean_ec = mean(daily_mean_soil_conductivity, na.rm = TRUE))




box_plot_soil_moisture <-
  ggplot(microclimate_data_2024_spring_and_fall, aes(x = `growing season`, y = daily_mean_soil_moisture)) +
  geom_boxplot(aes(color = `growing season`), size = 0.8) +
  geom_point(data = mean_data, # 使用計算平均值的新數據
             aes(x = `growing season`, y = mean_moisture),
             color = "red", # 設置為紅色
             shape = 18, # 菱形標記 (shape 18) 或 圓點 (shape 19)
             size = 3) +
  geom_signif(comparisons = list(c("2024 spring", "2024 fall")),
              map_signif_level = TRUE) +
  labs(title = "",
       x = "",
       y = "Soil moisture (%)") +
  theme(
    plot.title = element_text(size = 10, face = "bold", hjust = 0.5),
    axis.title = element_text(size = 10),
    axis.title.x = element_text(size = 10),
    axis.title.y = element_text(size = 10),
    axis.text.x = element_text(size = 10),
    axis.text.y = element_text(size = 10),
    legend.position = "none",
    legend.key.size = unit(10, "points"),
    legend.title = element_blank(),
    legend.text = element_text(size = 10),
    
    # Background and gridlines
    panel.background = element_rect(fill = "white"),
    panel.grid.major = element_blank(),
    panel.grid.minor = element_blank(), # Remove minor gridlines
    axis.line = element_line(color = "black", size = 0.5)
  )+ scale_color_manual(values = c("2024 spring" = "#006600", "2024 fall" = "#867052"))+
  scale_y_continuous(limits = c(0, 50))

box_plot_soil_conductivity <-
  ggplot(microclimate_data_2024_spring_and_fall, aes(x = `growing season`, y = daily_mean_soil_conductivity)) +
  geom_boxplot(aes(color = `growing season`), size = 0.8) +
  
  geom_point(data = ec_mean_data, # 使用計算平均值的新數據
             aes(x = `growing season`, y = mean_ec),
             color = "red", # 設置為紅色
             shape = 18, # 菱形標記 (shape 18) 或 圓點 (shape 19)
             size = 3) +
  geom_signif(comparisons = list(c("2024 spring", "2024 fall")),
              map_signif_level = TRUE) +
  labs(title = "",
       x = "",
       y = "Soil EC (dS/m)") +
  theme(
    plot.title = element_text(size = 10, face = "bold", hjust = 0.5),
    axis.title = element_text(size = 10),
    axis.title.x = element_text(size = 10),
    axis.title.y = element_text(size = 10),
    axis.text.x = element_text(size = 10),
    axis.text.y = element_text(size = 10),
    legend.position = "none",
    legend.key.size = unit(10, "points"),
    legend.title = element_blank(),
    legend.text = element_text(size = 10),
    
    # Background and gridlines
    panel.background = element_rect(fill = "white"),
    panel.grid.major = element_blank(),
    panel.grid.minor = element_blank(), # Remove minor gridlines
    axis.line = element_line(color = "black", size = 0.5)
  )+ scale_color_manual(values = c("2024 spring" = "#006600", "2024 fall" = "#867052"))+
  scale_y_continuous(limits = c(0, 0.7))




all_soil_moisture_and_conductivity_correlation_test <- cor.test(microclimate_data_2024_spring_and_fall$daily_mean_soil_moisture,
                                                            microclimate_data_2024_spring_and_fall$daily_mean_soil_conductivity,
                                                            use = "complete.obs")
# Extract the correlation coefficient and p-value
all_soil_moisture_and_conductivity_correlation_coefficient <- all_soil_moisture_and_conductivity_correlation_test$estimate
all_soil_moisture_and_conductivity_p_value <- all_soil_moisture_and_conductivity_correlation_test$p.value

# scale_color_manual(values = c("2024 spring" = "#006600", "2024 fall" = "#867052"))
# Scatter plot with a linear trend line
plot_soil_moisture_and_conductivity_all_correlation <-
  ggplot(microclimate_data_2024_spring_and_fall, aes(x = daily_mean_soil_conductivity, 
                                            y = daily_mean_soil_moisture,
                                            color = `growing season`)) +
  geom_point(size = 0.8, alpha = 0.3) +                        # Adds points
  geom_smooth(method = "lm", col = "blue", aes(group = 1)) +  # Adds a linear trend line
  labs(title = "",
       x = "Soil EC (dS/m)",
       y = "Soil Moisture (%)") +
  theme_classic(base_size = 10, base_family = "sans")+
  theme(plot.title=element_text(size=10, face="bold",hjust = 0.5),
        axis.title=element_text(size=10),
        axis.title.x = element_text(size=10),
        axis.title.y = element_text(size=10),
        axis.text.x = element_text(size =10),
        axis.text.y = element_text(size = 10),
        legend.position= "none",
        legend.key.size = unit(12,"points"),
        legend.title = element_blank())+
  scale_color_manual(values = c("2024 spring" = "#006600", "2024 fall" = "#867052"))+
  coord_cartesian(clip = "off") +  # Allows annotations to appear outside the plot limits
  annotate("text", x = 0.1, y = -8,  # Outside the x and y scales
           label = paste("p < 0.001"), 
           hjust = 0, vjust = 0, size = 3, color = "red") +
  annotate("text", x = 0.1, y = -2,  # Outside the x and y scales
           label = paste("r =", round(all_soil_moisture_and_conductivity_correlation_coefficient, 3)), 
           hjust = 0, vjust = 0, size = 3, color = "red")+
  scale_x_continuous(limits = c(0, 0.6)) +  # Expands x-axis range to accommodate annotations
  scale_y_continuous(limits = c(-10, 60))



soil_moisture_and_conductivity_correlation_test <- cor.test(microclimate_data_2024_spring$daily_mean_soil_moisture,
                                                            microclimate_data_2024_spring$daily_mean_soil_conductivity,
                                                            use = "complete.obs")
# Extract the correlation coefficient and p-value
soil_moisture_and_conductivity_correlation_coefficient <- soil_moisture_and_conductivity_correlation_test$estimate
soil_moisture_and_conductivity_p_value <- soil_moisture_and_conductivity_correlation_test$p.value

# scale_color_manual(values = c("2024 spring" = "#006600", "2024 fall" = "#867052"))
# Scatter plot with a linear trend line
plot_soil_moisture_and_conductivity_spring_correlation <-
  ggplot(microclimate_data_2024_spring, aes(x = daily_mean_soil_conductivity, 
                                            y = daily_mean_soil_moisture,
                                            color = `growing season`)) +
  geom_point(size = 0.8, alpha = 0.3) +                        # Adds points
  geom_smooth(method = "lm", col = "blue", aes(group = 1)) +  # Adds a linear trend line
  labs(title = "",
       x = "Soil EC (dS/m)",
       y = "Soil Moisture (%)") +
  theme_classic(base_size = 10, base_family = "sans")+
  theme(plot.title=element_text(size=10, face="bold",hjust = 0.5),
        axis.title=element_text(size=10),
        axis.title.x = element_text(size=10),
        axis.title.y = element_text(size=10),
        axis.text.x = element_text(size =10),
        axis.text.y = element_text(size = 10),
        legend.position= "none",
        legend.key.size = unit(12,"points"),
        legend.title = element_blank())+
  scale_color_manual(values = c("2024 spring" = "#006600", "2024 fall" = "#867052"))+
  coord_cartesian(clip = "off") +  # Allows annotations to appear outside the plot limits
  annotate("text", x = 0.1, y = -8,  # Outside the x and y scales
           label = paste("p < 0.001"), 
           hjust = 0, vjust = 0, size = 3, color = "red") +
  annotate("text", x = 0.1, y = -2,  # Outside the x and y scales
           label = paste("r =", round(soil_moisture_and_conductivity_correlation_coefficient, 3)), 
           hjust = 0, vjust = 0, size = 3, color = "red")+
  scale_x_continuous(limits = c(0, 0.6)) +  # Expands x-axis range to accommodate annotations
  scale_y_continuous(limits = c(-10, 60))

soil_moisture_and_conductivity_fall_correlation_test <- cor.test(microclimate_data_2024_fall$daily_mean_soil_moisture,
                                                                 microclimate_data_2024_fall$daily_mean_soil_conductivity,
                                                                 use = "complete.obs")
# Extract the correlation coefficient and p-value
soil_moisture_and_conductivity_fall_correlation_coefficient <- soil_moisture_and_conductivity_fall_correlation_test$estimate
soil_moisture_and_conductivity_fall_p_value <- soil_moisture_and_conductivity_fall_correlation_test$p.value

# scale_color_manual(values = c("2024 spring" = "#006600", "2024 fall" = "#867052"))
# Scatter plot with a linear trend line
plot_soil_moisture_and_conductivity_fall_correlation <-
  ggplot(microclimate_data_2024_fall, aes(x = daily_mean_soil_conductivity, 
                                          y = daily_mean_soil_moisture,
                                          color = `growing season`)) +
  geom_point(size = 0.8, alpha = 0.3) +                        # Adds points
  geom_smooth(method = "lm", col = "blue", aes(group = 1)) +  # Adds a linear trend line
  labs(title = "",
       x = "Soil EC (dS/m)",
       y = "Soil Moisture (%)") +
  theme_classic(base_size = 10, base_family = "sans")+
  theme(plot.title=element_text(size=10, face="bold",hjust = 0.5),
        axis.title=element_text(size=10),
        axis.title.x = element_text(size=10),
        axis.title.y = element_text(size=10),
        axis.text.x = element_text(size =10),
        axis.text.y = element_text(size = 10),
        legend.position= "none",
        legend.key.size = unit(12,"points"),
        legend.title = element_blank())+
  scale_color_manual(values = c("2024 spring" = "#006600", "2024 fall" = "#867052"))+
  coord_cartesian(clip = "off") +  # Allows annotations to appear outside the plot limits
  annotate("text", x = 0.1, y = -8,  # Outside the x and y scales
           label = paste("p < 0.001"), 
           hjust = 0, vjust = 0, size = 3, color = "red") +
  annotate("text", x = 0.1, y = -2,  # Outside the x and y scales
           label = paste("r =", round(soil_moisture_and_conductivity_fall_correlation_coefficient, 3)), 
           hjust = 0, vjust = 0, size = 3, color = "red")+
  scale_x_continuous(limits = c(0, 0.6)) +  # Expands x-axis range to accommodate annotations
  scale_y_continuous(limits = c(-10, 60))


theme_margin <- theme(
  plot.margin = unit(c(5, 5, 5, 5), "pt")  # top, right, bottom, left
)


# 確保 A、C 含有 scale_x_break() 的斷軸
# A plot (斷軸)
plot_A <- plot_2024_spring_and_fall_soil_moisture + 
  labs(tag = "A") +
  theme(text = element_text(size = 12)) +
  annotate("text", x = as.Date("2024-05-10"), y = 45, 
           label = "2024 spring", color = "darkgreen", size = 3, fontface = "bold") +
  annotate("text", x = as.Date("2024-09-10"), y = 45, 
           label = "2024 fall", color = "saddlebrown", size = 3, fontface = "bold") +
  theme(text = element_text(size = 10)) 

# B plot (boxplot)
plot_B <- box_plot_soil_moisture + 
  labs(tag = "B") +
  theme(text = element_text(size = 12))+
  scale_x_discrete(labels = c(
    "2024 spring" = expression(bold("2024 spring")),
    "2024 fall" = expression(bold("2024 fall"))
  )) +
  theme(
    text = element_text(size = 10),
    axis.text.x = element_text(color = c("darkgreen", "saddlebrown"))
  )

# C plot (斷軸)
plot_C <- plot_2024_spring_and_fall_soil_EC +
  labs(tag = "C") +
  theme(text = element_text(size = 12)) +
  annotate("text", x = as.Date("2024-05-10"), y = 0.6, 
           label = "2024 spring", color = "darkgreen", size = 3, fontface = "bold") +
  annotate("text", x = as.Date("2024-09-10"), y = 0.6, 
           label = "2024 fall", color = "saddlebrown", size = 3, fontface = "bold") +
  theme(text = element_text(size = 10)) 

# D plot (boxplot)
plot_D <- box_plot_soil_conductivity +
  labs(tag = "D") +
  theme(text = element_text(size = 12)) +
  scale_x_discrete(labels = c(
    "2024 spring" = expression(bold("2024 spring")),
    "2024 fall" = expression(bold("2024 fall"))
  )) +
  theme(
    text = element_text(size = 10),
    axis.text.x = element_text(color = c("darkgreen", "saddlebrown"))
  )


# E plot (boxplot)
plot_E <-  plot_soil_moisture_and_conductivity_spring_correlation + 
  labs(tag = "E") +
  theme(text = element_text(size = 12)) +
  annotate("text", x = 0.2 , y = 60, 
           label = "2024 spring", color = "darkgreen", size = 3, fontface = "bold") +
  theme(text = element_text(size = 10))


# F plot (boxplot)
plot_F <-  plot_soil_moisture_and_conductivity_fall_correlation +
  labs(tag = "F") +
  theme(text = element_text(size = 12)) +
  annotate("text", x =0.2 , y = 60, 
           label = "2024 fall", color = "saddlebrown", size = 3, fontface = "bold") +
  theme(text = element_text(size = 10))

# F plot (boxplot)
plot_G <-  plot_soil_moisture_and_conductivity_all_correlation +
  labs(tag = "G") +
  theme(text = element_text(size = 12)) +
  annotate("text", x = 0.2 , y = 60, 
           label = "2024 spring + fall", color = "black", size = 3, fontface = "bold") +
  theme(text = element_text(size = 10))




# 建立每一列，寬度比例 3:1
row1 <- plot_A + plot_B + plot_layout(widths = c(2, 1))
row2 <- plot_C + plot_D + plot_layout(widths = c(2, 1))
row3 <- plot_E + plot_F + plot_G + plot_layout(widths = c(1, 1, 1))


figure_1_all <- row1/ row2/ row3 
# 接著用 cowplot::plot_grid 疊三列（因為 patchwork 支援 cowplot）
figure_1_all <- plot_grid(row1, row2, row3, ncol = 1, rel_heights = c(1, 1, 0.9), 
                          rel_widths = c(1, 1, 0.45), align = "left")



ggsave("plot_soil_moisture_and_conductivity_1208.png", 
       plot = figure_1_all, width = 18, height = 18, 
       units = "cm", dpi = 300)+
  theme(plot.margin = margin(1, 1, 1, 1, "cm"))

#terminal 2025-12-08
#========================================================================================================

# 讀取資料
library(readxl)
microclimate_data_2024 <- read_excel("C:/Users/hp/Desktop/aphid soil paper/all_microclimate_data_to_Nov.xlsx",
                                     sheet = "all_only_daily_mean")

spring<-c("2024 spring")
fall <- c("2024 fall")

microclimate_data_2024_spring <- microclimate_data_2024 %>%
  filter (`growing season` == spring)

microclimate_data_2024_fall <- microclimate_data_2024 %>%
  filter (`growing season` == fall)

microclimate_data_2024_spring_and_fall <- microclimate_data_2024_spring %>%
  bind_rows(microclimate_data_2024_fall)

# 計算土壤濕度的季節平均值
mean_soil_moisture <- aggregate(daily_mean_soil_moisture ~ `growing season`, data = microclimate_data_2024_spring_and_fall, FUN = mean)
spring_moisture <- mean_soil_moisture[mean_soil_moisture$`growing season` == "2024 spring", "daily_mean_soil_moisture"]
fall_moisture <- mean_soil_moisture[mean_soil_moisture$`growing season` == "2024 fall", "daily_mean_soil_moisture"]
moisture_pct_increase <- ((fall_moisture - spring_moisture) / spring_moisture) * 100

# 顯示土壤濕度結果
print(mean_soil_moisture)
cat("Percentage increase in soil moisture from spring to fall: ", round(moisture_pct_increase, 1), "%\n")

# 計算導電度的季節平均值（請確認變數名稱為 daily_mean_soil_conductivity）
mean_soil_EC <- aggregate(daily_mean_soil_conductivity ~ `growing season`, data = microclimate_data_2024_spring_and_fall, FUN = mean)
spring_EC <- mean_soil_EC[mean_soil_EC$`growing season` == "2024 spring", "daily_mean_soil_conductivity"]
fall_EC <- mean_soil_EC[mean_soil_EC$`growing season` == "2024 fall", "daily_mean_soil_conductivity"]
EC_pct_increase <- ((fall_EC - spring_EC) / spring_EC) * 100

# 顯示導電度結果
print(mean_soil_EC)
cat("Percentage increase in EC from spring to fall: ", round(EC_pct_increase, 1), "%\n")