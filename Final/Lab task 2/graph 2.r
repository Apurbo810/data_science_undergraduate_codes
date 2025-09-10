library(readr)    
library(dplyr)    
library(ggplot2)
library(moments)    
library(vioplot)

data <- read_csv("C:/Users/apurbo/Desktop/labv2/heart_attack_youngsters_india.csv")

colnames(data)

ggplot(data, aes(x = Age)) +
  geom_histogram(binwidth = 5, fill = "skyblue", color = "black", alpha = 0.7) +
  labs(title = "Histogram of Age",
       x = "Age",
       y = "Frequency") +
  theme_minimal()

ggplot(data, aes(x = Age)) +
  geom_histogram(binwidth = 5, fill = "skyblue", color = "black", alpha = 0.7) +
  geom_freqpoly(binwidth = 5, color = "red", size = 1.2) +
  labs(title = "Histogram with Frequency Polygon for Age",
       x = "Age",
       y = "Frequency") +
  theme_minimal()

mean_value <- mean(data$Age, na.rm = TRUE)
median_value <- median(data$Age, na.rm = TRUE)
mode_value <- as.numeric(names(sort(table(data$Age), decreasing = TRUE)[1]))
skewness_value <- skewness(data$Age, na.rm = TRUE)

ggplot(data, aes(x = Age)) +
  geom_histogram(binwidth = 5, fill = "skyblue", color = "black", alpha = 0.7) +
  geom_vline(xintercept = mean_value, color = "red", linetype = "dashed", size = 1) +
  geom_vline(xintercept = median_value, color = "green", linetype = "dashed", size = 1) +
  geom_vline(xintercept = mode_value, color = "blue", linetype = "dashed", size = 1) +
  annotate("text", x = mean_value, y = 2, label = paste("Mean:", round(mean_value, 2)), color = "red", hjust = -0.1) +
  annotate("text", x = median_value, y = 3, label = paste("Median:", round(median_value, 2)), color = "green", hjust = -0.1) +
  annotate("text", x = mode_value, y = 1, label = paste("Mode:", round(mode_value, 2)), color = "blue", hjust = -0.1) +
  labs(
    title = paste("Histogram of Age (Skewness:", round(skewness_value, 2), ")"),
    x = "Age",
    y = "Frequency"
  ) +
  theme_minimal()

ggplot(data, aes(x = "", y = Age)) +
  geom_boxplot(outlier.color = "red", outlier.shape = 19, fill = "lightblue", color = "darkblue", alpha = 0.7) +
  labs(title = "Box Plot of Age with Outliers Highlighted",
       x = "",
       y = "Age") +
  theme_minimal() +
  theme(axis.text.x = element_blank(),  
        axis.ticks.x = element_blank()) 

ggplot(data, aes(x = `BMI (kg/m²)`, y = `Cholesterol Levels (mg/dL)`, color = `Heart Attack Likelihood`)) +
  geom_point(size = 3) + 
  labs(
    title = "Scatter Plot of BMI vs Cholesterol Levels by Heart Attack Likelihood",
    x = "BMI (kg/m²)",
    y = "Cholesterol Levels (mg/dL)",
    color = "Heart Attack Likelihood"
  ) +
  theme_minimal()






png("1.png", width = 800, height = 600)

likelihood_levels <- str(data$`Heart Attack Likelihood`)

vioplot(data$`Blood Oxygen Levels (SpO2%)` ~ data$`Heart Attack Likelihood`,
        col = c('red', 'lightgreen'),
        xlab = "Heart Attack Likelihood", ylab = "Blood Oxygen Levels (SpO2%)")

dev.off()












png("2.png", width = 800, height = 600)

agg_data <- data %>%
  group_by(Age) %>%
  summarise(mean_screen_time = mean(`Screen Time (hrs/day)`, na.rm = TRUE))



plot(agg_data$Age, agg_data$mean_screen_time, 
     type = "b",          
     cex = 2,             
     pch = 21,            
     bg = "blue",         
     col = "red",         
     xlab = "Age",        
     ylab = "Mean Screen Time (hrs/day)", 
     main = "Mean Screen Time vs Age")   

dev.off()

dev.list()
