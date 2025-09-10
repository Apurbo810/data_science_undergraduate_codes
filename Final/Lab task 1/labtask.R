library(readr)    
library(dplyr)    
library(infotheo)


data <-read_csv("C:/Users/apurbo/Desktop/New folder (7)/heart_attack_youngsters_india.csv")



colnames(data)

data_discretized <- discretize(data)
mutual_info <- mutinformation(data_discretized$`Region`, data_discretized$`Heart Attack Likelihood`)
mutual_info



anova_result <- aov(`BMI (kg/m²)` ~ `Heart Attack Likelihood`, data = data)
anova_result


chi_table <- table(data$Diabetes, data$`Heart Attack Likelihood`)
chi_test <- chisq.test(chi_table)
print(chi_test)




data$`Heart Attack Likelihood` <- ifelse(data$`Heart Attack Likelihood` == "Yes", 1, 0)


pearson_corr <- cor(data$`Sleep Duration (hrs/day)`, data$`Heart Attack Likelihood`, use = "complete.obs", method = "pearson")
cat("Pearson's Correlation between Age and Maximum Heart Rate Achieved:", pearson_corr, "\n")


