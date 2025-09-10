# Load necessary library
install.packages("dplyr")
options(max.print = 3000)
library(dplyr)

# Load the dataset from the specified path
dataset <- read.csv("E:/Midterm_Dataset_Section(A).csv", header = TRUE, sep = ",")

# Display the dataset
dataset

# Replace blanks, "NULL", and "N/A" values with NA (missing values)
dataset[dataset == ""] <- NA

# Check for NA values in the dataset and their counts
is.na(dataset)  # Logical check for missing values
sum(is.na(dataset))  # Total number of missing values
colSums(is.na(dataset))  # Missing value count by column

# Identify rows with missing values in specific columns
which(is.na(dataset$Age))
which(is.na(dataset$Gender))
which(is.na(dataset$Item.Purchased))
which(is.na(dataset$Frequency.of.Purchases))

# Remove rows with missing values
missingInstance_remove <- na.omit(dataset)

# Verify the absence of missing values
sum(is.na(missingInstance_remove))
colSums(is.na(missingInstance_remove))

# Identify numerical columns in the dataset
num_cols <- sapply(dataset, is.numeric)

# Extract categorical data
categorical_data <- dataset[, !num_cols]

# Impute missing values in categorical columns with the mode (most frequent value)
categorical_data[] <- lapply(categorical_data, function(x) {
  mode_value <- names(sort(table(x), decreasing = TRUE))[1]
  x[is.na(x)] <- mode_value
  return(x)
})
sum(is.na(categorical_data))  # Ensure no missing values remain

# Extract numerical data
numerical_data <- dataset[, num_cols]
numerical_data

# Round the 'Age' column values
numerical_data$Age <- round(numerical_data$Age)

# Impute missing numerical values with the mean of the column
numerical_data[] <- lapply(numerical_data, function(x) {
  mean_value <- mean(x, na.rm = TRUE)
  x[is.na(x)] <- mean_value
  return(x)
})
sum(is.na(numerical_data))  # Check for any remaining missing values

# Count missing values for each column
missing <- colSums(is.na(dataset))

# Create a bar plot to visualize missing values
barplot(missing, 
        main = "Missing Values in Each Column", 
        ylab = "Number of Missing Values", 
        col = "blue", 
        las = 2,  # Rotate x-axis labels for better readability
        border = "darkblue")

# Handle imbalanced data using undersampling
class_counts <- duplicate_value %>%
  count(Frequency.of.Purchases)  # Count instances per class
minority_class_size <- min(class_counts$n)  # Find the minority class size

# Sample data to balance classes
balanced_data <- duplicate_value %>%
  group_by(Frequency.of.Purchases) %>%
  sample_n(size = min(n(), minority_class_size)) %>%
  ungroup()
table(balanced_data$Frequency.of.Purchases)  # Check the class distribution

# Handle imbalanced data using oversampling
class_counts <- dataset %>%
  count(Frequency.of.Purchases)
majority_class_size <- max(class_counts$n)  # Majority class size

# Perform oversampling with replacement
balanced_data <- dataset %>%
  group_by(Frequency.of.Purchases) %>%
  sample_n(size = max(n(), majority_class_size), replace = TRUE) %>%
  ungroup()
table(balanced_data$Frequency.of.Purchases)  # Check the new class distribution

# Identify duplicate rows in the data
which(duplicated(missingInstance_remove))

# Remove duplicate rows
duplicate_value <- distinct(missingInstance_remove)
which(duplicated(duplicate_value))  # Check again for duplicates

# Filter numerical columns
column_check <- sapply(duplicate_value, is.numeric)
numerical_Catagorical <- duplicate_value[, column_check]

# Convert numerical columns to categories
numerical_Catagorical$Age <- cut(numerical_Catagorical$Age, 
                                 breaks = c(0, 24, 39, 59, Inf), 
                                 labels = c("Young", "Adult", "Middle-aged", "Senior"), 
                                 right = FALSE)

numerical_Catagorical$Purchase.Amount..USD. <- cut(numerical_Catagorical$Purchase.Amount..USD., 
                                                   breaks = c(0, 50, 100, Inf), 
                                                   labels = c("Low spender", "Medium spender", "High spender"), 
                                                   right = FALSE)

numerical_Catagorical$Review.Rating <- cut(numerical_Catagorical$Review.Rating, 
                                           breaks = c(0, 2.9, 3.9, 4.9, 5), 
                                           labels = c("Poor", "Average", "Good", "Excellent"), 
                                           right = TRUE)

numerical_Catagorical$Previous.Purchases <- cut(numerical_Catagorical$Previous.Purchase, 
                                                breaks = c(0, 10, 50, Inf), 
                                                labels = c("Few Purchases", "Moderate Purchases", "Frequent Purchases"), 
                                                right = FALSE)

print(numerical_Catagorical)  # Display the categorized data

# Convert categorical columns to numeric
Catagorical_numerical <- duplicate_value[, !column_check]
Catagorical_numerical$Gender <- as.numeric(factor(Catagorical_numerical$Gender))
Catagorical_numerical$Item.Purchased <- as.numeric(factor(Catagorical_numerical$Item.Purchased))
Catagorical_numerical$Category <- as.numeric(factor(Catagorical_numerical$Category))
Catagorical_numerical$Location <- as.numeric(factor(Catagorical_numerical$Location))
Catagorical_numerical$Size <- as.numeric(factor(Catagorical_numerical$Size))
Catagorical_numerical$Color <- as.numeric(factor(Catagorical_numerical$Color))
Catagorical_numerical$Subscription.Status <- as.numeric(factor(Catagorical_numerical$Subscription.Status))
Catagorical_numerical$Discount.Applied <- as.numeric(factor(Catagorical_numerical$Discount.Applied))
Catagorical_numerical$Promo.Code.Used <- as.numeric(factor(Catagorical_numerical$Promo.Code.Used))
Catagorical_numerical$Frequency.of.Purchases <- as.numeric(factor(Catagorical_numerical$Frequency.of.Purchases))

# Identify outliers in the numerical columns
numerical_Catagorical_normalization <- duplicate_value[, column_check]
Q1 <- quantile(numerical_Catagorical_normalization$Age, 0.25, na.rm = TRUE)
Q3 <- quantile(numerical_Catagorical_normalization$Age, 0.75, na.rm = TRUE)
IQR <- Q3 - Q1
lower_bound <- Q1 - 1.5 * IQR
upper_bound <- Q3 + 1.5 * IQR
outliers <- numerical_Catagorical_normalization$Age[numerical_Catagorical_normalization$Age < lower_bound | 
                                                      numerical_Catagorical_normalization$Age > upper_bound]
outliers  # Display outliers

# Remove rows with outliers
outliers_remove <- numerical_Catagorical_normalization %>% 
  filter(Age >= lower_bound & Age <= upper_bound)

# Normalize 'Review.Rating' and remove original column
normalize <- function(column) {
  (column - min(column, na.rm = TRUE)) / (max(column, na.rm = TRUE) - min(column, na.rm = TRUE))
}
outliers_remove$Rating_Normalized <- normalize(outliers_remove$Review.Rating)
outliers_remove <- subset(outliers_remove, select = -Review.Rating)
outliers_remove
