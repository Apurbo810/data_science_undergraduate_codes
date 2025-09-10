

library(dplyr)

mydata <- read.csv("C:\\Users\\apurbo\\Desktop\\New folder (3)\\Midterm_Dataset_Section(A).csv", header = TRUE, sep = ",")



#If there are any missing values in the dataset, we should apply all 
#applicable methods from the available options to handle the missing values.
m <- mydata[complete.cases(mydata),]
remove<- na.omit(mydata)

mode_value <- names(sort(table(mydata$Age), decreasing = TRUE))[1]
mydata$Age[is.na(mydata$Age)] <- mode_value

mean_age <- mean(mydata$Age, na.rm = TRUE) 
mean_age 
mydata$Age[is.na(mydata$Age)] <-mean_age 
mydata$Age <- ceiling(mydata$Age) 

median_age<-median(mydata$Age,na.rm=TRUE) 
median_age 
mydata$Age[is.na(mydata$Age)] <- median_age 


print(m)
colSums(is.na(mydata))


#We can see missing values on a graph
# Count missing values in each row

missing_values_per_row <- rowSums(is.na(mydata))


# Generate a box plot with a specified range
boxplot(
  missing_values_per_row,
  main = "Distribution of Missing Values per Row",
  ylab = "Number of Missing Values",
  col = "lightblue",
  notch = TRUE,
  ylim = c(0, max(missing_values_per_row, na.rm = TRUE))
)


#We can find and remove duplicate values. 
d=distinct(mydata)
which(duplicated(mydata))


#We can apply some filtering methods to filter the data.
f1 <- filter(mydata, Age > 1 & Age < 50)
f2 <- filter(mydata, Gender == "Male")

#We can convert attributes from numeric to categorical or categorical to numeric.
mydata$Gender <- factor(mydata$Gender, 
                        levels = c("Male", "Female"), 
                        labels = c(1, 2))


mydata$Gender <- factor(mydata$Gender, 
                        levels = c(1, 2), 
                        labels = c("Male", "Female"))






#If any invalid data/outliers exist in the data set, use the appropriate approach to handle those values.

clean1 <- mydata[mydata$Gender %in% c("Male", "Female"), ]
clean2 <- mydata[mydata$Age >= 0 & mydata$Age <= 100, ]
which(!(mydata$Age >= 0 & mydata$Age <= 100))


#We can apply the normalization method only for one attribute.

head(mydata)

normalize <- function(column) {
  (column - min(column, na.rm = TRUE)) / (max(column, na.rm = TRUE) - min(column, na.rm = TRUE))
}

normalized_Age <- normalize(mydata$Age)


normalized_Age



# We can convert the imbalanced data set into the balanced data set. 



# Install required packages if not already installed
install.packages("caret")
install.packages("dplyr")

# Load necessary libraries
library(caret)
library(dplyr)

# Read the data
mydata <- read.csv("C:\\Users\\apurbo\\Desktop\\New folder (3)\\Midterm_Dataset_Section(A).csv", header = TRUE, sep = ",")

# Check the class distribution (assuming 'Item.Purchased' is the target variable)
table(mydata$Item.Purchased)

# Apply undersampling to balance the classes
set.seed(123)  # for reproducibility
undersample_data <- mydata %>%
  group_by(Item.Purchased) %>%
  sample_n(min(table(mydata$Item.Purchased)))

# Check the new class distribution after undersampling
table(undersample_data$Item.Purchased)




library(ROSE)
mydata <- read.csv("C:\\Users\\apurbo\\Desktop\\New folder (3)\\Midterm_Dataset_Section(A).csv", header = TRUE, sep = ",")

# Create rating groups (for example, 1-2, 3-4, and 5)
mydata$RatingGroup <- cut(mydata$Review.Rating,
                          breaks = c(0, 2, 4, 5),
                          labels = c("1-2", "3-4", "5"),
                          right = TRUE)

# Check the distribution of RatingGroup
table(mydata$RatingGroup)

# Apply oversampling for the RatingGroup variable
oversampled_data_rating <- ovun.sample(RatingGroup ~ ., data = mydata, method = "over", N = 1 * nrow(mydata))$data

# Check the distribution of rating groups after oversampling
table(oversampled_data_rating$RatingGroup)

