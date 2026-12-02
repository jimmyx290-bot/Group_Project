#Load required packages
library(caret)
library(rpart)
library(rpart.plot)

# Load the dataset
heart_data <- read.csv("heart.csv")

# Remove duplicate rows
heart_data <- unique(heart_data)

# Display the first 6 rows
head(heart_data)

# Check the number of rows and columns
dim(heart_data)

# Check the column names
names(heart_data)

# Number of rows before removing duplicates
nrow(read.csv("heart.csv"))

# Number of rows after removing duplicates
nrow(heart_data)

library(caret)
library(rpart)
library(rpart.plot)

names(heart_data)

set.seed(123)

# Create an 80% stratified training index
train_index <- createDataPartition(
  heart_data$target,
  p = 0.80,
  list = FALSE
)

# Create training dataset (80%)
train_data <- heart_data[train_index, ]

# Create testing dataset (20%)
test_data <- heart_data[-train_index, ]

# verify the splt
nrow(train_data)
nrow(test_data)

# 10-Fold Cross-Validation

# Convert target into a categorical variable
train_data$target <- as.factor(train_data$target)

test_data$target <- factor(
  test_data$target,
  levels = levels(train_data$target)
)
# Prepare 10-fold cross-validation
control <- trainControl(
  method = "cv",
  number = 10
)

# Train decision tree and test 10 cp values
set.seed(123)

heart_model <- train(
  target ~ .,
  data = train_data,
  method = "rpart",
  trControl = control,
  tuneLength = 10
)

# view resuts
heart_model

plot(heart_model)

heart_model$bestTune
