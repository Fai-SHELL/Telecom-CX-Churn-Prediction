# install these packages if not already Installed
install.packages(c("tidyverse", "caret", "ROSE", "randomForest", "readxl", "yardstick"))
library(tidyverse)
library(caret)
library(ROSE)           # For oversampling
library(randomForest)
library(readxl)        
library(yardstick)

# Read Excel dataset
df <- read_excel("/content/telecom.xls")
# Get to know your Data
head(df)
str(df)
summary(df)
sum(is.na(df))
sum(duplicated(df))
colnames(df)

# Define X and y
y <- df$Churn
X <- df %>% select(-customerID, -Churn)

# Convert categorical columns to factors
X <- X %>% mutate(across(where(is.character), as.factor))

# Check class imbalance
table(y)


data_balanced <- ovun.sample(Churn ~ ., data = df %>% select(-customerID), 
                             method = "over", seed = 2529)$data

data_balanced <- ovun.sample(Churn ~ ., data = df %>% select(-customerID), 
                             method = "over", seed = 2529)$data

# Check balanced classes
table(data_balanced$Churn)

# Encode categorical variables (convert to factors)
for(col in names(data_balanced)){
  if(is.character(data_balanced[[col]])){
    data_balanced[[col]] <- as.factor(data_balanced[[col]])
  }
}


# Train-test split
set.seed(2529)
trainIndex <- createDataPartition(data_balanced$Churn, p = 0.8, list = FALSE)
trainData <- data_balanced[trainIndex, ]
testData  <- data_balanced[-trainIndex, ]

# Train Random Forest model
model <- randomForest(Churn ~ ., data = trainData)

# Predict
y_pred <- predict(model, newdata = testData)

# Confusion matrix
confusionMatrix(y_pred, testData$Churn)

# Classification report (precision, recall, f1)
report <- data.frame(
  truth = testData$Churn,
  prediction = y_pred
) %>%
  yardstick::metrics(truth, prediction)

# Result
report
