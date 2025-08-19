install.packages("ROSE")
install.packages("readxl")
install.packages("caret")
install.packages("dplyr")
library(dplyr)
library(caret)
library(readxl)
library(ROSE)

install.packages(c("tidyverse", "caret", "ROSE", "randomForest", "readxl", "yardstick"))
library(tidyverse)
library(caret)
library(ROSE)           # For oversampling
library(randomForest)
library(readxl)         # For Excel file
library(yardstick)

# Read Excel dataset
df <- read_excel("/content/telecom.xls")


head(df)
str(df)
summary(df)
sum(is.na(df))
sum(duplicated(df))
colnames(df)


# Define X and y
y <- df$Churn
X <- df %>% select(-customerID, -Churn)



X <- X %>% mutate(across(where(is.character), as.factor))


table(y)


data_balanced <- ovun.sample(Churn ~ ., data = df %>% select(-customerID), 
                             method = "over", seed = 2529)$data

data_balanced <- ovun.sample(Churn ~ ., data = df %>% select(-customerID), 
                             method = "over", seed = 2529)$data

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

model <- randomForest(Churn ~ ., data = trainData)

y_pred <- predict(model, newdata = testData)


confusionMatrix(y_pred, testData$Churn)


report <- data.frame(
  truth = testData$Churn,
  prediction = y_pred
) %>%
  yardstick::metrics(truth, prediction)

report