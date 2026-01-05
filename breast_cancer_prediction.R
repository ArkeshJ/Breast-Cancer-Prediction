# Breast Cancer Prediction
# Author: Arkesh Jeeva-Rupan

library(caret)
library(tidyverse)
library(pdp)
library(vip)

data(BreastCancer, package = "mlbench")
bc <- BreastCancer %>% drop_na()

bc$x <- bc %>% select(-Class)
bc$y <- bc$Class

idx <- createDataPartition(bc$y, p = 0.8, list = FALSE)
train <- bc[idx, ]
test <- bc[-idx, ]

models <- list(
  knn = train(Class ~ ., train, method = "knn"),
  rf = train(Class ~ ., train, method = "rf"),
  glm = train(Class ~ ., train, method = "glm")
)

results <- map_df(models, ~{
  pred <- predict(.x, test)
  cm <- confusionMatrix(pred, test$Class)
  tibble(
    Accuracy = cm$overall["Accuracy"],
    Model = .x$method
  )
})

print(results)
