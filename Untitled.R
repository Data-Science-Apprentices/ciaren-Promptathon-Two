library(rpart)
library(rpart.plot)

wine <- read.csv("https://archive.ics.uci.edu/ml/machine-learning-databases/wine-quality/winequality-red.csv", sep=";")

# Create classification label
wine$quality_label <- ifelse(wine$quality >= 7, "good", "bad")
wine$quality_label <- as.factor(wine$quality_label)

set.seed(123)

train_index <- sample(1:nrow(wine), size = floor(0.7 * nrow(wine)))

train_data <- wine[train_index, ]
test_data  <- wine[-train_index, ]

# Logistic regression model
model_log <- glm(quality_label ~ . - quality,
                 data = train_data,
                 family = "binomial")

prob_predictions <- predict(model_log, test_data, type = "response")

# Convert probabilities to class labels
predicted_labels <- ifelse(prob_predictions > 0.5, "good", "bad")
predicted_labels <- as.factor(predicted_labels)

# Confusion matrix
table(Predicted = predicted_labels, Actual = test_data$quality_label)

# Accuracy
mean(predicted_labels == test_data$quality_label)

model_tree <- rpart(quality_label ~ . - quality,
                    data = train_data,
                    method = "class")

rpart.plot(model_tree)

