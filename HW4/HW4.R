# HW4
# Andrew Whalen
# STAT 184

library(caret)
library(rpart)
library(rpart.plot)
library(randomForest)
library(ggplot2)

dir.create("plots", showWarnings = FALSE)

# Question 1 Part a
flowers <- datasets::iris
head(flowers)
dim(flowers)
table(flowers$Species)

# Question 1 Part b
set.seed(1400)
train_rows <- createDataPartition(
  flowers$Species, p = 0.80, list = FALSE
)
train_data <- flowers[train_rows, ]
test_data <- flowers[-train_rows, ]

data.frame(training_rows = nrow(train_data),
           test_rows = nrow(test_data))
table(train_data$Species)
table(test_data$Species)

# Question 1 Part c
control <- trainControl(method = "none")

set.seed(1401)
tree_fit <- train(
  Species ~ ., data = train_data,
  method = "rpart",
  trControl = control,
  tuneGrid = data.frame(cp = 0.01)
)
tree_fit

rpart.plot(tree_fit$finalModel, extra = 0)

png("plots/q1c_tree.png", width = 1800, height = 1300, res = 200)
rpart.plot(tree_fit$finalModel, extra = 0)
dev.off()

# Question 1 Part d
tree_pred <- predict(tree_fit, newdata = test_data)

tree_results <- data.frame(
  observed = test_data$Species,
  predicted = tree_pred
)
head(tree_results)
length(tree_pred)

# Question 1 Part e
tree_cm <- confusionMatrix(
  data = tree_pred,
  reference = test_data$Species
)
tree_cm$table

# Question 2 Part a
set.seed(1402)
forest_25 <- train(
  Species ~ ., data = train_data, method = "rf",
  trControl = control, tuneGrid = data.frame(mtry = 2),
  ntree = 25, importance = TRUE
)

set.seed(1402)
forest_100 <- train(
  Species ~ ., data = train_data, method = "rf",
  trControl = control, tuneGrid = data.frame(mtry = 2),
  ntree = 100, importance = TRUE
)

set.seed(1402)
forest_500 <- train(
  Species ~ ., data = train_data, method = "rf",
  trControl = control, tuneGrid = data.frame(mtry = 2),
  ntree = 500, importance = TRUE
)
forest_500

# Question 2 Part b
forest_comparison <- data.frame(
  trees = c(25, 100, 500),
  oob_error = c(
    forest_25$finalModel$err.rate[25, "OOB"],
    forest_100$finalModel$err.rate[100, "OOB"],
    forest_500$finalModel$err.rate[500, "OOB"]
  )
)

forest_comparison

p_b <- ggplot(forest_comparison, aes(trees, oob_error)) +
  geom_line() + geom_point(size = 3) +
  scale_x_continuous(breaks = c(25, 100, 500)) +
  scale_y_continuous(limits = c(0, NA)) +
  labs(x = "Number of trees", y = "OOB error (proportion)",
       title = "Three random forests: same data and mtry") +
  theme_bw()
print(p_b)
ggsave("plots/q2b_three_forests.png", p_b, width = 7, height = 5, dpi = 200)

# Question 2 Part d
oob_curve <- data.frame(
  trees = 1:500,
  oob_error = forest_500$finalModel$err.rate[, "OOB"]
)

p_d <- ggplot(oob_curve, aes(trees, oob_error)) +
  geom_line() +
  scale_y_continuous(limits = c(0, NA)) +
  labs(x = "Number of trees used so far",
       y = "OOB error (proportion)",
       title = "OOB error as the 500-tree forest grows") +
  theme_bw()
print(p_d)
ggsave("plots/q2d_oob_curve.png", p_d, width = 7, height = 5, dpi = 200)

# Question 2 Part e
forest_importance <- varImp(forest_500)
plot(forest_importance)

png("plots/q2e_importance.png", width = 1600, height = 1200, res = 200)
print(plot(forest_importance))
dev.off()

# Question 2 Part f
forest_pred <- predict(forest_500, newdata = test_data)
length(forest_pred)
forest_cm <- confusionMatrix(
  data = forest_pred, reference = test_data$Species
)
forest_cm$table
