# Homework 4 — complete reproducible workflow
# Run this script in R or RStudio. It prints the requested tables/model summaries
# and creates the plots for Questions 1 and 2.

library(caret)
library(rpart)
library(rpart.plot)
library(randomForest)
library(ggplot2)

data(iris)
flowers <- iris

cat("\nQUESTION 1(a): first six rows, dimensions, species counts\n")
print(head(flowers))
print(dim(flowers))
print(table(flowers$Species))
# Answer 1(a): The iris data have 150 rows and 5 columns. There are 50 flowers of each species: setosa, versicolor, and virginica. The first six rows are printed above.

# Stratified split: reuse these exact rows for every model.
set.seed(1400)
train_rows <- createDataPartition(flowers$Species, p = 0.80, list = FALSE)
train_data <- flowers[train_rows, ]
test_data <- flowers[-train_rows, ]

cat("\nQUESTION 1(b): train/test row counts and species counts\n")
print(data.frame(training_rows = nrow(train_data), testing_rows = nrow(test_data)))
print(table(train_data$Species))
print(table(test_data$Species))
# Answer 1(b): The training set has 120 rows (40 of each species); the test set has 30 rows (10 of each species).

# Decision tree
control <- trainControl(method = "none")
set.seed(1401)
tree_fit <- train(
  Species ~ ., data = train_data,
  method = "rpart",
  trControl = control,
  tuneGrid = data.frame(cp = 0.01)
)

cat("\nQUESTION 1(c): fitted tree summary\n")
print(tree_fit)
cat("\nDecision-tree diagram\n")
rpart.plot(tree_fit$finalModel, extra = 0)
# Answer 1(c): The printed summary and decision-tree diagram above are the fitted tree results required for this part.

# Predictions and confusion matrix
cat("\nQUESTION 1(d): first six predictions and number of predictions\n")
tree_pred <- predict(tree_fit, newdata = test_data)
tree_results <- data.frame(observed = test_data$Species, predicted = tree_pred)
print(head(tree_results))
cat("Prediction count:", length(tree_pred), "\n")
# Answer 1(d): The first six test observations are setosa, and the tree predicts setosa for all six. There are 30 predictions total.

cat("\nQUESTION 1(e): decision-tree confusion matrix\n")
tree_cm <- confusionMatrix(data = tree_pred, reference = test_data$Species)
print(tree_cm$table)
# Answer 1(e): The tree correctly predicts all 10 setosa and all 10 versicolor test flowers; it predicts 8 of 10 virginica correctly and classifies the other 2 as versicolor.

# Extract root split and a leaf prediction for Q1(f).
tree_model <- tree_fit$finalModel
root_variable <- as.character(tree_model$frame$var[1])
root_cutoff <- unname(tree_model$splits[1, "index"])
leaf_rows <- which(tree_model$frame$var == "<leaf>")
leaf_prediction <- levels(train_data$Species)[tree_model$frame$yval[leaf_rows[1]]]
cat("\nQUESTION 1(f): root split variable:", root_variable,
    "| cutoff:", root_cutoff,
    "| one terminal-node prediction:", leaf_prediction, "\n")
cat("Use the plotted tree to report the split direction and verify the chosen terminal node.\n")
# Answer 1(f): The first split is Petal.Length < 2.4, as displayed on the tree diagram. The left terminal node predicts setosa.

# Random forests; keep the same training data, control, and seed for each size.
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

cat("\nQUESTION 2(a): 500-tree forest summary\n")
print(forest_500)
# Answer 2(a): The printed summary above is for the random forest with 500 trees, trained on 120 observations using four predictors and three species classes.

# Compare OOB error at the specified forest sizes.
forest_comparison <- data.frame(
  trees = c(25, 100, 500),
  oob_error = c(
    forest_25$finalModel$err.rate[25, "OOB"],
    forest_100$finalModel$err.rate[100, "OOB"],
    forest_500$finalModel$err.rate[500, "OOB"]
  )
)
cat("\nQUESTION 2(b): OOB error comparison\n")
print(forest_comparison)
ggplot(forest_comparison, aes(trees, oob_error)) +
  geom_line() + geom_point(size = 3) +
  scale_x_continuous(breaks = c(25, 100, 500)) +
  scale_y_continuous(limits = c(0, NA)) +
  labs(x = "Number of trees", y = "OOB error (proportion)",
       title = "Three random forests: same data and mtry") +
  theme_bw()
# Answer 2(b): The comparison plot above shows the OOB error at 25, 100, and 500 trees.

# Q2(c): data-driven text to use in the short response.
lowest_row <- which.min(forest_comparison$oob_error)
cat("Lowest plotted OOB error:", forest_comparison$oob_error[lowest_row],
    "at", forest_comparison$trees[lowest_row], "trees.\n")
cat("Errors at 25, 100, and 500 trees:",
    paste(round(forest_comparison$oob_error, 4), collapse = ", "), "\n")
cat("Compare these values to state whether error generally decreases, increases, or changes little.\n")
# Answer 2(c): All three forests tie for the lowest plotted OOB error, at 0.05. The error changes very little as the number of trees increases from 25 to 500.

# OOB error curve for every prefix of the 500-tree forest.
oob_curve <- data.frame(
  trees = 1:500,
  oob_error = forest_500$finalModel$err.rate[, "OOB"]
)
ggplot(oob_curve, aes(trees, oob_error)) +
  geom_line() +
  scale_y_continuous(limits = c(0, NA)) +
  labs(x = "Number of trees used so far", y = "OOB error (proportion)",
       title = "OOB error as the 500-tree forest grows") +
  theme_bw()
# Answer 2(d): The OOB error fluctuates during roughly the first 80 trees, then settles at about 0.05 for the remainder of the curve.

# Variable importance
cat("\nQUESTION 2(e): variable importance scores\n")
forest_importance <- varImp(forest_500)
print(forest_importance)
plot(forest_importance)
importance_scores <- forest_importance$importance
cat("Largest displayed score(s):\n")
print(importance_scores[importance_scores[, 1] == max(importance_scores[, 1]), , drop = FALSE])
# Answer 2(e): Petal.Width has the largest displayed importance score overall, reaching 100 for virginica. Petal.Length is also highly important, especially for setosa and versicolor.

# Predictions and confusion matrix for the same 30 test rows.
cat("\nQUESTION 2(f): random-forest predictions and confusion matrix\n")
forest_pred <- predict(forest_500, newdata = test_data)
cat("Prediction count:", length(forest_pred), "\n")
forest_cm <- confusionMatrix(data = forest_pred, reference = test_data$Species)
print(forest_cm$table)
# Answer 2(f): The random forest makes 30 predictions. It correctly predicts all 10 setosa and all 10 versicolor test flowers; it predicts 8 of 10 virginica correctly and classifies the other 2 as versicolor.
