library(tidyverse)
library(rpart)
library(rpart.plot)


# clean and explain  first, run, commit, and push data.
# step 1 load data

# Pull the racial percentage columns from your existing demographic_table
demo_pcts <- demographic_table %>%
  transmute(
    neighborhood = toupper(trimws(Name)),
    pct_white = as.numeric(`% White`),
    pct_hispanic = as.numeric(`% Hispanic/Latino`),
    pct_black = as.numeric(`% Black`),
    pct_asian = as.numeric(`% Asian`)
  )

# Join onto your existing combined_per_capita dataset
ml_data <- combined_per_capita %>%
  left_join(demo_pcts, by = "neighborhood")

# Explore row count and citywide median cutoff
nrow(ml_data)
median_access <- median(ml_data$stores_per_10k)
print(paste("Citywide median stores per 10k:", round(median_access, 3)))

# prepare data and create binary target 

# Binary target:
#   adequate_access = 1 -> Neighborhood has >= median stores per 10k residents (Adequate/Higher Access)
#   adequate_access = 0 -> Neighborhood has < median stores per 10k residents (Low Access)
ml_clean <- ml_data %>%
  mutate(
    adequate_access = if_else(stores_per_10k >= median_access, 1, 0)
  ) %>%
  filter(
    !is.na(adequate_access),
    !is.na(total_pop),
    !is.na(pct_black),
    !is.na(pct_hispanic),
    !is.na(pct_asian),
    !is.na(pct_white)
  ) %>%
  select(adequate_access, total_pop, pct_black, pct_hispanic, pct_asian, pct_white)

# Report total rows and share (%) of 0s and 1s
nrow(ml_clean)
table(ml_clean$adequate_access)
round(prop.table(table(ml_clean$adequate_access)) * 100, 1)

#80/20 Train-Test Split
set.seed(42)
train_idx <- sample(1:nrow(ml_clean), size = 0.80 * nrow(ml_clean))

train_data <- ml_clean[train_idx, ]
test_data  <- ml_clean[-train_idx, ]

nrow(train_data) # ~61 training neighborhoods
nrow(test_data)  # ~16 testing neighborhoods

# step 4 train decision trees

# Model 1 (Baseline): Population Size Only
tree_model_1 <- rpart(
  adequate_access ~ total_pop,
  data = train_data,
  method = "class",
  control = rpart.control(cp = 0.01, maxdepth = 4, minsplit = 8)
)

# Model 2 (Full Model): Population + Neighborhood Racial Composition
tree_model_2 <- rpart(
  adequate_access ~ total_pop + pct_black + pct_hispanic + pct_asian + pct_white,
  data = train_data,
  method = "class",
  control = rpart.control(cp = 0.01, maxdepth = 4, minsplit = 8)
)

# show decision tree
rpart.plot(
  tree_model_2,
  type = 4,
  extra = 104,
  fallen.leaves = TRUE,
  main = "Decision Tree: Predicting Adequate Grocery Access (1 = Yes, 0 = No)"
)

# Save the Decision Tree visual into your report/ folder
png("report/decision_tree_plot.png", width = 850, height = 550)
rpart.plot(
  tree_model_2,
  type = 4,
  extra = 104,
  fallen.leaves = TRUE,
  main = "Decision Tree: Predicting Adequate Grocery Access (1 = Yes, 0 = No)"
)
dev.off()

# step 5 evaluate and train test data

evaluate_tree <- function(model, dataset) {
  preds <- as.numeric(predict(model, newdata = dataset, type = "class")) - 1
  actual <- dataset$adequate_access
  
  cm <- table(Predicted = factor(preds, levels = c(0, 1)),
              Actual = factor(actual, levels = c(0, 1)))
  
  tn <- cm["0", "0"]
  tp <- cm["1", "1"]
  fn <- cm["0", "1"]
  fp <- cm["1", "0"]
  
  accuracy    <- (tp + tn) / sum(cm)
  sensitivity <- tp / (tp + fn)
  specificity <- tn / (tn + fp)
  
  list(
    confusion_matrix = cm,
    metrics = round(c(Accuracy = accuracy, Sensitivity = sensitivity, Specificity = specificity) * 100, 1)
  )
}

# Evaluate both models on training and test splits
eval_m1_train <- evaluate_tree(tree_model_1, train_data)
eval_m1_test  <- evaluate_tree(tree_model_1, test_data)
eval_m2_train <- evaluate_tree(tree_model_2, train_data)
eval_m2_test  <- evaluate_tree(tree_model_2, test_data)

# Print Test Confusion Matrices
print("--- Model 1 (Population Only) Test Confusion Matrix ---")
print(eval_m1_test$confusion_matrix)

print("--- Model 2 (Population + Demographics) Test Confusion Matrix ---")
print(eval_m2_test$confusion_matrix)

# Print Side-by-Side Comparison Table
model_comparison <- data.frame(
  Model = c("Model 1: Population Only", "Model 2: Population + Demographics"),
  Train_Accuracy = c(eval_m1_train$metrics["Accuracy"], eval_m2_train$metrics["Accuracy"]),
  Test_Accuracy  = c(eval_m1_test$metrics["Accuracy"],  eval_m2_test$metrics["Accuracy"]),
  Test_Sensitivity = c(eval_m1_test$metrics["Sensitivity"], eval_m2_test$metrics["Sensitivity"]),
  Test_Specificity = c(eval_m1_test$metrics["Specificity"], eval_m2_test$metrics["Specificity"])
)

print(model_comparison)
