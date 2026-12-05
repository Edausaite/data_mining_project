# ROBUSTNESS CHECKS

library(caret)
library(dplyr)
library(readr)

input_file <- "data/food_categorized_checked.csv"
output_dir <- "output"

# Data preparation

food <- readr::read_csv(input_file, show_col_types = FALSE) %>%
  mutate(
    Food_Category = trimws(as.character(Food_Category)),
    Food_Category = na_if(Food_Category, ""),
    Food_Category = factor(Food_Category)
  )

macros_original <- c(
  "Fat", "Saturated Fats", "Monounsaturated Fats",
  "Polyunsaturated Fats", "Carbohydrates", "Sugars",
  "Protein", "Dietary Fiber", "Water"
)
minerals_original <- c(
  "Calcium", "Copper", "Iron", "Magnesium", "Manganese",
  "Phosphorus", "Potassium", "Selenium", "Zinc"
)

food <- readr::read_csv(input_file, show_col_types = FALSE) %>%
  mutate(
    Food_Category = trimws(as.character(Food_Category)),
    Food_Category = na_if(Food_Category, ""),
    Food_Category = factor(Food_Category)
  )

food <- food %>% filter(Selenium <= 2)

macros_original <- c(
  "Fat", "Saturated Fats", "Monounsaturated Fats",
  "Polyunsaturated Fats", "Carbohydrates", "Sugars",
  "Protein", "Dietary Fiber", "Water"
)
minerals_original <- c(
  "Calcium", "Copper", "Iron", "Magnesium", "Manganese",
  "Phosphorus", "Potassium", "Selenium", "Zinc"
)

model_columns_original <- unique(c(macros_original, minerals_original, "Food_Category"))
food <- food[complete.cases(food[, model_columns_original]), ]
food$Food_Category <- droplevels(food$Food_Category)

df <- as.data.frame(food)
names(df) <- make.names(names(df), unique = TRUE)
macros   <- make.names(macros_original)
minerals <- make.names(minerals_original)
df$Food_Category <- factor(df$Food_Category)
targets <- minerals

set.seed(321)
train_index <- caret::createDataPartition(df[[targets[1]]], p = 0.70, list = FALSE)
test_df <- df[-train_index, , drop = FALSE]

#1. Conventional R^2 from the existing RMSE 

var_test <- data.frame(
  Target   = targets,
  var_log  = sapply(targets, function(t) { y <- log1p(test_df[[t]]); mean((y - mean(y))^2) }),
  var_orig = sapply(targets, function(t) { y <- test_df[[t]];        mean((y - mean(y))^2) }),
  n_test   = nrow(test_df)
)

perf <- rbind(read.csv(file.path(output_dir, "model_A_performance.csv")),
              read.csv(file.path(output_dir, "model_B_performance.csv")))
perf <- merge(perf, var_test, by = "Target")
perf$R2_conv_log  <- 1 - perf$Test_RMSE_log^2      / perf$var_log
perf$R2_conv_orig <- 1 - perf$Test_RMSE_original^2 / perf$var_orig

write.csv(perf, file.path(output_dir, "model_performance_R2_conventional.csv"), row.names = FALSE)
print(var_test)

# 2. Random forest on ten repeated splits 

perfA <- read.csv(file.path(output_dir, "model_A_performance.csv"))
perfB <- read.csv(file.path(output_dir, "model_B_performance.csv"))
get_mtry <- function(perf, t) {
  bt <- perf$Best_Tune[perf$Target == t & perf$Algorithm == "Random_Forest"]
  as.numeric(sub("mtry=", "", bt))
}

res <- list()
for (s in 1:10) {
  set.seed(s)
  idx <- caret::createDataPartition(df[[targets[1]]], p = 0.70, list = FALSE)
  tr0 <- df[idx, ]; te0 <- df[-idx, ]
  for (t in targets) {
    for (m in c("A", "B")) {
      preds <- setdiff(macros, t)
      if (m == "B") preds <- c(preds, "Food_Category")
      tr <- tr0; te <- te0
      tr[[t]] <- log1p(tr[[t]]); te[[t]] <- log1p(te[[t]])
      mtry <- get_mtry(if (m == "A") perfA else perfB, t)
      set.seed(321)
      fit <- caret::train(reformulate(preds, t), data = tr, method = "rf",
                          preProcess = "zv", ntree = 500,
                          trControl = caret::trainControl(method = "none"),
                          tuneGrid = data.frame(mtry = mtry))
      p <- predict(fit, te); y <- te[[t]]
      res[[length(res) + 1]] <- data.frame(
        seed = s, Target = t, Model = m,
        R2_conv = 1 - sum((y - p)^2) / sum((y - mean(y))^2),
        R2_cor  = cor(y, p)^2)
    }
  }
  cat("split", s, "done\n")
}
rep_splits <- do.call(rbind, res)
write.csv(rep_splits, file.path(output_dir, "rf_repeated_splits.csv"), row.names = FALSE)

summ <- aggregate(cbind(R2_conv, R2_cor) ~ Target + Model, rep_splits,
                  function(x) c(mean = mean(x), sd = sd(x), min = min(x), max = max(x)))
print(summ, digits = 2)

# Number of splits in which category improved random forest
wide <- reshape(rep_splits[, c("seed", "Target", "Model", "R2_conv")],
                idvar = c("seed", "Target"), timevar = "Model", direction = "wide")
wide$diff <- wide$R2_conv.B - wide$R2_conv.A
print(aggregate(diff ~ Target, wide, function(x) c(mean = mean(x), improved = sum(x > 0))))
