# FOOD NUTRIENT ANALYSIS USING THE CATEGORIZED DATASET
# Model A: without Food_Category
# Model B: with Food_Category

packages <- c(
  "caret", "dplyr", "tidyr", "ggplot2", "readr",
  "glmnet", "kernlab", "randomForest"
)

missing_packages <- packages[!vapply(packages, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing_packages) > 0) {
  install.packages(missing_packages)
}
invisible(lapply(packages, library, character.only = TRUE))

# 1. Load categorized dataset

input_file <- "data/food_categorized_checked.csv"
output_dir <- "output"
dir.create(output_dir, showWarnings = FALSE, recursive = TRUE)

food <- readr::read_csv(input_file, show_col_types = FALSE)

required_columns <- c(
  "food", "Food_Category", "Fat", "Saturated Fats",
  "Monounsaturated Fats", "Polyunsaturated Fats",
  "Carbohydrates", "Sugars", "Protein", "Dietary Fiber", "Water",
  "Calcium", "Copper", "Iron", "Magnesium", "Manganese",
  "Phosphorus", "Potassium", "Selenium", "Zinc"
)

missing_columns <- setdiff(required_columns, names(food))
if (length(missing_columns) > 0) {
  stop("The input CSV is missing these columns: ", paste(missing_columns, collapse = ", "))
}

# The input is already normalized per 100 g. Do NOT convert it again.
# Keep the original portion_g column (if present) as source metadata only.
food <- food %>%
  mutate(
    Food_Category = trimws(as.character(Food_Category)),
    Food_Category = na_if(Food_Category, ""),
    Food_Category = factor(Food_Category)
  )

food <- food %>%
  mutate(
    Food_Category = trimws(as.character(Food_Category)),
    Food_Category = na_if(Food_Category, ""),
    Food_Category = factor(Food_Category)
  )

# Remove 26 foods with shifted mineral columns missed by the first rule
food <- food %>% filter(Selenium <= 2)        

cat("Number of foods loaded:", nrow(food), "\n")

cat("Number of foods loaded:", nrow(food), "\n")
cat("Number of food categories:", nlevels(droplevels(food$Food_Category)), "\n")
print(sort(table(food$Food_Category), decreasing = TRUE))

# 2. Check that the nutrient values are already per 100 g

macros_original <- c(
  "Fat", "Saturated Fats", "Monounsaturated Fats",
  "Polyunsaturated Fats", "Carbohydrates", "Sugars",
  "Protein", "Dietary Fiber", "Water"
)

minerals_original <- c(
  "Calcium", "Copper", "Iron", "Magnesium", "Manganese",
  "Phosphorus", "Potassium", "Selenium", "Zinc"
)

# For foods expressed per 100 g, the main components should usually
# sum to approximately 100 g (small deviations are possible).
food$component_sum <- rowSums(food[, c("Water", "Fat", "Carbohydrates", "Protein")], na.rm = FALSE)

component_check <- data.frame(
  foods = nrow(food),
  median_component_sum = median(food$component_sum, na.rm = TRUE),
  share_between_90_and_110 = mean(food$component_sum >= 90 & food$component_sum <= 110, na.rm = TRUE),
  share_within_95_and_105 = mean(food$component_sum >= 95 & food$component_sum <= 105, na.rm = TRUE)
)
print(component_check)
write.csv(component_check, file.path(output_dir, "table1_per100g_check.csv"), row.names = FALSE)

# No histogram is generated for this check; the numeric summary above is retained.

# 3. Dataset and category checks

category_counts <- food %>%
  count(Food_Category, name = "n_foods", sort = TRUE) %>%
  mutate(percentage = round(n_foods / sum(n_foods) * 100, 2))
print(category_counts)
write.csv(category_counts, file.path(output_dir, "table2_category_counts.csv"), row.names = FALSE)

# Keep rows with complete values for the predictors, targets and category.
# No nutrient values are rescaled or recalculated here.
model_columns_original <- unique(c(macros_original, minerals_original, "Food_Category"))
complete_rows <- complete.cases(food[, model_columns_original])
cat("Rows excluded due to missing model values/category:", sum(!complete_rows), "\n")
food <- food[complete_rows, ]
food$Food_Category <- droplevels(food$Food_Category)

# 4. Spearman correlations: Model A (all foods, without category)

# Model A: one overall Spearman correlation matrix using all foods.
calculate_spearman <- function(dat, macros, minerals) {
  out <- expand.grid(
    macronutrient = macros,
    mineral = minerals,
    stringsAsFactors = FALSE
  )

  out$rho <- mapply(
    FUN = function(x, y) {
      pair <- dat[, c(x, y), drop = FALSE]
      pair <- pair[complete.cases(pair), , drop = FALSE]
      if (nrow(pair) < 3 || length(unique(pair[[x]])) < 2 ||
          length(unique(pair[[y]])) < 2) return(NA_real_)
      suppressWarnings(cor(pair[[x]], pair[[y]], method = "spearman"))
    },
    x = out$macronutrient,
    y = out$mineral
  )
  out
}

plot_spearman_heatmap <- function(cor_data, plot_title, output_file,
                                  facet = FALSE, width = 10, height = 6) {
  p <- ggplot(cor_data, aes(x = mineral, y = macronutrient, fill = rho)) +
    geom_tile(colour = "white", linewidth = 0.3) +
    geom_text(aes(label = ifelse(is.na(rho), "", sprintf("%.2f", rho))),
              size = if (facet) 2.2 else 2.8) +
    scale_fill_gradient2(
      low = "#2166AC", mid = "white", high = "#B2182B",
      midpoint = 0, limits = c(-1, 1), na.value = "grey90"
    ) +
    labs(x = NULL, y = NULL, fill = "Spearman\nrho", title = plot_title) +
    theme_minimal() +
    theme(axis.text.x = element_text(angle = 45, hjust = 1),
          panel.grid = element_blank())
  if (facet) p <- p + facet_wrap(~ Food_Category)
  ggsave(output_file, p, width = width, height = height, dpi = 300)
  p
}

# Model A: pooled correlation across all foods.
cor_model_A <- calculate_spearman(food, macros_original, minerals_original)
write.csv(cor_model_A, file.path(output_dir, "spearman_model_A_all_foods.csv"), row.names = FALSE)
plot_spearman_heatmap(
  cor_model_A,
  "Model A: Spearman correlations across all foods",
  file.path(output_dir, "fig_spearman_model_A_all_foods.png")
)

# 5. Spearman correlations: Model B (Food_Category)

# Separate correlation matrix within each Food_Category.
category_sizes <- food %>%
  count(Food_Category, name = "n_foods")

cor_by_category <- food %>%
  group_by(Food_Category) %>%
  group_modify(~ calculate_spearman(.x, macros_original, minerals_original)) %>%
  ungroup() %>%
  mutate(Food_Category = as.character(Food_Category)) %>%
  left_join(mutate(category_sizes, Food_Category = as.character(Food_Category)),
            by = "Food_Category")

write.csv(cor_by_category,
          file.path(output_dir, "spearman_model_B_by_category.csv"),
          row.names = FALSE)

# Combined faceted plot: one panel per category.
plot_spearman_heatmap(
  cor_by_category,
  "Model B: Spearman correlations within each food category",
  file.path(output_dir, "fig_spearman_model_B_all_categories_faceted.png"),
  facet = TRUE,
  width = 16,
  height = max(8, 3.5 * ceiling(n_distinct(cor_by_category$Food_Category) / 3))
)

# Individual heatmap for every category.
category_plot_dir <- file.path(output_dir, "spearman_model_B_each_category")
dir.create(category_plot_dir, showWarnings = FALSE, recursive = TRUE)
for (category_name in sort(unique(cor_by_category$Food_Category))) {
  category_cor <- filter(cor_by_category, Food_Category == category_name)
  safe_name <- gsub("[^A-Za-z0-9]+", "_", category_name)
  safe_name <- gsub("^_|_$", "", safe_name)
  plot_spearman_heatmap(
    category_cor,
    paste0("Model B: Spearman correlations — ", category_name),
    file.path(category_plot_dir, paste0("spearman_", safe_name, ".png"))
  )
}

# Equal-weight arithmetic mean of category-specific rho values.
# Each category contributes equally, regardless of its number of foods.
cor_model_B_average <- cor_by_category %>%
  group_by(macronutrient, mineral) %>%
  summarise(
    rho = if (all(is.na(rho))) NA_real_ else mean(rho, na.rm = TRUE),
    sd_rho = if (sum(!is.na(rho)) < 2) NA_real_ else sd(rho, na.rm = TRUE),
    categories_contributing = sum(!is.na(rho)),
    .groups = "drop"
  )

write.csv(cor_model_B_average,
          file.path(output_dir, "spearman_model_B_average_across_categories.csv"),
          row.names = FALSE)
plot_spearman_heatmap(
  cor_model_B_average,
  "Model B: Mean Spearman rho across food categories (equal category weighting)",
  file.path(output_dir, "fig_spearman_model_B_average_across_categories.png")
)

# 6. Share of zero values (descriptive table only; no distribution plots) ----
vitamins <- grep("^Vitamin", names(food), value = TRUE)
zero_columns <- intersect(c(minerals_original, vitamins), names(food))
if (length(zero_columns) > 0) {
  share_zero <- vapply(food[, zero_columns, drop = FALSE],
                       function(x) mean(x == 0, na.rm = TRUE), numeric(1))
  zero_table <- data.frame(nutrient = names(share_zero),
                           share_zero = as.numeric(share_zero)) %>%
    arrange(desc(share_zero))
  print(zero_table)
  write.csv(zero_table, file.path(output_dir, "table_share_of_zeros.csv"), row.names = FALSE)
}

# 7. Prepare data for modelling

# make.names() ensures that column names can be used safely in formulas.
df <- as.data.frame(food)
names(df) <- make.names(names(df), unique = TRUE)

macros <- make.names(macros_original)
minerals <- make.names(minerals_original)

# The category is taken directly from the categorized CSV.
df$Food_Category <- factor(df$Food_Category)

targets <- minerals

# One shared 70:30 split for both models, allowing a fair comparison.
set.seed(321)
train_index <- caret::createDataPartition(df[[targets[1]]], p = 0.70, list = FALSE)
train_df <- df[train_index, , drop = FALSE]
test_df  <- df[-train_index, , drop = FALSE]

k_folds <- 8

# 8. Model fitting function --------------------------------------

fit_model_set <- function(train_data, test_data, include_category = FALSE, model_label = "Model A") {
  results <- list()
  fitted_models <- list()

  for (target in targets) {
    cat("\n", model_label, "- target:", target, "\n")

    predictors <- setdiff(macros, target)
    if (include_category) predictors <- c(predictors, "Food_Category")

    # Transform target only. Predictions are evaluated on both log and original scales.
    tr <- train_data
    te <- test_data
    tr[[target]] <- log1p(tr[[target]])
    te[[target]] <- log1p(te[[target]])

    set.seed(321)
    folds <- caret::createFolds(tr[[target]], k = k_folds, returnTrain = TRUE)
    ctrl <- caret::trainControl(method = "cv", index = folds)
    form <- stats::reformulate(predictors, response = target)

    p <- length(predictors)
    lambda_grid <- 10^seq(-3, 1, length.out = 30)
    enet_grid <- expand.grid(alpha = seq(0.1, 0.9, by = 0.1), lambda = lambda_grid)
    knn_grid <- data.frame(k = seq(3, 31, by = 2))
    rf_mtry <- sort(unique(pmax(1, pmin(p, c(2, floor(p / 2), p)))))
    rf_grid <- data.frame(mtry = rf_mtry)

    model_specs <- list(
      Linear_Regression = list(method = "lm", preProcess = c("zv", "YeoJohnson")),
      Lasso = list(method = "glmnet", preProcess = c("zv", "YeoJohnson"), tuneGrid = expand.grid(alpha = 1, lambda = lambda_grid)),
      Ridge = list(method = "glmnet", preProcess = c("zv", "YeoJohnson"), tuneGrid = expand.grid(alpha = 0, lambda = lambda_grid)),
      Elastic_Net = list(method = "glmnet", preProcess = c("zv", "YeoJohnson"), tuneGrid = enet_grid),
      KNN = list(method = "knn", preProcess = c("zv", "YeoJohnson", "center", "scale"), tuneGrid = knn_grid),
      SVM_Radial = list(method = "svmRadial", preProcess = c("zv", "YeoJohnson", "center", "scale"), tuneLength = 8),
      Random_Forest = list(method = "rf", preProcess = "zv", tuneGrid = rf_grid, ntree = 500)
    )

    for (model_name in names(model_specs)) {
      spec <- model_specs[[model_name]]
      args <- c(
        list(form = form, data = tr, method = spec$method, trControl = ctrl),
        spec[setdiff(names(spec), "method")]
      )

      set.seed(321)
      fit <- tryCatch(
        do.call(caret::train, args),
        error = function(e) {
          warning(model_label, " / ", target, " / ", model_name, " failed: ", conditionMessage(e))
          NULL
        }
      )
      if (is.null(fit)) next

      pred_log <- predict(fit, newdata = te)
      pred_original <- pmax(0, expm1(pred_log))
      observed_log <- te[[target]]
      observed_original <- expm1(observed_log)

      train_perf <- caret::getTrainPerf(fit)
      test_log_perf <- caret::defaultSummary(data.frame(obs = observed_log, pred = pred_log))
      test_original_perf <- caret::defaultSummary(data.frame(obs = observed_original, pred = pred_original))

      results[[length(results) + 1]] <- data.frame(
        Model = model_label,
        Target = target,
        Algorithm = model_name,
        Train_RMSE = train_perf$TrainRMSE[1],
        Train_R2 = train_perf$TrainRsquared[1],
        Train_MAE = train_perf$TrainMAE[1],
        Test_RMSE_log = unname(test_log_perf["RMSE"]),
        Test_R2_log = unname(test_log_perf["Rsquared"]),
        Test_MAE_log = unname(test_log_perf["MAE"]),
        Test_RMSE_original = unname(test_original_perf["RMSE"]),
        Test_R2_original = unname(test_original_perf["Rsquared"]),
        Test_MAE_original = unname(test_original_perf["MAE"]),
        Best_Tune = paste(names(fit$bestTune), fit$bestTune[1, ], sep = "=", collapse = "; "),
        stringsAsFactors = FALSE
      )

      fitted_models[[paste(target, model_name, sep = "__")]] <- fit
    }
  }

  list(
    performance = if (length(results)) bind_rows(results) else data.frame(),
    models = fitted_models
  )
}

# 9. Model A: without Food_Category

model_A <- fit_model_set(
  train_data = train_df,
  test_data = test_df,
  include_category = FALSE,
  model_label = "Model A - without category"
)

print(model_A$performance)
write.csv(model_A$performance, file.path(output_dir, "model_A_performance.csv"), row.names = FALSE)
saveRDS(model_A$models, file.path(output_dir, "model_A_fitted_models.rds"))

# 10. Model B: with existing Food_Category

model_B <- fit_model_set(
  train_data = train_df,
  test_data = test_df,
  include_category = TRUE,
  model_label = "Model B - with category"
)

print(model_B$performance)
write.csv(model_B$performance, file.path(output_dir, "model_B_performance.csv"), row.names = FALSE)
saveRDS(model_B$models, file.path(output_dir, "model_B_fitted_models.rds"))

# 11. Compare Model A and Model B

model_comparison <- bind_rows(model_A$performance, model_B$performance) %>%
  select(Model, Target, Algorithm, Test_RMSE_original, Test_R2_original, Test_MAE_original) %>%
  arrange(Target, Algorithm, Model)

print(model_comparison)
write.csv(model_comparison, file.path(output_dir, "model_A_vs_B_comparison.csv"), row.names = FALSE)

cat("\nAnalysis completed. Results saved in:", normalizePath(output_dir), "\n")
cat("Spearman outputs: Model A overall; Model B category-average, faceted, and individual category plots.\n")
