packages <- c('caret', 'rpart', 'corrplot', 'rpart.plot', 'car',
              'VGAM', 'dplyr', 'caTools', 'class', 'ggplot2',
              'kernlab', 'glmnet', 'tidyr', 'reticulate', 'proxy')

invisible(lapply(packages, library, character.only = TRUE))

dir.create("output", showWarnings = FALSE)

### DATA PREPARTION 

# 1. Read the five files into one table ---------------------------------
file_names <- paste0("FOOD-DATA-GROUP", 1:5, ".csv")
all_files <- list()

for (name in file_names) {
  one_file <- read.csv(file.path("data", name), check.names = FALSE)
  bad_columns <- names(one_file) == "" | grepl("^Unnamed", names(one_file))
  one_file <- one_file[, !bad_columns]                         # drop index column
  one_file$group_file <- sub(".csv", "", name, fixed = TRUE)   # source file (for food categories later)
  all_files[[name]] <- one_file
}

food <- bind_rows(all_files)
food$id <- seq_len(nrow(food))   # adding unique food ID
food$`Nutrition Density` <- NULL   # not used
cat("Number of foods:", nrow(food), "\n")  

macros <- c("Fat", "Saturated Fats", "Monounsaturated Fats",
            "Polyunsaturated Fats", "Carbohydrates", "Sugars",
            "Protein", "Dietary Fiber", "Water")
minerals <- c("Calcium", "Copper", "Iron", "Magnesium", "Manganese",
              "Phosphorus", "Potassium", "Selenium", "Zinc")


# 2. Values per 100 g? (Figure 1) --------------------------------
# If yes, water + fat + carbohydrates + protein would be about 100 g
food$portion_g <- food$Water + food$Fat + food$Carbohydrates + food$Protein

cat("Share of foods with sum 90-110 g:",
    round(mean(food$portion_g >= 90 & food$portion_g <= 110), 3), "\n")   # ~0.04

ggplot(filter(food, portion_g > 0), aes(x = portion_g)) +
  geom_histogram(bins = 60, fill = "#4472C4") +
  geom_vline(xintercept = 100, linetype = "dashed", colour = "red") +
  scale_x_log10() +
  labs(x = "Water + fat + carbohydrates + protein (g, log scale)",
       y = "Number of foods",
       title = "Sum of main components per food (red line = 100 g)") +
  theme_minimal()
ggsave("output/fig1_portion_check.png", width = 8, height = 5, dpi = 300)


# 3. Convert to 100 g and clean (Table 1) --------------------------------
# Remove foods under 5 g (scaling up multiplies rounding errors)
step1 <- filter(food, portion_g >= 5)

# Convert: value / reference weight * 100
nutrient_columns <- setdiff(names(food)[sapply(food, is.numeric)], c("portion_g", "id"))
for (col in nutrient_columns) {
  step1[[col]] <- step1[[col]] / step1$portion_g * 100
}

# Remove impossible foods: a macronutrient above 100 g per 100 g
step2 <- step1[apply(step1[macros], 1, max) <= 100, ]

# Remove impossible foods: more sugar than carbohydrates (+0.1 for rounding)
step3 <- filter(step2, Sugars <= Carbohydrates + 0.1)

# Remove foods with mineral values shifted by one column
# (calcium -> copper, magnesium -> manganese, phosphorus -> potassium, potassium -> selenium)
step4 <- filter(step3, !(Copper > 5 & Calcium < 1))

food100 <- step4

cleaning <- data.frame(
  step = c("Original dataset", "Reference weight below 5 g",
           "Nutrient above 100 g per 100 g", "Sugars exceed total carbohydrates","Mineral values shifted by one column"),
  removed = c(NA, nrow(food) - nrow(step1), nrow(step1) - nrow(step2),
              nrow(step2) - nrow(step3), nrow(step3) - nrow(step4)),
  remaining = c(nrow(food), nrow(step1), nrow(step2), nrow(step3), nrow(step4))
)
print(cleaning)
write.csv(cleaning, "output/table1_cleaning_steps.csv", row.names = FALSE)

# 3b. Validation sample for the 100 g conversion --------------------------
set.seed(2025)   

check_cols <- c("Water", "Fat", "Carbohydrates", "Protein",
                "Calcium", "Iron", "Magnesium", "Potassium")

validation_sample <- food100 |>
  slice_sample(n = 10) |>
  select(id, food, portion_g, all_of(check_cols)) |>
  mutate(across(c(portion_g, all_of(check_cols)), \(x) round(x, 2)))

names(validation_sample)[names(validation_sample) %in% check_cols] <-
  paste0(check_cols, "_conv")


# portion weight shown on website
validation_sample$portion_site_g <- NA         
for (col in check_cols) validation_sample[[paste0(col, "_site")]] <- NA
validation_sample$url <- NA

write.csv(validation_sample, "output/validation_sample_template.csv", row.names = FALSE)

# 3c. Compare converted values with website values ------------------------
v <- read.csv("data/validation_sample.csv", strip.white = TRUE) |>
  filter(!is.na(id))

res <- v |>
  select(food, ends_with("_conv"), ends_with("_site")) |>
  pivot_longer(-food, names_to = c("nutrient", ".value"),
               names_pattern = "(.*)_(conv|site)") |>
  mutate(pct_diff = ifelse(site > 0, (conv - site) / site * 100, NA),
         abs_pct  = abs(pct_diff))

# Differences per food (median absolute % difference)
per_food <- res |>
  group_by(food) |>
  summarise(median_abs_pct = round(median(abs_pct, na.rm = TRUE), 1),
            n_compared     = sum(!is.na(abs_pct)))
print(per_food)

# Items excluded from the summary (see report):
# beef diced asda   - erroneous values in original record (scraping error)
# vegetable soup,
# potato chips bbq  - no unambiguous match on source website
# big n tasty       - discontinued, not available on source website
excluded <- c("beef diced asda", "vegetable soup",
              "potato chips barbecue", "big n tasty mcdonalds")

matched <- filter(res, !food %in% excluded, !is.na(abs_pct))

validation_summary <- data.frame(
  items            = n_distinct(matched$food),
  values_compared  = nrow(matched),
  median_abs_pct   = round(median(matched$abs_pct), 1),
  within_5pct      = round(mean(matched$abs_pct <= 5) * 100),
  within_10pct     = round(mean(matched$abs_pct <= 10) * 100),
  share_higher_pct = round(mean(matched$pct_diff > 0) * 100)
)
print(validation_summary)

write.csv(per_food, "output/table_validation_per_food.csv", row.names = FALSE)
write.csv(validation_summary, "output/table_validation_summary.csv", row.names = FALSE)


# 4. Share of zeros (targets need < 25% zeros) ---------------------------
vitamins <- grep("^Vitamin", names(food100), value = TRUE)
share_zero <- sapply(food100[c(minerals, vitamins)], function(x) mean(x == 0))
print(round(sort(share_zero), 3))


# 5. Mineral distributions(Figure 2) -----------------
minerals_long <- pivot_longer(food100[minerals], cols = everything(),
                              names_to = "mineral", values_to = "value")

ggplot(minerals_long, aes(x = value)) +
  geom_histogram(bins = 40, fill = "#4472C4") +
  facet_wrap(~ mineral, scales = "free") +
  labs(x = "Value per 100 g", y = "Number of foods", title = "Minerals: raw scale") +
  theme_minimal()
ggsave("output/fig2_minerals_raw.png", width = 10, height = 7, dpi = 300)

# log1p(x) = log(1 + x)
ggplot(minerals_long, aes(x = log1p(value))) +
  geom_histogram(bins = 40, fill = "#4472C4") +
  facet_wrap(~ mineral, scales = "free") +
  labs(x = "log(1 + value per 100 g)", y = "Number of foods", title = "Minerals: log scale") +
  theme_minimal()
ggsave("output/fig2_minerals_log.png", width = 10, height = 7, dpi = 300)


# 6. Spearman correlations --------
cor_matrix <- cor(food100[macros], food100[minerals], method = "spearman")
cor_table <- as.data.frame(as.table(cor_matrix))
names(cor_table) <- c("macronutrient", "mineral", "rho")

ggplot(cor_table, aes(x = mineral, y = macronutrient, fill = rho)) +
  geom_tile(colour = "white") +
  geom_text(aes(label = round(rho, 2)), size = 2.6) +
  scale_fill_gradient2(low = "#2166AC", mid = "white", high = "#B2182B",
                       limits = c(-1, 1)) +
  labs(x = NULL, y = NULL, fill = "Spearman\nrho",
       title = "Correlation between macronutrients and minerals (per 100 g)") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))
ggsave("output/fig3_correlations.png", width = 10, height = 6, dpi = 300)


# 7. Save the cleaned dataset - for modelling  --------------
write.csv(food100, "output/food_per100g_clean.csv", row.names = FALSE)
cat("Done:", nrow(food100), "foods saved\n")   
