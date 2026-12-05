# ============================================================
# HYBRID FOOD CATEGORIZATION
# HEURISTICS + FOODEX2 EXPOSURE HIERARCHY LEVEL 1
# ============================================================
# Workflow:
# 1. Read the cleaned food dataset.
# 2. Apply ALL heuristic category rules to every food name.
# 3. Assign foods with exactly one heuristic match directly.
# 4. Query FoodEx2 only for foods with zero or multiple matches.
# 5. Retry unresolved FoodEx2 queries at threshold 20; flag these results.
# 6. Extract all FoodEx2 Base Term (BT) candidates.
# 6. Map BT candidates to official Exposure Hierarchy Level 1.
# 7. Calculate mean API accuracy per L1 category and select the
#    category with the highest mean accuracy.
# 8. Apply explicit default crosswalks for clear FoodEx2 L1 equivalents.
# 9. Use specific product-form heuristics only if FoodEx2 fails.
# 10. Export classification results, candidates, scores, cache,
#     ambiguous foods, unmatched foods, and review tables.
#
# Run from the project root.
#
# Required files:
#   data/food_per100g_clean.csv
#   data/efs310069e-sup-0002_appendixb.xlsx
#
# Important:
# FoodEx2 L1 labels are not guaranteed to correspond one-to-one
# with the heuristic taxonomy. Clear broad mappings are pre-filled;
# ambiguous L1 groups remain for review in the crosswalk file.
# ============================================================


# ----------------------------
# 0. PACKAGES
# ----------------------------

packages <- c(
  "readr", "dplyr", "stringr", "httr", "jsonlite",
  "readxl", "tibble", "tidyr", "purrr"
)

missing_packages <- packages[
  !vapply(packages, requireNamespace, logical(1), quietly = TRUE)
]

if (length(missing_packages) > 0) {
  install.packages(missing_packages)
}

invisible(lapply(packages, library, character.only = TRUE))

set.seed(321)


# ----------------------------
# 1. FILES AND SETTINGS
# ----------------------------

input_file <- "data/food_per100g_clean.csv"
hierarchy_file <- "data/efs310069e-sup-0002_appendixb.xlsx"

output_dir <- "output"
if (!dir.exists(output_dir)) {
  dir.create(output_dir, recursive = TRUE)
}

if (!file.exists(input_file)) {
  stop("Input file not found: ", input_file)
}

if (!file.exists(hierarchy_file)) {
  stop(
    "FoodEx2 hierarchy workbook not found: ", hierarchy_file,
    "\nPlace efs310069e-sup-0002_appendixb.xlsx in the data/ folder."
  )
}

# FoodEx2 API settings
api_url <- paste0(
  "https://efsa-innovation-01.efsa.europa.eu/",
  "foodexwebcomponentbackend/predict"
)

accuracy_threshold <- 40
fallback_accuracy_threshold <- 20  # retry only foods with no usable L1 at 40
language <- "en"
api_model <- "BT"
smart_accuracy <- FALSE
request_delay <- 0.06
api_timeout_seconds <- 60

# If TRUE, only foods requiring FoodEx2 are queried.
# This is the intended hybrid workflow.
query_only_fallback_foods <- TRUE

# Heuristic categories used by the keyword rules below.
heuristic_taxonomy <- c(
  "Fast food",
  "Dairy",
  "Meat",
  "Fish and seafood",
  "Eggs",
  "Sauces and condiments",
  "Herbs and spices",
  "Legumes, nuts and seeds",
  "Cereals and grains",
  "Fruit",
  "Vegetables",
  "Fats and oils",
  "Beverages",
  "Soups and stews",
  "Mixed dishes",
  "Sweets and desserts",
  "Other"
)


# ----------------------------
# 2. READ INPUT DATA
# ----------------------------

data_clean <- readr::read_csv(
  input_file,
  show_col_types = FALSE
)

if (!"food" %in% names(data_clean)) {
  stop("The input CSV must contain a column named 'food'.")
}

data_clean <- data_clean %>%
  mutate(
    food = trimws(as.character(food)),
    food_id_for_categorization = row_number()
  )

food_names <- data_clean %>%
  filter(!is.na(food), food != "") %>%
  distinct(food) %>%
  pull(food)

cat("Rows in input:", nrow(data_clean), "\n")
cat("Unique non-empty food names:", length(food_names), "\n")


# ----------------------------
# 3. HEURISTIC CLASSIFICATION
# ----------------------------
# Unlike case_when(), these rules do NOT stop at the first match.
# Every category whose pattern matches is recorded.
#
# This allows us to identify ambiguous foods and send them to
# FoodEx2 rather than making an arbitrary decision based on rule order.

food_rules <- list(

  "Fast food" =
    "mcdonalds|burger king|taco bell|wendys|kfc|subway|pizza hut|dominos|starbucks|dunkin|arbys|dairy queen",

  "Dairy" =
    "cheese|milk|yogurt|cream|\\bbutter\\b|kefir",

  "Meat" =
    "beef|pork|chicken|turkey|lamb|veal|\\bham\\b|bacon|sausage|salami|duck|liver|steak|mutton|chuck|mortadella|bologna|wurst|ostrich|\\bemu\\b|bison|caribou|venison|\\belk\\b|moose|buffalo|rabbit|goose|quail|pheasant|squab|turtle|spleen|tongue|tripe|hotdog|hot dog|frankfurter|pepperoni",

  "Fish and seafood" =
    "fish|salmon|tuna|\\bcod\\b|lingcod|trout|sardine|shrimp|crab|lobster|oyster|clam|mussel|pike|haddock|burbot|pollock|smelt|walleye|carp|snapper|\\broe\\b|anchovy|herring|tilapia|whiting|shad|shark|mullet|cisco|pompano|perch|flounder|mackerel|croaker|scup|sheepshead|bass|halibut|turbot|surimi|sturgeon|\\bspot\\b|\\bdrum\\b|\\bpout\\b|catfish|\\bsole\\b|\\beel\\b|squid|octopus|scallop|caviar|cusk|yellowtail|\\bling\\b|grouper|abalone|whelk|conch|jellyfish|milkfish",

  "Eggs" =
    "^eggs?\\b|scrambled egg|egg yolk|egg white|omelet",

  "Sauces and condiments" =
    "gravy|sauce|vinegar|catsup|ketchup|salsa|relish|sofrito|adobo|au jus|mustard|dressing",

  "Herbs and spices" =
    "thyme|\\bmace\\b|curry|coriander|wasabi|spice|cinnamon|oregano|basil|paprika|nutmeg|clove|cumin|sage|rosemary|\\bdill\\b|parsley|turmeric|saffron|tarragon|marjoram",

  "Legumes, nuts and seeds" =
    "bean|lentil|\\bpeas?\\b|chickpea|tofu|soy|nut|almond|walnut|cashew|seed|sesame|peanut butter|almond butter|nut butter|hummus|tahini|tempeh|meatless|vegetarian|meat extender|hanfprotein|lupin|pecan|trail mix|studentenfutter|sesame butter|sunflower butter|cashew butter|acorn|breadnut|breadfruit seeds|peanut topping",

  "Cereals and grains" =
    "bread|rice|pasta|cereal|\\boats?\\b|oatmeal|wheat|flour|cracker|noodle|bagel|muffin|amaranth|triticale|barley|bulgur|quinoa|millet|buckwheat|couscous|teff|kamut|spelt|sorghum|\\brye\\b|semolina|bran\\b|kelloggs|granola|macaroni|waffle|tortilla|crouton|focaccia|arepa|biscuit|pretzel|keikitos|toast|popover|pancake|hotcake|dinner roll|bread roll|egg bread",

  "Fruit" =
    "applesauce|apple sauce|apple|banana|orange|berr|grape|pear|peach|plum|cherr|mango|melon|juice|kiwi|rowan|tangerine|prune|\\bfigs?\\b|currant|plantain|rose hip|lemon|\\blimes?\\b|abiyuch|persimmon|carambola|starfruit|feijoa|jeijoa|rambutan|apricot|papaya|pineapple|guava|nectarine|grapefruit|lychee|\\bdates?\\b|raisin|sapote|loquat|naranjilla|lulo|sapodilla|pummelo|soursop",

  "Vegetables" =
    "butternut|water chestnut|pickled cucumber|pickles|potato|tomato|carrot|onion|lettuce|spinach|broccoli|cabbage|bell pepper|sweet pepper|jalapeno|banana pepper|chili pepper|pimento|corn|squash|cattail|chayote|gourd|borage|dandelion|cress|fireweed|greens|kale|celery|cucumber|zucchini|eggplant|asparagus|mushroom|fungus|radish|beet|turnip|okra|artichoke|leek|garlic|cauliflower|sprout|fries|jute|romanesco|nopales|rutabaga|pickle|tomatillo|taro|purslane|drumstick leaves|drumstick pods|pumpkin|salsify|burdock|sesbania|\\byam\\b|arrowhead|vegetable chips|seaweed|endive|roselle|mustard spinach|cloud ear",

  "Fats and oils" =
    "goose fat|tallow|shortening|\\blard\\b|\\boils?\\b|margarine|mayonnaise|ghee|fish oil|cod liver oil|sheanut oil|teaseed oil|tomato seed oil|tomatoseed oil",

  "Beverages" =
    "\\btea\\b|juice|lemonade|limeade|coconut water|coconut milk|almond milk|soy milk|oat milk|rice milk|soda|coffee|beer|bier|wine|drink|\\bwater\\b|whiskey|tequila|daiquiri|vodka|\\brum\\b|\\bgin\\b|liqueur|cocktail|cola|sprite|ginger ale|espresso|cappuccino|cocoa|gatorade|powerade|energy|throttle|beverage|nectar|horchata|punch|glucerna",

  "Soups and stews" =
    "soup|broth|consomme|stew|chowder|bisque|gazpacho",

  "Mixed dishes" =
    "lasagna|ravioli|spaghetti|pizza|taco|burrito|tamale|pupusa|tostada|nachos|enchilada|enchirito|chimichanga|quesadilla|casserole|pot pie|sandwich|burger|salad|succotash|loaf|arroz|wonton|egg roll|spring roll|chow mein|stir fry|hash",

  "Sweets and desserts" =
    "arroz con leche|dulce de leche|honey|ladyfinger|sucker|licorice|doughnut|donut|ice cream|chocolate|candy|cookie|cake|\\bpie\\b|sugar|syrup|\\bjam\\b|dessert|pastry|marshmallow|fudge|halavah|praline|mints|gum drop|skittles|caramel|jell|fruit leather|clif bar|granola bar|frosting|fondant|sweetener|splenda|saccharin|aspartame|pudding|brownie|eclair|cinnamon roll|wafer|molasses|grenadine|pectin|tapioca|butterscotch|fudge syrup|milk chocolate|chocolate cream pie|chocolate coated donut|toaster pastry|fruit toaster pastry|cinnamon toaster pastry|sweet cinnamon rolls"
)

# Normalize only for matching. Original food names remain unchanged.
food_lookup <- tibble::tibble(
  food = food_names,
  food_lower = stringr::str_to_lower(stringr::str_squish(food_names))
)

# Calculate every matching category for each food.
heuristic_matches <- lapply(seq_len(nrow(food_lookup)), function(i) {

  current_food <- food_lookup$food[i]
  current_name <- food_lookup$food_lower[i]

  matched_categories <- names(food_rules)[
    vapply(
      food_rules,
      function(pattern) {
        stringr::str_detect(current_name, stringr::regex(pattern))
      },
      logical(1)
    )
  ]

  tibble::tibble(
    food = current_food,
    heuristic_categories = if (length(matched_categories) == 0) {
      NA_character_
    } else {
      paste(matched_categories, collapse = " | ")
    },
    n_heuristic_categories = length(matched_categories),
    heuristic_category = if (length(matched_categories) == 1) {
      matched_categories[[1]]
    } else {
      NA_character_
    }
  )
})

heuristic_results <- dplyr::bind_rows(heuristic_matches)

# Correct known false-positive keyword matches.
# These exclusions keep the broad rules useful without treating every
# occurrence of "butter", "pepper", "lemon", or "juice" as a separate food.
heuristic_results <- heuristic_results %>%
  left_join(food_lookup, by = "food") %>%
  mutate(
    heuristic_categories = purrr::map2_chr(
      heuristic_categories, food_lower,
      function(categories, nm) {
        if (is.na(categories)) return(NA_character_)
        x <- strsplit(categories, " | ", fixed = TRUE)[[1]]

        # Nut/fruit butters are not dairy butter.
        if (str_detect(nm, "peanut butter|almond butter|cashew butter|sunflower butter|nut butter|apple butter")) {
          x <- setdiff(x, "Dairy")
        }

        # Milkfish is a fish, not a dairy product.
        if (str_detect(nm, "milkfish")) {
          x <- setdiff(x, "Dairy")
        }

        # Lemon as a flavouring in a named savoury dish is not a fruit item.
        if (str_detect(nm, "lemon chicken|lemon pepper chicken")) {
          x <- setdiff(x, "Fruit")
        }

        # Juice in a food name should not automatically create a fruit flag
        # when the product is explicitly a beverage.
        if (str_detect(nm, "carrot juice|lemonade|limeade|energy drink|soda")) {
          x <- setdiff(x, "Fruit")
        }

        # Chocolate milk/yogurt are dairy products with a flavour; retain
        # the dessert flag only when the name explicitly denotes dessert.
        if (str_detect(nm, "chocolate milk|chocolate yogurt")) {
          x <- setdiff(x, "Sweets and desserts")
        }

        paste(unique(x), collapse = " | ")
      }
    ),
    heuristic_categories = na_if(heuristic_categories, ""),
    n_heuristic_categories = if_else(
      is.na(heuristic_categories), 0L,
      lengths(strsplit(heuristic_categories, " | ", fixed = TRUE))
    ),
    heuristic_category = if_else(
      n_heuristic_categories == 1L,
      heuristic_categories,
      NA_character_
    )
  ) %>%
  select(-food_lower)

# Specific fallback classification is used ONLY if FoodEx2 cannot return
# a usable L1 category. It is intentionally conservative and prioritizes
# explicit product forms over incidental ingredient words.
specific_fallback_category <- function(food) {
  nm <- stringr::str_to_lower(stringr::str_squish(food))

  # Explicit exceptions for ambiguous names in the current dataset.
  if (str_detect(nm, "almond butter|cashew butter|peanut butter")) {
    return("Legumes, nuts and seeds")
  }
  if (str_detect(nm, "capers")) {
    return("Sauces and condiments")
  }
  if (str_detect(nm, "honey loaf")) {
    return("Sweets and desserts")
  }
  if (str_detect(nm, "peppered loaf")) {
    return("Meat")
  }
  if (str_detect(nm, "bakers yeast|baker's yeast|gelatin powder")) {
    return("Other")
  }
  if (str_detect(nm, "acorn flour")) {
    return("Legumes, nuts and seeds")
  }
  if (str_detect(nm, "mcdonald|burger king|taco bell|wendys|kfc|subway|pizza hut|dominos|starbucks|dunkin|arbys|dairy queen")) {
    return("Fast food")
  }
  if (str_detect(nm, "soup|chowder|bisque|broth|consomme|stew")) {
    return("Soups and stews")
  }
  if (str_detect(nm, "sandwich|tamale|taco|tostada|nachos|burrito|chimichanga|enchilada|enchirito|quesadilla|casserole|pot pie|egg roll|spring roll|pizza|lasagna|ravioli|salad|hash|wonton|beef flavored rice|pasta .*ground beef|potato scalloped")) {
    return("Mixed dishes")
  }
  if (str_detect(nm, "sauce|gravy|dressing|vinaigrette|marinara")) {
    return("Sauces and condiments")
  }
  if (str_detect(nm, "juice|lemonade|limeade|soda|energy drink|wine|coffee|tea|beverage|smoothie|cocoa|milkshake|amp energy")) {
    return("Beverages")
  }
  if (str_detect(nm, "fish oil|cod liver oil|sheanut oil|teaseed oil|tomatoseed oil|oil")) {
    return("Fats and oils")
  }
  if (str_detect(nm, "pie|butterscotch|fudge|chocolate|donut|doughnut|toaster pastry|cinnamon roll|sweet roll|pastry|cookie|cake|candy|dessert|syrup")) {
    return("Sweets and desserts")
  }
  if (str_detect(nm, "cheese|milk|yogurt|kefir|cream")) {
    return("Dairy")
  }
  if (str_detect(nm, "jellyfish|milkfish|lingcod|cod|salmon|tuna|shrimp|crab|lobster|clam|oyster|mussel|fish")) {
    return("Fish and seafood")
  }
  if (str_detect(nm, "beef|pork|chicken|turkey|ham|bacon|sausage|steak|lamb|veal|duck|meatloaf|meat")) {
    return("Meat")
  }
  if (str_detect(nm, "noodle|pasta|bread|bagel|biscuit|pancake|hotcake|french toast|flour|rice|wheat|cereal|barley|roll|cracker|pastry|sprouted wheat|egg bread|cheese bread")) {
    return("Cereals and grains")
  }
  if (str_detect(nm, "nut cereal")) {
    return("Cereals and grains")
  }
  if (str_detect(nm, "peanut butter|cashew butter|acorn|breadnut|breadfruit seed|peanut|nut|seed|bean|lentil|chickpea|radish seeds")) {
    return("Legumes, nuts and seeds")
  }
  if (str_detect(nm, "peppercorn|celery seed|mustard seed|cinnamon|thyme|basil|oregano|cumin|paprika|spice")) {
    return("Herbs and spices")
  }
  if (str_detect(nm, "potato|spinach|endive|roselle|radish|drumstick pod|banana pepper|pimento|water chestnut|peas|onion|carrot|tomato|mushroom|fungus|vegetable|cucumber|cabbage|corn|celery|cloud ear")) {
    return("Vegetables")
  }
  if (str_detect(nm, "apple|apricot|blueberry|berry|guava|lemon|orange|banana|fruit|grape|peach|pear|plum")) {
    return("Fruit")
  }
  if (str_detect(nm, "egg")) {
    return("Eggs")
  }

  NA_character_
}

heuristic_results <- heuristic_results %>%
  mutate(
    heuristic_fallback_category = vapply(
      food, specific_fallback_category, character(1)
    )
  )

# Foods with exactly one match are classified directly.
# Foods with zero or multiple matches are sent to FoodEx2.
foods_for_foodex2 <- heuristic_results %>%
  filter(n_heuristic_categories != 1) %>%
  pull(food)

cat("\nHeuristic classification summary:\n")
print(
  heuristic_results %>%
    count(n_heuristic_categories, name = "Number_of_foods") %>%
    arrange(n_heuristic_categories)
)

cat(
  "\nFoods assigned directly by heuristics:",
  sum(heuristic_results$n_heuristic_categories == 1),
  "\nFoods requiring FoodEx2:",
  length(foods_for_foodex2),
  "\n"
)

readr::write_csv(
  heuristic_results,
  file.path(output_dir, "heuristic_all_category_matches.csv")
)

readr::write_csv(
  heuristic_results %>%
    filter(n_heuristic_categories > 1),
  file.path(output_dir, "heuristic_ambiguous_foods.csv")
)

readr::write_csv(
  heuristic_results %>%
    filter(n_heuristic_categories == 0),
  file.path(output_dir, "heuristic_unmatched_foods.csv")
)


# ----------------------------
# 4. LOAD OR INITIALIZE FOODEX2 API CACHE
# ----------------------------
# The cache now stores the threshold used for each query, allowing a
# second, lower-threshold request without overwriting the original result.
# Legacy cache rows are interpreted as threshold 40.

cache_file <- file.path(output_dir, "foodex2_api_cache.csv")

if (file.exists(cache_file)) {
  api_cache <- readr::read_csv(cache_file, show_col_types = FALSE)

  required_cache_columns <- c("food", "api_status", "response_json")
  if (!all(required_cache_columns %in% names(api_cache))) {
    stop("Existing FoodEx2 cache has an unexpected structure: ", cache_file)
  }

  if (!"query_threshold" %in% names(api_cache)) {
    api_cache$query_threshold <- accuracy_threshold
  }

  api_cache <- api_cache %>%
    mutate(query_threshold = as.numeric(query_threshold))

} else {
  api_cache <- tibble::tibble(
    food = character(),
    query_threshold = double(),
    api_status = character(),
    response_json = character()
  )
}

api_cache <- api_cache %>%
  mutate(
    query_threshold = if_else(
      is.na(query_threshold), as.numeric(accuracy_threshold),
      query_threshold
    )
  )

# Query at the primary threshold first.
has_primary_cache <- api_cache %>%
  filter(query_threshold == accuracy_threshold, api_status == "ok") %>%
  distinct(food) %>%
  pull(food)

foods_to_query_primary <- setdiff(
  foods_for_foodex2,
  has_primary_cache
)

cat("\nFoodEx2 fallback foods:", length(foods_for_foodex2), "\n")
cat("Primary-threshold cached foods:", length(has_primary_cache), "\n")
cat("New primary-threshold requests:", length(foods_to_query_primary), "\n")


# ----------------------------
# 5. FOODEX2 API REQUEST FUNCTION
# ----------------------------

request_foodex2 <- function(food, threshold) {

  response <- tryCatch(
    httr::GET(
      url = api_url,
      query = list(
        desc = food,
        thld = threshold,
        lang = language,
        model = api_model,
        smartAcc = tolower(as.character(smart_accuracy))
      ),
      httr::user_agent("R hybrid food categorization workflow"),
      httr::timeout(api_timeout_seconds)
    ),
    error = function(e) e
  )

  if (inherits(response, "error")) {
    return(tibble::tibble(
      food = food,
      query_threshold = as.numeric(threshold),
      api_status = paste0("request_error: ", conditionMessage(response)),
      response_json = NA_character_
    ))
  }

  response_text <- httr::content(
    response, as = "text", encoding = "UTF-8"
  )

  if (httr::http_error(response)) {
    return(tibble::tibble(
      food = food,
      query_threshold = as.numeric(threshold),
      api_status = paste0("http_", httr::status_code(response)),
      response_json = response_text
    ))
  }

  parsed <- tryCatch(
    jsonlite::fromJSON(response_text, simplifyVector = FALSE),
    error = function(e) NULL
  )

  if (is.null(parsed)) {
    return(tibble::tibble(
      food = food,
      query_threshold = as.numeric(threshold),
      api_status = "invalid_json",
      response_json = response_text
    ))
  }

  tibble::tibble(
    food = food,
    query_threshold = as.numeric(threshold),
    api_status = "ok",
    response_json = response_text
  )
}

run_foodex_queries <- function(foods, threshold) {

  if (length(foods) == 0) return(invisible(NULL))

  for (i in seq_along(foods)) {

    current_food <- foods[[i]]

    cat(
      "\rFoodEx2 (threshold ", threshold, "): ",
      i, "/", length(foods),
      " - ", substr(current_food, 1, 50),
      "                    ",
      sep = ""
    )

    one_result <- request_foodex2(current_food, threshold)

    api_cache <<- bind_rows(
      api_cache %>%
        filter(
          !(food == current_food & query_threshold == threshold)
        ),
      one_result
    )

    readr::write_csv(api_cache, cache_file)
    Sys.sleep(request_delay)
  }

  cat("\n")
}

run_foodex_queries(
  foods_to_query_primary,
  accuracy_threshold
)

# Save primary cache before candidate extraction.
readr::write_csv(api_cache, cache_file)


# ----------------------------
# 7. EXTRACT ALL FOODEX2 BASE TERM CANDIDATES
# ----------------------------

extract_candidates <- function(food, response_json, query_threshold) {

  if (is.na(response_json) || response_json == "") {
    return(tibble::tibble())
  }

  parsed <- tryCatch(
    jsonlite::fromJSON(
      response_json,
      simplifyVector = FALSE
    ),
    error = function(e) NULL
  )

  if (is.null(parsed)) {
    return(tibble::tibble())
  }

  # API responses may use either BT or bt.
  candidates <- parsed$BT
  if (is.null(candidates)) {
    candidates <- parsed$bt
  }

  if (is.null(candidates) || length(candidates) == 0) {
    return(tibble::tibble())
  }

  candidate_rows <- lapply(seq_along(candidates), function(i) {

    x <- candidates[[i]]

    tibble::tibble(
      food = food,
      query_threshold = as.numeric(query_threshold),
      prediction = as.integer(i),

      termCode = if (is.null(x$termCode)) {
        NA_character_
      } else {
        as.character(x$termCode)
      },

      termExtendedName = if (is.null(x$termExtendedName)) {
        NA_character_
      } else {
        as.character(x$termExtendedName)
      },

      scopeNote = if (is.null(x$termScopeNote)) {
        NA_character_
      } else {
        as.character(x$termScopeNote)
      },

      acc = if (is.null(x$acc)) {
        NA_real_
      } else {
        suppressWarnings(as.numeric(x$acc))
      },

      deprecated = if (is.null(x$deprecated)) {
        NA_integer_
      } else {
        suppressWarnings(as.integer(x$deprecated))
      },

      detailLevel = if (is.null(x$detailLevel)) {
        NA_character_
      } else {
        as.character(x$detailLevel)
      },

      fullCode = if (is.null(x$allFacets)) {
        NA_character_
      } else {
        as.character(x$allFacets)
      }
    )
  })

  dplyr::bind_rows(candidate_rows)
}

candidate_list <- lapply(seq_len(nrow(api_cache)), function(i) {

  if (api_cache$api_status[i] != "ok") {
    return(tibble::tibble())
  }

  # In the hybrid workflow, only fallback foods are relevant.
  if (query_only_fallback_foods &&
      !api_cache$food[i] %in% foods_for_foodex2) {
    return(tibble::tibble())
  }

  extract_candidates(
    api_cache$food[i],
    api_cache$response_json[i],
    api_cache$query_threshold[i]
  )
})

all_candidates <- dplyr::bind_rows(candidate_list)

if (nrow(all_candidates) == 0) {

  all_candidates <- tibble::tibble(
    food = character(),
    query_threshold = double(),
    prediction = integer(),
    termCode = character(),
    termExtendedName = character(),
    scopeNote = character(),
    acc = double(),
    deprecated = integer(),
    detailLevel = character(),
    fullCode = character()
  )

} else {

  all_candidates <- all_candidates %>%
    arrange(food, desc(acc), prediction)
}

cat("\nFoodEx2 Base Term candidates:", nrow(all_candidates), "\n")

readr::write_csv(
  all_candidates,
  file.path(output_dir, "foodex2_api_all_candidates.csv")
)


# ----------------------------
# 8. MAP BASE TERMS TO EXPOSURE HIERARCHY LEVEL 1
# ----------------------------

terms <- readxl::read_excel(
  hierarchy_file,
  sheet = "term",
  .name_repair = "unique"
)

required_term_columns <- c(
  "termCode",
  "termExtendedName",
  "expoParentCode",
  "expoHierarchyCode"
)

missing_term_columns <- setdiff(
  required_term_columns,
  names(terms)
)

if (length(missing_term_columns) > 0) {
  stop(
    "The workbook term sheet is missing required columns: ",
    paste(missing_term_columns, collapse = ", ")
  )
}

terms <- terms %>%
  mutate(
    termCode = as.character(termCode),
    expoParentCode = as.character(expoParentCode),
    expoHierarchyCode = as.character(expoHierarchyCode)
  )

# Exposure Hierarchy roots represent Level 1 categories.
exposure_roots <- terms %>%
  filter(expoParentCode == "root") %>%
  transmute(
    FoodEx2_Level1_Code = termCode,
    FoodEx2_Category = termExtendedName,
    Level1_Hierarchy_Code = expoHierarchyCode
  )

if (nrow(exposure_roots) == 0) {
  stop(
    "No Exposure Hierarchy root terms found ",
    "(expoParentCode == 'root')."
  )
}

term_to_level1 <- terms %>%
  filter(
    !is.na(expoHierarchyCode),
    expoHierarchyCode != ""
  ) %>%
  mutate(
    Level1_Hierarchy_Code = stringr::str_extract(
      expoHierarchyCode,
      "^[^.]+"
    )
  ) %>%
  left_join(
    exposure_roots,
    by = "Level1_Hierarchy_Code"
  ) %>%
  select(
    termCode,
    FoodEx2_Level1_Code,
    FoodEx2_Category
  ) %>%
  distinct(termCode, .keep_all = TRUE)

all_candidates <- all_candidates %>%
  left_join(
    term_to_level1,
    by = "termCode"
  )

# Identify foods that did not obtain a mapped L1 category at threshold 40.
primary_l1_foods <- all_candidates %>%
  filter(
    query_threshold == accuracy_threshold,
    !is.na(FoodEx2_Level1_Code),
    !is.na(acc)
  ) %>%
  distinct(food) %>%
  pull(food)

foods_for_low_threshold_retry <- setdiff(
  foods_for_foodex2,
  primary_l1_foods
)

has_low_cache <- api_cache %>%
  filter(
    query_threshold == fallback_accuracy_threshold,
    api_status == "ok"
  ) %>%
  distinct(food) %>%
  pull(food)

foods_to_query_low <- setdiff(
  foods_for_low_threshold_retry,
  has_low_cache
)

cat(
  "\nFoods unresolved at threshold ", accuracy_threshold, ": ",
  length(foods_for_low_threshold_retry),
  "\nNew retry requests at threshold ", fallback_accuracy_threshold, ": ",
  length(foods_to_query_low), "\n",
  sep = ""
)

run_foodex_queries(
  foods_to_query_low,
  fallback_accuracy_threshold
)

readr::write_csv(api_cache, cache_file)

# Re-extract candidate rows from all cached requests, including retries.
candidate_list <- lapply(seq_len(nrow(api_cache)), function(i) {
  if (api_cache$api_status[i] != "ok") return(tibble::tibble())
  if (!api_cache$food[i] %in% foods_for_foodex2) return(tibble::tibble())

  extract_candidates(
    api_cache$food[i],
    api_cache$response_json[i],
    api_cache$query_threshold[i]
  )
})

all_candidates <- bind_rows(candidate_list) %>%
  left_join(term_to_level1, by = "termCode")

# Prefer threshold-40 candidates if any map to L1. Otherwise use threshold 20.
foods_with_primary_l1 <- all_candidates %>%
  filter(
    query_threshold == accuracy_threshold,
    !is.na(FoodEx2_Level1_Code),
    !is.na(acc)
  ) %>%
  distinct(food) %>%
  pull(food)

all_candidates_for_scoring <- all_candidates %>%
  filter(
    (food %in% foods_with_primary_l1 &
       query_threshold == accuracy_threshold) |
      (!food %in% foods_with_primary_l1 &
         query_threshold == fallback_accuracy_threshold)
  ) %>%
  group_by(food) %>%
  mutate(
    has_active_candidate = any(is.na(deprecated) | deprecated == 0)
  ) %>%
  filter(
    !has_active_candidate | is.na(deprecated) | deprecated == 0
  ) %>%
  ungroup()

readr::write_csv(
  all_candidates,
  file.path(output_dir, "foodex2_api_all_candidates_with_l1.csv")
)

readr::write_csv(
  all_candidates_for_scoring,
  file.path(output_dir, "foodex2_candidates_used_for_scoring.csv")
)


# ----------------------------
# 9. CALCULATE MEAN ACCURACY PER L1 CATEGORY
# ----------------------------

if (nrow(all_candidates) > 0) {

  l1_category_scores <- all_candidates_for_scoring %>%
    filter(
      !is.na(FoodEx2_Category),
      !is.na(FoodEx2_Level1_Code),
      !is.na(acc)
    ) %>%
    group_by(
      food,
      FoodEx2_Level1_Code,
      FoodEx2_Category
    ) %>%
    summarise(
      Mean_Accuracy = mean(acc),
      Max_Accuracy = max(acc),
      Candidate_Count = n(),
      Selected_Query_Threshold = first(query_threshold),
      .groups = "drop"
    ) %>%
    arrange(
      food,
      desc(Mean_Accuracy),
      desc(Max_Accuracy),
      desc(Candidate_Count)
    )

} else {

  l1_category_scores <- tibble::tibble(
    food = character(),
    FoodEx2_Level1_Code = character(),
    FoodEx2_Category = character(),
    Mean_Accuracy = double(),
    Max_Accuracy = double(),
    Candidate_Count = integer(),
    Selected_Query_Threshold = double()
  )
}

readr::write_csv(
  l1_category_scores,
  file.path(output_dir, "foodex2_api_l1_category_scores.csv")
)

# Select the L1 category with the highest mean accuracy per food.
# Max_Accuracy and Candidate_Count break exact mean ties.
selected_l1_scored <- l1_category_scores %>%
  group_by(food) %>%
  arrange(
    desc(Mean_Accuracy),
    desc(Max_Accuracy),
    desc(Candidate_Count),
    FoodEx2_Level1_Code,
    .by_group = TRUE
  ) %>%
  slice(1) %>%
  ungroup()

selected_l1 <- tibble::tibble(
  food = foods_for_foodex2
) %>%
  left_join(
    selected_l1_scored,
    by = "food"
  ) %>%
  mutate(
    FoodEx2_Review_Required = is.na(FoodEx2_Category),
    FoodEx2_Low_Threshold_Retry = (
      !is.na(Selected_Query_Threshold) &
        Selected_Query_Threshold == fallback_accuracy_threshold
    )
  )

readr::write_csv(
  selected_l1,
  file.path(output_dir, "foodex2_api_selected_l1_categories.csv")
)


# ----------------------------
# 10. CREATE / LOAD FOODEX2-TO-HEURISTIC CROSSWALK
# ----------------------------
# Clear FoodEx2 L1 equivalents are pre-mapped. User edits are preserved.

crosswalk_file <- file.path(output_dir, "foodex2_l1_crosswalk.csv")

foodex2_default_mapping <- c(
  "Grains and grain-based products" = "Cereals and grains",
  "Composite dishes" = "Mixed dishes",
  "Meat and meat products" = "Meat",
  "Vegetables and vegetable products" = "Vegetables",
  "Fruit and vegetable juices and nectars (including concentrates)" = "Beverages",
  "Animal and vegetable fats and oils and primary derivatives thereof" = "Fats and oils",
  "Seasoning, sauces and condiments" = "Sauces and condiments",
  "Sugar and similar, confectionery and water-based sweet desserts" = "Sweets and desserts",
  "Fruit and fruit products" = "Fruit",
  "Milk and dairy products" = "Dairy",
  "Water and water-based beverages" = "Beverages",
  "Fish and seafood" = "Fish and seafood",
  "Eggs and egg products" = "Eggs",
  "Starchy roots or tubers and products thereof, sugar plants" = "Vegetables",
  "Coffee, cocoa, tea and infusions" = "Beverages",
  "Alcoholic beverages" = "Beverages",
  "Products for non-standard diets, food imitates and food supplements" = "Other",
  "Major isolated ingredients, additives, flavours, baking and processing aids" = "Other",
  "Food products for young population" = "Other"
)

crosswalk_template <- exposure_roots %>%
  transmute(
    FoodEx2_Level1_Code,
    FoodEx2_Category,
    Final_Category = unname(
      foodex2_default_mapping[as.character(FoodEx2_Category)]
    ),
    Crosswalk_Notes = if_else(
      !is.na(Final_Category),
      "Pre-filled broad mapping; review if needed",
      "Manual decision required"
    )
  ) %>%
  distinct(FoodEx2_Level1_Code, .keep_all = TRUE)

# FoodEx2 combines legumes, nuts, oilseeds and spices in one L1 group.
# Resolve this only when heuristic evidence clearly identifies one side.
crosswalk_template$Final_Category[
  crosswalk_template$FoodEx2_Category ==
    "Legumes, nuts, oilseeds and spices"
] <- NA_character_

# These broad/specialized groups do not have a safe one-to-one mapping.
crosswalk_template$Final_Category[
  crosswalk_template$FoodEx2_Category %in% c(
    "Products for non-standard diets, food imitates and food supplements",
    "Major isolated ingredients, additives, flavours, baking and processing aids",
    "Food products for young population"
  )
] <- NA_character_

if (!file.exists(crosswalk_file)) {
  crosswalk <- crosswalk_template
} else {
  crosswalk_existing <- readr::read_csv(
    crosswalk_file,
    show_col_types = FALSE
  )

  if (!all(c("FoodEx2_Level1_Code", "Final_Category") %in%
           names(crosswalk_existing))) {
    stop("Existing crosswalk is missing required columns.")
  }

  if (!"Crosswalk_Notes" %in% names(crosswalk_existing)) {
    crosswalk_existing$Crosswalk_Notes <- NA_character_
  }

  # Preserve manual user choices; fill only blank cells with safe defaults.
  crosswalk <- crosswalk_template %>%
    select(
      FoodEx2_Level1_Code,
      FoodEx2_Category,
      Default_Category = Final_Category,
      Default_Notes = Crosswalk_Notes
    ) %>%
    left_join(
      crosswalk_existing %>%
        select(
          FoodEx2_Level1_Code,
          User_Category = Final_Category,
          User_Notes = Crosswalk_Notes
        ),
      by = "FoodEx2_Level1_Code"
    ) %>%
    mutate(
      Final_Category = coalesce(
        na_if(trimws(as.character(User_Category)), ""),
        Default_Category
      ),
      Crosswalk_Notes = coalesce(User_Notes, Default_Notes)
    ) %>%
    select(
      FoodEx2_Level1_Code,
      FoodEx2_Category,
      Final_Category,
      Crosswalk_Notes
    )
}

invalid_crosswalk_values <- crosswalk %>%
  filter(
    !is.na(Final_Category),
    Final_Category != "",
    !Final_Category %in% heuristic_taxonomy
  )

if (nrow(invalid_crosswalk_values) > 0) {
  stop(
    "Invalid Final_Category values in ", crosswalk_file,
    ". Allowed values are: ",
    paste(heuristic_taxonomy, collapse = ", ")
  )
}

crosswalk <- crosswalk %>%
  mutate(
    Final_Category = na_if(
      trimws(as.character(Final_Category)),
      ""
    )
  )

readr::write_csv(crosswalk, crosswalk_file)


# ----------------------------
# 11. BUILD FINAL FOOD-LEVEL CLASSIFICATION
# ----------------------------

food_classification <- heuristic_results %>%
  left_join(
    selected_l1 %>%
      select(
        food,
        FoodEx2_Level1_Code,
        FoodEx2_Category,
        Mean_Accuracy,
        Max_Accuracy,
        Candidate_Count,
        Selected_Query_Threshold,
        FoodEx2_Low_Threshold_Retry,
        FoodEx2_Review_Required
      ),
    by = "food"
  ) %>%
  left_join(
    crosswalk %>%
      select(
        FoodEx2_Level1_Code,
        FoodEx2_Final_Category = Final_Category
      ),
    by = "FoodEx2_Level1_Code"
  ) %>%
  mutate(

    # Resolve FoodEx2's combined legumes/nuts/spices group from heuristic
    # flags only when those flags identify one side unambiguously.
    FoodEx2_Final_Category = case_when(
      FoodEx2_Category == "Legumes, nuts, oilseeds and spices" &
        str_detect(coalesce(heuristic_categories, ""), "Herbs and spices") &
        !str_detect(coalesce(heuristic_categories, ""), "Legumes, nuts and seeds") ~
        "Herbs and spices",
      FoodEx2_Category == "Legumes, nuts, oilseeds and spices" &
        str_detect(coalesce(heuristic_categories, ""), "Legumes, nuts and seeds") &
        !str_detect(coalesce(heuristic_categories, ""), "Herbs and spices") ~
        "Legumes, nuts and seeds",
      TRUE ~ FoodEx2_Final_Category
    ),

    final_category = case_when(
      n_heuristic_categories == 1 ~ heuristic_category,
      n_heuristic_categories != 1 &
        !is.na(FoodEx2_Final_Category) ~ FoodEx2_Final_Category,
      n_heuristic_categories != 1 &
        is.na(FoodEx2_Final_Category) &
        !is.na(heuristic_fallback_category) ~ heuristic_fallback_category,
      TRUE ~ NA_character_
    ),

    classification_source = case_when(
      n_heuristic_categories == 1 ~ "Heuristic",
      n_heuristic_categories != 1 &
        !is.na(FoodEx2_Final_Category) ~ "FoodEx2",
      n_heuristic_categories != 1 &
        is.na(FoodEx2_Final_Category) &
        !is.na(heuristic_fallback_category) ~ "Heuristic fallback",
      TRUE ~ "Unclassified"
    ),

    crosswalk_required = (
      n_heuristic_categories != 1 &
        !is.na(FoodEx2_Category) &
        is.na(FoodEx2_Final_Category)
    ),

    review_required = (
      is.na(final_category) |
        crosswalk_required |
        coalesce(FoodEx2_Low_Threshold_Retry, FALSE) |
        classification_source == "Heuristic fallback"
    ),

    classification_reason = case_when(
      n_heuristic_categories == 1 ~
        "Exactly one heuristic category matched",
      coalesce(FoodEx2_Low_Threshold_Retry, FALSE) ~
        "FoodEx2 result obtained using lower threshold; review recommended",
      classification_source == "FoodEx2" &
        n_heuristic_categories > 1 ~
        "Multiple heuristic matches; FoodEx2 resolved via L1 crosswalk",
      classification_source == "FoodEx2" &
        n_heuristic_categories == 0 ~
        "No heuristic match; FoodEx2 assigned via L1 crosswalk",
      classification_source == "Heuristic fallback" ~
        "FoodEx2 had no usable mapped category; specific product-form heuristic used",
      crosswalk_required ~
        "FoodEx2 L1 category has no safe mapping to the final taxonomy",
      TRUE ~
        "No usable heuristic or FoodEx2 classification"
    )
  )

# Keep the original food data and append classification columns.
data_categorized <- data_clean %>%
  left_join(
    food_classification,
    by = "food"
  ) %>%
  mutate(
    Food_Category = factor(
      final_category,
      levels = heuristic_taxonomy
    )
  )

readr::write_csv(
  food_classification,
  file.path(output_dir, "hybrid_food_classification_unique_foods.csv")
)

readr::write_csv(
  data_categorized,
  file.path(output_dir, "food_per100g_hybrid_categories.csv")
)


# ----------------------------
# 12. EXPORT REVIEW TABLES AND SUMMARIES
# ----------------------------

# Foods with multiple heuristic matches.
readr::write_csv(
  food_classification %>%
    filter(n_heuristic_categories > 1),
  file.path(output_dir, "hybrid_multiple_heuristic_matches.csv")
)

# Foods with no heuristic matches.
readr::write_csv(
  food_classification %>%
    filter(n_heuristic_categories == 0),
  file.path(output_dir, "hybrid_no_heuristic_matches.csv")
)

# Foods for which FoodEx2 could not provide a usable L1 category.
readr::write_csv(
  food_classification %>%
    filter(
      n_heuristic_categories != 1,
      is.na(FoodEx2_Category)
    ),
  file.path(output_dir, "hybrid_foodex2_unmatched_or_failed.csv")
)

# Foods resolved by specific product-form fallback rather than FoodEx2.
readr::write_csv(
  food_classification %>%
    filter(classification_source == "Heuristic fallback"),
  file.path(output_dir, "hybrid_heuristic_fallback_assignments.csv")
)

# Foods whose FoodEx2 match depended on the lower threshold.
readr::write_csv(
  food_classification %>%
    filter(coalesce(FoodEx2_Low_Threshold_Retry, FALSE)),
  file.path(output_dir, "hybrid_foodex2_low_threshold_review.csv")
)

# FoodEx2 terms that still need a crosswalk decision.
readr::write_csv(
  food_classification %>%
    filter(crosswalk_required),
  file.path(output_dir, "hybrid_crosswalk_review_required.csv")
)

# Any foods that remain unclassified.
readr::write_csv(
  food_classification %>%
    filter(is.na(final_category)),
  file.path(output_dir, "hybrid_final_unclassified_foods.csv")
)

# Counts by final category and classification source.
category_counts <- data_categorized %>%
  filter(!is.na(final_category)) %>%
  count(
    final_category,
    classification_source,
    name = "N"
  ) %>%
  arrange(final_category, classification_source)

readr::write_csv(
  category_counts,
  file.path(output_dir, "hybrid_category_counts.csv")
)

# Classification method summary.
method_summary <- food_classification %>%
  count(
    classification_source,
    review_required,
    name = "Number_of_unique_foods"
  )

readr::write_csv(
  method_summary,
  file.path(output_dir, "hybrid_method_summary.csv")
)

# API status for all foods sent to FoodEx2.
api_status_summary <- api_cache %>%
  filter(food %in% foods_for_foodex2) %>%
  count(api_status, name = "N")

readr::write_csv(
  api_status_summary,
  file.path(output_dir, "hybrid_foodex2_api_status_summary.csv")
)


# ----------------------------
# 13. CONSOLE SUMMARY
# ----------------------------

cat("\n============================================\n")
cat("HYBRID FOOD CATEGORIZATION COMPLETE\n")
cat("============================================\n")

cat("\nUnique foods:", nrow(food_classification), "\n")

cat(
  "Heuristic single-match foods:",
  sum(food_classification$n_heuristic_categories == 1),
  "\n"
)

cat(
  "Foods with multiple heuristic matches:",
  sum(food_classification$n_heuristic_categories > 1),
  "\n"
)

cat(
  "Foods with no heuristic matches:",
  sum(food_classification$n_heuristic_categories == 0),
  "\n"
)

cat(
  "FoodEx2 fallback foods:",
  length(foods_for_foodex2),
  "\n"
)

cat(
  "FoodEx2 foods with an L1 result:",
  sum(!is.na(food_classification$FoodEx2_Category)),
  "\n"
)

cat(
  "Foods with a final unified category:",
  sum(!is.na(food_classification$final_category)),
  "\n"
)

cat(
  "Foods requiring review:",
  sum(food_classification$review_required),
  "\n"
)

cat("\nFinal category counts:\n")
print(category_counts)

cat("\nClassification method summary:\n")
print(method_summary)

cat("\nOutput directory:", output_dir, "\n")
cat("FoodEx2 cache:", cache_file, "\n")
cat("FoodEx2 crosswalk:", crosswalk_file, "\n")

cat(
  "\nIMPORTANT: If foodex2_l1_crosswalk.csv was just created, ",
  "complete its Final_Category column and rerun this script ",
  "to obtain unified final categories for FoodEx2 fallback foods.\n",
  sep = ""
)
