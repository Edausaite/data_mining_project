
# ============================================================
# FOODEX2 LEVEL 1 - HEURISTIC FOOD NAME CLASSIFICATION
# ============================================================
# 1. Reads the cleaned food dataset.
# 2. Reads the official FoodEx2 Appendix B hierarchy workbook.
# 3. Extracts all official Exposure Hierarchy Level 1 categories.
# 4. Classifies foods using ordered food-name matching rules.
# 5. Uses ONLY official FoodEx2 L1 codes and category names.
# 6. Leaves unmatched foods unclassified (NA).
# 7. Saves the classified dataset, review list and statistics.
#
# Run from the project root.
# ============================================================


# ============================================================
# 0. PACKAGES
# ============================================================

packages <- c(
  "readr",
  "dplyr",
  "stringr",
  "readxl",
  "tibble",
  "purrr"
)

missing_packages <- packages[
  !vapply(packages, requireNamespace, logical(1), quietly = TRUE)
]

if (length(missing_packages) > 0) {
  install.packages(missing_packages)
}

invisible(
  lapply(packages, library, character.only = TRUE)
)


# ============================================================
# 1. FILES AND SETTINGS
# ============================================================

input_file <- "data/food_per100g_clean.csv"

hierarchy_file <- "data/efs310069e-sup-0002_appendixb.xlsx"

output_dir <- "output/heuristic"

if (!dir.exists(output_dir)) {
  dir.create(output_dir, recursive = TRUE)
}

if (!file.exists(input_file)) {
  stop("Input file not found: ", input_file)
}

if (!file.exists(hierarchy_file)) {
  stop("FoodEx2 hierarchy workbook not found: ", hierarchy_file)
}


# ============================================================
# 2. READ INPUT DATA
# ============================================================

data <- readr::read_csv(
  input_file,
  show_col_types = FALSE
)

if (!"food" %in% names(data)) {
  stop("The input dataset must contain a 'food' column.")
}

data <- data %>%
  mutate(
    food = trimws(as.character(food))
  )


# ============================================================
# 3. READ OFFICIAL FOODEX2 LEVEL 1 CATEGORIES
# ============================================================

terms <- readxl::read_excel(
  hierarchy_file,
  sheet = "term",
  .name_repair = "unique"
)

required_columns <- c(
  "termCode",
  "termExtendedName",
  "expoParentCode",
  "expoHierarchyCode"
)

missing_columns <- setdiff(
  required_columns,
  names(terms)
)

if (length(missing_columns) > 0) {
  stop(
    "Missing columns in hierarchy workbook: ",
    paste(missing_columns, collapse = ", ")
  )
}

terms <- terms %>%
  mutate(
    termCode = as.character(termCode),
    expoParentCode = as.character(expoParentCode),
    expoHierarchyCode = as.character(expoHierarchyCode)
  )

# Official Exposure Hierarchy roots are the L1 categories.
l1_categories <- terms %>%
  filter(
    expoParentCode == "root"
  ) %>%
  transmute(
    FoodEx2_Level1_Code = termCode,
    FoodEx2_Category = termExtendedName,
    Level1_Hierarchy_Code = expoHierarchyCode
  ) %>%
  distinct()

if (nrow(l1_categories) == 0) {
  stop("No FoodEx2 Exposure Hierarchy L1 categories found.")
}

cat("\nOfficial FoodEx2 L1 categories:\n")
print(l1_categories)


# ============================================================
# 4. CATEGORY LOOKUP
# ============================================================

# Normalize category names only for matching.
# The original official category labels and codes are preserved.

normalize_text <- function(x) {
  
  x <- stringr::str_to_lower(as.character(x))
  
  x <- stringr::str_replace_all(
    x,
    "[^[:alnum:]]+",
    " "
  )
  
  x <- stringr::str_squish(x)
  
  x
}

l1_categories <- l1_categories %>%
  mutate(
    Category_Normalized = normalize_text(FoodEx2_Category)
  )

# Find the exact official L1 category corresponding to a rule.
get_l1 <- function(category_name) {
  
  category_normalized <- normalize_text(category_name)
  
  result <- l1_categories %>%
    filter(Category_Normalized == category_normalized)
  
  if (nrow(result) != 1) {
    stop(
      "Could not uniquely find this official FoodEx2 L1 category: ",
      category_name,
      "\nCheck the category name in Appendix B."
    )
  }
  
  result
}


# ============================================================
# 5. DEFINE HEURISTIC CLASSIFICATION RULES
# ============================================================

# Rules are evaluated from top to bottom.
# More specific rules should appear before general rules.
#
# All category names below correspond to the official L1 labels
# from the FoodEx2 Exposure Hierarchy.
#
# Patterns use regular expressions and word boundaries.

rules <- tibble::tribble(
  
  ~FoodEx2_Category, ~Pattern,
  
  # ----------------------------------------------------------
  # COMPOSITE DISHES
  # ----------------------------------------------------------
  
  "Composite dishes",
  "\\b(lasagna|lasagne|pizza|casserole|stew|risotto|paella|dumplings?|pierogi|sushi|sandwiches?|hamburgers?|cheeseburgers?|burritos?|enchiladas?|quesadillas?|tacos?|taco salad|meatloaf|macaroni and cheese|mac and cheese|succotash|pot pie|shepherd.?s pie|fried rice|stuffed peppers|stuffed cabbage|mixed vegetables with|chicken pot pie|beef stroganoff|chili con carne|arroz con abichuelas|arroz con frijoles|arroz con gandules|fruit salad|chicken salad|tuna salad|egg salad|potato salad|pasta salad|seafood salad|salad(?! dressing)|soup(?! base)|chowder)\\b",
  
  
  "Composite dishes",
  "\\b(ready meal|prepared meal|frozen meal|mixed dish|mixed meal|meal entree|entree|dinner entree)\\b",
  
  # ----------------------------------------------------------
  # FOOD FOR YOUNG POPULATION
  # ----------------------------------------------------------
  
  "Food products for young population",
  "\\b(infant formula|baby formula|follow up formula|follow-on formula|baby food|infant food|baby cereal|infant cereal|baby puree|baby puree|weaning food)\\b",
  
  # ----------------------------------------------------------
  # FISH AND SEAFOOD
  # ----------------------------------------------------------
  
  "Fish and seafood",
  "\\b(salmon|tuna|cod|haddock|hake|pollock|tilapia|trout|seatrout|catfish|bass|seabass|sea bass|halibut|flounder|sole|plaice|sardine|anchovy|mackerel|herring|swordfish|marlin|mahi mahi|snapper|grouper|walleye|pike|lingcod|orange roughy|cisco|scup|sablefish|cusk|yellowtail|perch|bluefish|monkfish|carp|eel|sturgeon|shark|whiting|barramundi|arctic char|rockfish|sunfish|crappie|pompano|tilefish|weakfish|menhaden|shad|croaker)\\b",
  
  "Fish and seafood",
  "\\b(shrimp|prawn|crab|lobster|crayfish|crawfish|oyster|mussel|clam|scallop|squid|octopus|cuttlefish|sea urchin|abalone|conch|whelk|cockle)\\b",
  
  "Fish and seafood",
  "\\b(fish roe|caviar|fish eggs|roe cooked|roe raw|fish fillet|fish sticks|fish fingers)\\b",
  
  # ----------------------------------------------------------
  # MEAT AND MEAT PRODUCTS
  # ----------------------------------------------------------
  
  "Meat and meat products",
  "\\b(beef|veal|pork|lamb|mutton|goat meat|venison|bison|buffalo meat|horse meat|rabbit|ostrich|kangaroo|boar|elk|moose|caribou|reindeer)\\b",
  
  "Meat and meat products",
  "\\b(chicken|turkey|duck|goose|quail|pheasant|partridge|guinea fowl|cornish hen|poultry)\\b",
  
  "Meat and meat products",
  "\\b(bacon|ham|sausage|salami|pepperoni|prosciutto|pastrami|bologna|mortadella|frankfurter|hot dog|luncheon meat|deli meat|pork loin|pork chop|beef steak|ground beef|minced beef|ground pork|minced pork|meatball|meat balls|liver|kidney|heart|tripe|sweetbread|tongue)\\b",
  
  # ----------------------------------------------------------
  # EGGS AND EGG PRODUCTS
  # ----------------------------------------------------------
  
  "Eggs and egg products",
  "\\b(egg|eggs|egg white|egg whites|egg yolk|egg yolks|whole egg|whole eggs|egg powder|dried egg|liquid egg|egg substitute)\\b",
  
  # ----------------------------------------------------------
  # MILK AND DAIRY PRODUCTS
  # ----------------------------------------------------------
  
  "Milk and dairy products",
  "\\b(milk|skim milk|whole milk|low fat milk|buttermilk|condensed milk|evaporated milk|powdered milk|milk powder|cream|sour cream|whipping cream|heavy cream|half and half|yogurt|yoghurt|greek yogurt|kefir|cheese|cheddar|mozzarella|parmesan|ricotta|cottage cheese|cream cheese|brie|feta|gouda|swiss cheese|whey|casein|ice cream|gelato|frozen yogurt)\\b",
  
  # ----------------------------------------------------------
  # GRAINS AND GRAIN-BASED PRODUCTS
  # ----------------------------------------------------------
  
  "Grains and grain-based products",
  "\\b(wheat|barley|oats|oatmeal|rye|triticale|spelt|millet|sorghum|quinoa|amaranth|buckwheat|teff|farro|bulgur|freekeh|cornmeal|polenta|semolina|bran|wheat germ|wheat flour|rye flour|barley flour|oat flour|rice flour)\\b",
  
  "Grains and grain-based products",
  "\\b(rice|brown rice|white rice|wild rice|basmati rice|jasmine rice|arborio rice|sticky rice|puffed rice|rice cakes|rice cereal)\\b",
  
  "Grains and grain-based products",
  "\\b(bread|toast|bagel|roll|bun|pita|naan|tortilla|flatbread|sourdough|croissant|baguette|muffin|biscuit|cracker|pretzel|popover|pancakes?|hotcakes?|waffles?|pancake mix|waffle mix|hotcake mix|arepa|arepas|bread crumbs|breadcrumbs|croutons|taco shell|tostada shell|cereal|granola|muesli|corn flakes|bran flakes|breakfast cereal|pasta|noodles|macaroni|spaghetti|penne|linguine|fettuccine|couscous)\\b",
  
  # ----------------------------------------------------------
  # STARCHY ROOTS OR TUBERS
  # ----------------------------------------------------------
  
  "Starchy roots or tubers and products thereof, sugar plants",
  "\\b(potato|potatoes|sweet potato|sweet potatoes|yam|yams|cassava|tapioca|manioc|taro|plantain|arrowroot|arrowhead|yucca|jicama|parsnip|turnip|rutabaga|beet sugar|sugar beet|sugar cane)\\b",
  
  # ----------------------------------------------------------
  # LEGUMES, NUTS, OILSEEDS AND SPICES
  # ----------------------------------------------------------
  
  "Legumes, nuts, oilseeds and spices",
  "\\b(bean|beans|black beans|kidney beans|pinto beans|navy beans|lima beans|cannellini beans|chickpeas|garbanzo beans|lentils|peas|split peas|soybeans|edamame|mung beans|fava beans|broad beans|legumes|tofu|tempeh|textured vegetable protein)\\b",
  
  "Legumes, nuts, oilseeds and spices",
  "\\b(peanut|peanuts|almond|almonds|walnut|walnuts|pecan|pecans|cashew|cashews|pistachio|pistachios|hazelnut|hazelnuts|macadamia|brazil nuts|pine nuts|chestnuts|hickory nuts|coconut|coconut meat)\\b",
  
  "Legumes, nuts, oilseeds and spices",
  "\\b(sunflower seeds|pumpkin seeds|sesame seeds|chia seeds|flax seeds|linseeds|hemp seeds|poppy seeds|mustard seeds|watermelon seeds)\\b",
  
  "Legumes, nuts, oilseeds and spices",
  "\\b(black pepper|white pepper|paprika|cinnamon|nutmeg|cloves|cardamom|cumin|coriander|turmeric|ginger|saffron|oregano|thyme|rosemary|basil|parsley|dill|chili powder|cayenne|curry powder|vanilla bean|ancho pepper)\\b",
  
  # ----------------------------------------------------------
  # FRUIT AND VEGETABLE JUICES AND NECTARS
  # ----------------------------------------------------------
  
  "Fruit and vegetable juices and nectars (including concentrates)",
  "\\b(juice|juices|nectar|nectars|juice drink|juice concentrate|fruit juice|vegetable juice|orange juice|apple juice|grape juice|tomato juice|carrot juice)\\b",
  
  # ----------------------------------------------------------
  # VEGETABLES AND VEGETABLE PRODUCTS
  # ----------------------------------------------------------
  
  "Vegetables and vegetable products",
  "\\b(tomato|tomatoes|cucumber|cucumbers|lettuce|spinach|kale|cabbage|broccoli|cauliflower|brussels sprouts|asparagus|celery|onion|onions|garlic|leek|shallot|carrot|carrots|radish|radishes|beetroot|beets|zucchini|courgette|eggplant|aubergine|bell pepper|capsicum|jalapeno|chili pepper|okra|artichoke|fennel|green beans|snap beans|snow peas|sugar snap peas|mushroom|mushrooms|pumpkin|squash|butternut squash|acorn squash|zucchini|bamboo shoots|watercress|arugula|rocket|chard|collard greens|mustard greens|endive|radicchio|turnip greens|alfalfa sprouts|bean sprouts|vegetable)\\b",
  
  # ----------------------------------------------------------
  # WATER AND WATER-BASED BEVERAGES
  # ----------------------------------------------------------
  
  "Water and water-based beverages",
  "\\b(water|mineral water|sparkling water|carbonated water|seltzer|tonic water|soda water|soft drink|soft drinks|soda|cola|energy drink|sports drink|lemonade|iced tea drink|flavored water|fruit drink|amp energy|pepsi|gatorade|powerade)\\b",
  
  # ----------------------------------------------------------
  # COFFEE, COCOA, TEA AND INFUSIONS
  # ----------------------------------------------------------
  
  "Coffee, cocoa, tea and infusions",
  "\\b(coffee|espresso|cappuccino|latte|americano|instant coffee|coffee beans|decaffeinated coffee|tea|black tea|green tea|white tea|oolong|herbal tea|chamomile|peppermint tea|matcha|cocoa|cacao|hot chocolate|chocolate drink|infusion)\\b",
  
  # ----------------------------------------------------------
  # ALCOHOLIC BEVERAGES
  # ----------------------------------------------------------
  
  "Alcoholic beverages",
  "\\b(beer|lager|ale|stout|porter|wine|red wine|white wine|rose wine|rosé|champagne|prosecco|cider alcoholic|mead|sake|vodka|whiskey|whisky|rum|gin|tequila|brandy|cognac|liqueur|cocktail|alcoholic beverage)\\b",
  
  # ----------------------------------------------------------
  # ANIMAL AND VEGETABLE FATS AND OILS
  # ----------------------------------------------------------
  
  "Animal and vegetable fats and oils and primary derivatives thereof",
  "\\b(babassu oil|olive oil|vegetable oil|canola oil|rapeseed oil|sunflower oil|corn oil|soybean oil|sesame oil|peanut oil|coconut oil|palm oil|avocado oil|flaxseed oil|fish oil|cod liver oil|butter oil|lard|tallow|shortening|margarine|ghee|animal fat|vegetable fat|cooking oil)\\b",
  
  # ----------------------------------------------------------
  # SUGAR, CONFECTIONERY AND SWEET DESSERTS
  # ----------------------------------------------------------
  
  "Sugar and similar, confectionery and water-based sweet desserts",
  "\\b(sugar|brown sugar|white sugar|powdered sugar|icing sugar|honey|molasses|maple syrup|corn syrup|agave syrup|candy|candies|chocolate|chocolate bar|fudge|caramel|toffee|marshmallow|marshmallows|gummy|gummies|jelly beans|lollipop|lollipops|chewing gum|jam|jelly|marmalade|pudding|custard|sorbet|gelatin dessert|jello|fruit snacks|sweet dessert|cake|cupcake|brownie|cookie|cookies|doughnut|donut|pie|tart|pastry|sweet roll|ladyfinger biscuit|arroz con leche)\\b",
  
  # ----------------------------------------------------------
  # FRUIT AND FRUIT PRODUCTS
  # ----------------------------------------------------------

  "Fruit and fruit products",
  "\\b(apple|apples|applesauce|apple sauce|pear|pears|banana|bananas|orange|oranges|mandarin|tangerine|lemon|lemons|lime|limes|grapefruit|pomelo|grapes|raisins|strawberry|strawberries|blueberry|blueberries|raspberry|raspberries|blackberry|blackberries|cranberry|cranberries|cherry|cherries|peach|peaches|nectarine|nectarines|plum|plums|apricot|apricots|mango|mangoes|mangos|papaya|pineapple|kiwi|kiwifruit|watermelon|cantaloupe|honeydew melon|melon|melons|fig|figs|date|dates|pomegranate|guava|lychee|passion fruit|dragon fruit|pitaya|persimmon|mangosteen|sapote|mamey|feijoa|kiwano|horned melon|starfruit|carambola|durian|jackfruit|rambutan|tamarind|quince|elderberry|gooseberry|boysenberry|boysenberries|mulberry|currant|currants|black currant|black currants|fruit cocktail|crab apple|crab apples)\\b",

  # ----------------------------------------------------------
  # SEASONING, SAUCES AND CONDIMENTS
  # ----------------------------------------------------------
  
  "Seasoning, sauces and condiments",
  "\\b(salt|table salt|sea salt|seasoning|bouillon|stock cube|broth|consomme|consommé|soup base|gravy|au jus|soy sauce|tamari|worcestershire sauce|hot sauce|tabasco|ketchup|mustard|mayonnaise|mayo|salad dressing|ranch dressing|vinaigrette|barbecue sauce|bbq sauce|pesto|salsa|relish|chutney|vinegar|balsamic vinegar|fish sauce|oyster sauce|teriyaki sauce|tomato paste|tomato sauce|curry sauce|pasta sauce|marinade|sauce|condiment)\\b",
  
  # ----------------------------------------------------------
  # PRODUCTS FOR NON-STANDARD DIETS AND SUPPLEMENTS
  # ----------------------------------------------------------
  
  "Products for non-standard diets, food imitates and food supplements",
  "\\b(protein powder|protein supplement|meal replacement|diet shake|nutrition shake|food supplement|dietary supplement|vitamin supplement|mineral supplement|electrolyte powder|protein bar|energy bar|gluten free substitute|meat substitute|plant based meat|vegan cheese substitute|low calorie sweetener|artificial sweetener|stevia|sucralose|aspartame)\\b",
  
  # ----------------------------------------------------------
  # MAJOR ISOLATED INGREDIENTS AND ADDITIVES
  # ----------------------------------------------------------
  
  "Major isolated ingredients, additives, flavours, baking and processing aids",
  "\\b(pectin|gelatin powder|agar|agar agar|baking powder|baking soda|sodium bicarbonate|yeast|active dry yeast|citric acid|ascorbic acid|lecithin|maltodextrin|corn starch|cornstarch|modified starch|glucose|fructose|dextrose|lactose|maltose|glucose syrup|flavouring|flavoring|food coloring|food colouring|food additive|emulsifier|preservative|thickener|stabilizer|stabiliser|vanillin|extract powder)\\b"
)


# ============================================================
# 6. VALIDATE RULE CATEGORIES AGAINST OFFICIAL L1
# ============================================================

rules <- rules %>%
  mutate(
    FoodEx2_Category = as.character(FoodEx2_Category),
    Pattern = as.character(Pattern)
  )

rule_categories <- unique(rules$FoodEx2_Category)

category_validation <- lapply(
  rule_categories,
  get_l1
) %>%
  bind_rows()

# Add official L1 codes to the rules.
rules <- rules %>%
  left_join(
    category_validation %>%
      select(
        FoodEx2_Category,
        FoodEx2_Level1_Code
      ),
    by = "FoodEx2_Category"
  )

if (any(is.na(rules$FoodEx2_Level1_Code))) {
  stop("Some heuristic rules could not be mapped to official L1 codes.")
}

cat(
  "\nNumber of heuristic rules:",
  nrow(rules),
  "\n"
)

cat(
  "Number of official L1 categories covered by rules:",
  n_distinct(rules$FoodEx2_Category),
  "\n"
)


# ============================================================
# 7. NORMALIZE FOOD NAMES
# ============================================================

data <- data %>%
  mutate(
    food_normalized = normalize_text(food)
  )


# ============================================================
# 8. EXPLICIT EXCEPTIONS
# ============================================================
# These names contain words that can trigger the wrong broad rule.
# Exceptions are checked before general keyword matching.

food_overrides <- tibble::tribble(
  ~Pattern, ~FoodEx2_Category,
  "\\bcrab apples?\\b", "Fruit and fruit products",
  "\\borange roughy\\b", "Fish and seafood",
  "\\bpumpkin seed sunfish\\b", "Fish and seafood",
  "\\begg[- ]?nog\\b", "Water and water-based beverages",
  "\\bweizenbier\\b", "Alcoholic beverages",
  "\\bfish oil\\b", "Animal and vegetable fats and oils and primary derivatives thereof",
  "\\b(banana cream pie|apple pie|baked apple pie|pumpkin pie|pecan pie|cherry pie|blueberry pie|peach pie)\\b", "Sugar and similar, confectionery and water-based sweet desserts",
  "\\b(apricot jam|strawberry jam|grape jelly|fruit preserves)\\b", "Sugar and similar, confectionery and water-based sweet desserts",
  "\\b(banana bread|apple croissant)\\b", "Grains and grain-based products",
  "\\bbacon tomato dressing\\b", "Seasoning, sauces and condiments"
) %>%
  mutate(
    FoodEx2_Level1_Code = purrr::map_chr(
      FoodEx2_Category,
      ~ get_l1(.x)$FoodEx2_Level1_Code
    )
  )


# ============================================================
# 9. CLASSIFICATION FUNCTION
# ============================================================

classify_food <- function(food_name) {
  
  if (
    is.na(food_name) ||
    food_name == ""
  ) {
    return(
      tibble(
        FoodEx2_Heuristic_L1_Code = NA_character_,
        FoodEx2_Heuristic_L1_Category = NA_character_,
        Heuristic_Rule = NA_character_,
        Heuristic_Pattern = NA_character_,
        Heuristic_Status = "Unmatched"
      )
    )
  }
  
  # Apply explicit exceptions before general rules.
  override_match <- which(
    stringr::str_detect(
      food_name,
      stringr::regex(food_overrides$Pattern)
    )
  )

  if (length(override_match) > 0) {
    selected_override <- food_overrides[override_match[1], ]

    return(
      tibble(
        FoodEx2_Heuristic_L1_Code =
          selected_override$FoodEx2_Level1_Code,
        FoodEx2_Heuristic_L1_Category =
          selected_override$FoodEx2_Category,
        Heuristic_Rule = "Explicit override",
        Heuristic_Pattern = selected_override$Pattern,
        Heuristic_Status = "Override"
      )
    )
  }

  # Evaluate general rules in their defined order.
  matches <- which(
    stringr::str_detect(
      food_name,
      stringr::regex(rules$Pattern)
    )
  )
  
  if (length(matches) == 0) {
    
    return(
      tibble(
        FoodEx2_Heuristic_L1_Code = NA_character_,
        FoodEx2_Heuristic_L1_Category = NA_character_,
        Heuristic_Rule = NA_character_,
        Heuristic_Pattern = NA_character_,
        Heuristic_Status = "Unmatched"
      )
    )
  }
  
  # First matching rule wins.
  selected_rule <- rules[matches[1], ]
  
  # Check whether different L1 categories were matched.
  matched_categories <- unique(
    rules$FoodEx2_Category[matches]
  )
  
  # Composite dish rules have priority over their ingredients.
  # Other multiple-category matches are flagged for inspection.
  status <- if (
    length(matched_categories) > 1 &&
    selected_rule$FoodEx2_Category != "Composite dishes"
  ) {
    "Multiple rules matched"
  } else {
    "Matched"
  }
  
  tibble(
    FoodEx2_Heuristic_L1_Code =
      selected_rule$FoodEx2_Level1_Code,
    
    FoodEx2_Heuristic_L1_Category =
      selected_rule$FoodEx2_Category,
    
    Heuristic_Rule =
      paste0("Rule_", matches[1]),
    
    Heuristic_Pattern =
      selected_rule$Pattern,
    
    Heuristic_Status = status
  )
}


# ============================================================
# 9. APPLY CLASSIFICATION
# ============================================================

cat("\nClassifying food names...\n")

unique_foods <- data %>%
  filter(
    !is.na(food),
    food != ""
  ) %>%
  distinct(
    food,
    food_normalized
  )

classification_results <- purrr::map2_dfr(
  unique_foods$food,
  unique_foods$food_normalized,
  function(original, normalized) {
    
    classify_food(normalized) %>%
      mutate(food = original, .before = 1)
    
  }
)

# Join classifications back to the original dataset.
data_classified <- data %>%
  left_join(
    classification_results,
    by = "food"
  ) %>%
  mutate(
    Heuristic_Review_Required =
      is.na(FoodEx2_Heuristic_L1_Category) |
      Heuristic_Status == "Multiple rules matched"
  )


# ============================================================
# 10. CHECK THAT ONLY OFFICIAL L1 CATEGORIES WERE ASSIGNED
# ============================================================

invalid_categories <- data_classified %>%
  filter(
    !is.na(FoodEx2_Heuristic_L1_Category),
    !FoodEx2_Heuristic_L1_Category %in%
      l1_categories$FoodEx2_Category
  )

if (nrow(invalid_categories) > 0) {
  stop("Invalid non-FoodEx2 category labels were assigned.")
}


# ============================================================
# 11. CREATE CATEGORY COUNTS
# ============================================================

category_counts <- data_classified %>%
  filter(
    !is.na(FoodEx2_Heuristic_L1_Category)
  ) %>%
  count(
    FoodEx2_Heuristic_L1_Code,
    FoodEx2_Heuristic_L1_Category,
    name = "N"
  ) %>%
  arrange(desc(N))

# Include official categories with zero assigned foods.
category_counts <- l1_categories %>%
  select(
    FoodEx2_Heuristic_L1_Code = FoodEx2_Level1_Code,
    FoodEx2_Heuristic_L1_Category = FoodEx2_Category
  ) %>%
  left_join(
    category_counts,
    by = c(
      "FoodEx2_Heuristic_L1_Code",
      "FoodEx2_Heuristic_L1_Category"
    )
  ) %>%
  mutate(
    N = dplyr::coalesce(N, 0L)
  ) %>%
  arrange(desc(N))


# ============================================================
# 12. CREATE REVIEW LIST
# ============================================================

manual_review <- data_classified %>%
  filter(
    Heuristic_Review_Required
  ) %>%
  distinct(
    food,
    FoodEx2_Heuristic_L1_Category,
    Heuristic_Status,
    Heuristic_Rule,
    Heuristic_Pattern
  ) %>%
  arrange(food)


# ============================================================
# 13. SAVE OUTPUTS
# ============================================================

readr::write_csv(
  data_classified,
  file.path(
    output_dir,
    "food_per100g_foodex2_heuristic.csv"
  )
)

readr::write_csv(
  category_counts,
  file.path(
    output_dir,
    "foodex2_heuristic_category_counts.csv"
  )
)

readr::write_csv(
  manual_review,
  file.path(
    output_dir,
    "foodex2_heuristic_manual_review.csv"
  )
)

readr::write_csv(
  l1_categories,
  file.path(
    output_dir,
    "foodex2_official_l1_categories.csv"
  )
)

readr::write_csv(
  rules,
  file.path(
    output_dir,
    "foodex2_heuristic_rules.csv"
  )
)

readr::write_csv(
  food_overrides,
  file.path(
    output_dir,
    "foodex2_heuristic_overrides.csv"
  )
)


# ============================================================
# 14. SUMMARY
# ============================================================

total_foods <- nrow(data_classified)

matched_foods <- sum(
  !is.na(data_classified$FoodEx2_Heuristic_L1_Category)
)

unmatched_foods <- sum(
  is.na(data_classified$FoodEx2_Heuristic_L1_Category)
)

multiple_matches <- sum(
  data_classified$Heuristic_Status == "Multiple rules matched",
  na.rm = TRUE
)

override_matches <- sum(
  data_classified$Heuristic_Status == "Override",
  na.rm = TRUE
)

cat("\n============================================\n")
cat("FOODEX2 HEURISTIC CLASSIFICATION SUMMARY\n")
cat("============================================\n")

cat("Total dataset rows:", total_foods, "\n")
cat("Matched rows:", matched_foods, "\n")
cat("Unmatched rows:", unmatched_foods, "\n")
cat("Multiple-rule matches:", multiple_matches, "\n")
cat("Explicit overrides:", override_matches, "\n")

cat(
  "Matched percentage:",
  round(100 * matched_foods / total_foods, 2),
  "%\n"
)

cat("\nCategory counts:\n")
print(category_counts)

cat("\nReview required:", nrow(manual_review), "\n")

cat("\nOutput directory:", output_dir, "\n")

cat("\nClassification completed.\n")
