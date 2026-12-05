# ============================================================
# FOOD CATEGORIZATION — HIGH-PRECISION HYBRID APPROACH
# Priority: manual corrections > unambiguous heuristics > FoodEx2 top BT
# ============================================================
# Required files (run from project root):
#   data/food_per100g_clean.csv
#   data/efs310069e-sup-0002_appendixb.xlsx
#   foodex2_semantic_correction_log.csv
#
# FoodEx2 is queried for every unique food. The final category is selected
# in this order:
#   1. Manual semantic correction
#   2. Exactly one unambiguous heuristic L1 category
#   3. The single mapped FoodEx2 Base Term with the highest individual acc
#
# IMPORTANT:
# - FoodEx2 acc is a relevance score, not a calibrated probability.
# - No averaging of FoodEx2 scores is performed.
# - Ambiguous heuristic matches fall through to FoodEx2.
# - FoodEx2 disagreements and low-score API fallbacks are sent to review.
# - The heuristic rules are embedded here; no rules CSV is needed.
#
# Outputs:
#   output/food_categorized.csv
#   output/review.csv
#   output/foodex2_api_cache.csv (internal cache only)
# ============================================================


# ----------------------------
# 0. PACKAGES
# ----------------------------

packages <- c("readr", "dplyr", "stringr", "purrr", "tibble", "httr", "jsonlite", "readxl")
missing_packages <- packages[
  !vapply(packages, requireNamespace, logical(1), quietly = TRUE)
]
if (length(missing_packages) > 0) {
  install.packages(missing_packages)
}
invisible(lapply(packages, library, character.only = TRUE))


# ----------------------------
# 1. PATHS AND API SETTINGS
# ----------------------------

input_file <- "data/food_per100g_clean.csv"
hierarchy_file <- "data/efs310069e-sup-0002_appendixb.xlsx"
correction_file <- "foodex2_semantic_correction_log.csv"

output_dir <- "output"
if (!dir.exists(output_dir)) dir.create(output_dir, recursive = TRUE)

api_url <- "https://efsa-innovation-01.efsa.europa.eu/foodexwebcomponentbackend/predict"
api_model <- "BT"
api_threshold <- 0.01
api_language <- "en"
smart_accuracy <- FALSE
request_delay <- 0.10
api_timeout_seconds <- 60

# Reuse the current output cache if present. Otherwise, reuse the previous
# project's compatible BT/smartFALSE/thld0.01 cache if it exists.
output_cache <- file.path(output_dir, "foodex2_api_cache.csv")
legacy_cache <- "foodex2_api_cache_BT_smartFALSE_thld0.01.csv"
if (file.exists(output_cache)) {
  api_cache_file <- output_cache
} else if (file.exists(legacy_cache)) {
  api_cache_file <- legacy_cache
} else {
  api_cache_file <- output_cache
}

required_files <- c(input_file, hierarchy_file, correction_file)
missing_files <- required_files[!file.exists(required_files)]
if (length(missing_files) > 0) {
  stop(
    "Required file(s) not found:\n",
    paste(missing_files, collapse = "\n"),
    "\nRun the script from your project root and check section 1."
  )
}


# ----------------------------
# 2. READ OFFICIAL FOODEX2 L1 HIERARCHY
# ----------------------------

terms <- readxl::read_excel(
  hierarchy_file,
  sheet = "term",
  .name_repair = "unique"
)

required_term_columns <- c(
  "termCode", "termExtendedName", "expoParentCode", "expoHierarchyCode"
)
missing_term_columns <- setdiff(required_term_columns, names(terms))
if (length(missing_term_columns) > 0) {
  stop(
    "Appendix B 'term' sheet is missing: ",
    paste(missing_term_columns, collapse = ", ")
  )
}

terms <- terms %>%
  mutate(
    termCode = as.character(termCode),
    termExtendedName = as.character(termExtendedName),
    expoParentCode = as.character(expoParentCode),
    expoHierarchyCode = as.character(expoHierarchyCode)
  )

official_l1 <- terms %>%
  filter(expoParentCode == "root") %>%
  transmute(
    FoodEx2_L1_Code = termCode,
    Food_Category = str_squish(termExtendedName),
    Level1_Hierarchy_Code = expoHierarchyCode
  ) %>%
  distinct()

if (nrow(official_l1) == 0) {
  stop("No official FoodEx2 L1 categories were found in Appendix B.")
}

# Map Base Terms to the first level of their exposure hierarchy.
term_to_l1 <- terms %>%
  filter(
    !is.na(termCode), termCode != "",
    !is.na(expoHierarchyCode), expoHierarchyCode != ""
  ) %>%
  mutate(Level1_Hierarchy_Code = str_extract(expoHierarchyCode, "^[^.]+")) %>%
  left_join(
    official_l1 %>%
      select(Level1_Hierarchy_Code, FoodEx2_L1_Code, Food_Category),
    by = "Level1_Hierarchy_Code"
  ) %>%
  filter(!is.na(FoodEx2_L1_Code)) %>%
  arrange(termCode, FoodEx2_L1_Code) %>%
  distinct(termCode, .keep_all = TRUE) %>%
  select(termCode, FoodEx2_L1_Code, Food_Category)

if (nrow(term_to_l1) == 0) {
  stop("Could not build the Base Term-to-L1 mapping from Appendix B.")
}

valid_l1_labels <- official_l1$Food_Category


# ----------------------------
# 3. READ FOOD DATA + CORRECTIONS
# ----------------------------

data <- readr::read_csv(input_file, show_col_types = FALSE)
if (!"food" %in% names(data)) {
  stop("The input dataset must contain a column named 'food'.")
}
data <- data %>%
  mutate(food = stringr::str_squish(as.character(food)))

food_names <- data %>%
  filter(!is.na(food), food != "") %>%
  distinct(food) %>%
  pull(food)

normalize_food <- function(x) {
  x %>%
    stringr::str_to_lower() %>%
    stringr::str_replace_all("[’']", "") %>%
    stringr::str_replace_all("[^a-z0-9]+", " ") %>%
    stringr::str_squish()
}

food_lookup <- tibble(food = food_names, food_key = normalize_food(food_names))

corrections <- readr::read_csv(correction_file, show_col_types = FALSE)
if (!all(c("food", "new_category") %in% names(corrections))) {
  stop("The correction log must contain columns 'food' and 'new_category'.")
}

corrections <- corrections %>%
  mutate(
    food_key = normalize_food(as.character(food)),
    new_category = str_squish(as.character(new_category)),
    new_category = na_if(new_category, "")
  ) %>%
  filter(!is.na(food_key), food_key != "", !is.na(new_category))

invalid_corrections <- corrections %>%
  filter(!(new_category %in% valid_l1_labels))
if (nrow(invalid_corrections) > 0) {
  stop(
    "Correction log contains category labels not found in official L1:\n",
    paste(unique(invalid_corrections$new_category), collapse = "\n")
  )
}

corrections <- corrections %>%
  group_by(food_key) %>%
  slice_tail(n = 1) %>%
  ungroup() %>%
  select(food_key, Manual_Category = new_category)


# ----------------------------
# 4. HEURISTIC RULES
# ----------------------------
# Rules deliberately use specific terms and word boundaries. A food is
# assigned by heuristics only if one category remains after exclusions.
# Multiple-category matches are not guessed: they fall through to FoodEx2.

heuristic_rules <- tibble::tribble(
  ~Food_Category, ~Pattern,

  "Food products for young population",
  "\\b(infant formula|baby formula|follow up formula|follow on formula|baby food|infant food|baby cereal|infant cereal|baby puree|weaning food)\\b",

  "Amphibians, reptiles, and terrestrial invertebrates",
  "\\b(turtle|alligator|crocodile|frog legs|frog|iguana|snake meat|snail|snails|escargot|cricket|crickets|mealworm|mealworms|locust|grasshopper|silkworm)\\b",

  "Products for non-standard diets, food imitates and food supplements",
  "\\b(protein powder|protein supplement|meal replacement|diet shake|nutrition shake|nutritional shake|food supplement|dietary supplement|vitamin supplement|mineral supplement|electrolyte powder|protein bar|energy bar|meat substitute|plant based meat|vegan cheese substitute|gluten free substitute|glucerna|ensure)\\b",

  "Fruit and vegetable juices and nectars (including concentrates)",
  "\\b(juice|juices|nectar|nectars|juice concentrate|fruit juice|vegetable juice|orange juice|apple juice|grape juice|tomato juice|carrot juice)\\b",

  "Water and water-based beverages",
  "\\b(water|mineral water|sparkling water|carbonated water|seltzer|tonic water|soda water|soft drink|soft drinks|soda|cola|energy drink|sports drink|lemonade|iced tea drink|flavoured water|flavored water|fruit punch|horchata|limeade|ginger ale|fruit drink)\\b",

  "Coffee, cocoa, tea and infusions",
  "\\b(coffee|espresso|cappuccino|latte|americano|instant coffee|coffee beans|decaffeinated coffee|tea|black tea|green tea|white tea|oolong|herbal tea|chamomile|peppermint tea|matcha|cocoa|cacao|hot chocolate|chocolate drink|infusion)\\b",

  "Alcoholic beverages",
  "\\b(beer|ale|lager|stout|porter|wine|red wine|white wine|rose wine|rosé|champagne|prosecco|mead|sake|hard cider|cider alcoholic|malt beverage|vodka|whiskey|whisky|rum|gin|tequila|brandy|cognac|liqueur|alcoholic beverage)\\b",

  "Seasoning, sauces and condiments",
  "\\b(salt|table salt|sea salt|seasoning|bouillon|stock cube|broth|consomme|consommé|soup base|gravy|au jus|soy sauce|tamari|worcestershire sauce|hot sauce|tabasco|ketchup|catsup|mustard|mayonnaise|mayo|salad dressing|ranch dressing|vinaigrette|barbecue sauce|bbq sauce|pesto|salsa|relish|chutney|vinegar|balsamic vinegar|fish sauce|oyster sauce|teriyaki sauce|tomato paste|tomato sauce|curry sauce|pasta sauce|marinade|caesar dressing|sofrito|adobo|sour pickles|sweet pickles|chowchow pickles|tahini|capers|condiment|sauce|sauces)\\b",

  "Animal and vegetable fats and oils and primary derivatives thereof",
  "\\b(babassu oil|olive oil|vegetable oil|canola oil|rapeseed oil|sunflower oil|corn oil|soybean oil|sesame oil|peanut oil|coconut oil|palm oil|avocado oil|flaxseed oil|grapeseed oil|cottonseed oil|safflower oil|poppyseed oil|sheanut oil|teaseed oil|tomatoseed oil|soy oil|fish oil|cod liver oil|butter oil|cocoa butter|butter|lard|tallow|shortening|margarine|ghee|animal fat|vegetable fat|cooking oil|oil|oils)\\b",

  "Sugar and similar, confectionery and water-based sweet desserts",
  "\\b(sugar|brown sugar|white sugar|powdered sugar|icing sugar|honey|syrup|molasses|maple syrup|corn syrup|agave syrup|candy|candies|chocolate|chocolate bar|fudge|caramel|toffee|marshmallow|marshmallows|gummy|gummies|jelly beans|lollipop|lollipops|chewing gum|jam|jelly|marmalade|pudding|custard|sorbet|gelatin dessert|jello|fruit snacks|sweet dessert|cake|cupcake|brownie|cookie|cookies|doughnut|donut|pie|tart|pastry|sweet roll|ladyfinger biscuit|ladyfingers|wafer|wafers|arroz con leche|butterscotch|caramels|eclair|cheesecake|fruitcake|gingerbread|halva|halavah|praline|gum drops|fondant|dulce de leche|frosting|shortcake|ice cream|gelato|licorice|toffee)\\b",

  "Major isolated ingredients, additives, flavours, baking and processing aids",
  "\\b(pectin|gelatin powder|agar|agar agar|baking powder|baking soda|sodium bicarbonate|yeast|active dry yeast|citric acid|ascorbic acid|lecithin|maltodextrin|corn starch|cornstarch|modified starch|glucose|fructose|dextrose|lactose|maltose|glucose syrup|flavouring|flavoring|food coloring|food colouring|food additive|emulsifier|preservative|thickener|stabilizer|stabiliser|vanillin|extract powder|starch)\\b",

  "Milk and dairy products",
  "\\b(milk|skim milk|whole milk|low fat milk|buttermilk|condensed milk|evaporated milk|powdered milk|milk powder|cream|sour cream|whipping cream|heavy cream|half and half|yogurt|yoghurt|greek yogurt|kefir|cheese|cheddar|mozzarella|parmesan|ricotta|cottage cheese|cream cheese|brie|feta|gouda|swiss cheese|whey|casein|curd|milkshake)\\b",

  "Eggs and egg products",
  "\\b(egg|eggs|egg white|egg whites|egg yolk|egg yolks|whole egg|whole eggs|egg powder|dried egg|liquid egg|egg substitute|omelet|omelette)\\b",

  "Meat and meat products",
  "\\b(beef|veal|pork|lamb|mutton|goat meat|venison|bison|buffalo meat|horse meat|rabbit|ostrich|kangaroo|boar|elk|moose|caribou|reindeer|chicken|turkey|duck|goose|quail|pheasant|partridge|guinea fowl|cornish hen|poultry|bacon|ham|sausage|salami|pepperoni|prosciutto|pastrami|bologna|mortadella|frankfurter|hot dog|luncheon meat|deli meat|pork loin|pork chop|beef steak|ground beef|minced beef|ground pork|minced pork|meatball|meat balls|liver|kidney|heart|tripe|sweetbread|tongue|boston butt|chuck blade|chuck eye|porterhouse|rib eye|mock tender|t bone|ground emu|emu fillet|squab|yachtwurst|scrapple|jerky|frankfurter|wurst|chorizo|kielbasa|corned beef|brisket)\\b",

  "Fish and seafood",
  "\\b(fish|salmon|tuna|cod|haddock|hake|pollock|tilapia|trout|seatrout|catfish|bass|seabass|sea bass|halibut|flounder|sole|plaice|sardine|anchovy|mackerel|herring|swordfish|marlin|mahi mahi|snapper|grouper|walleye|pike|lingcod|orange roughy|cisco|scup|sablefish|cusk|yellowtail|perch|bluefish|monkfish|carp|eel|sturgeon|shark|whiting|barramundi|arctic char|rockfish|sunfish|crappie|pompano|tilefish|weakfish|menhaden|shad|croaker|burbot|smelt|whitefish|wolffish|mullet|butterfish|dolphinfish|sheepshead|pout|ling|spot|drum|milkfish|sucker|jellyfish|shrimp|prawn|crab|lobster|crayfish|crawfish|oyster|mussel|clam|scallop|squid|octopus|cuttlefish|sea urchin|abalone|conch|whelk|cockle|caviar|roe|surimi|fish fillet|fish sticks|fish fingers)\\b",

  "Starchy roots or tubers and products thereof, sugar plants",
  "\\b(potato|potatoes|french fries|french fry|potato chips|potato wedges|sweet potato|sweet potatoes|yam|yams|cassava|tapioca|manioc|taro|plantain|arrowroot|arrowhead|yucca|yuca|jicama|water chestnut|salsify|burdock root|lotus root|sugar beet|beet sugar|sugar cane)\\b",

  "Legumes, nuts, oilseeds and spices",
  "\\b(bean|beans|black beans|kidney beans|pinto beans|navy beans|lima beans|cannellini beans|chickpea|chickpeas|garbanzo|lentil|lentils|pea|peas|split peas|soybean|soybeans|edamame|mung beans|fava beans|broad beans|legumes|tofu|tempeh|textured vegetable protein|cowpeas|black eyed cowpeas|catjang cowpeas|lupins|lupin|lupine|peanut|peanuts|almond|almonds|walnut|walnuts|pecan|pecans|cashew|cashews|pistachio|pistachios|hazelnut|hazelnuts|macadamia|brazil nuts|pine nuts|chestnuts|hickory nuts|coconut|coconut meat|mixed nuts|trail mix|sunflower butter|sunflower seeds|sunflower seed|pumpkin seeds|pumpkin seed|sesame seeds|sesame seed|chia seeds|chia seed|flaxseeds|flaxseed|flax seeds|linseeds|linseed|hemp seeds|hemp seed|poppy seeds|poppy seed|mustard seeds|mustard seed|watermelon seeds|fenugreek seeds|caraway seeds|safflower seed|breadfruit seeds|breadnut tree seeds|ginkgo nuts|pili nuts|butternuts|beechnuts|acorn|black pepper|white pepper|paprika|cinnamon|nutmeg|cloves|cardamom|cumin|coriander|turmeric|ginger|saffron|oregano|thyme|rosemary|basil|parsley|dill|chili powder|cayenne|curry powder|vanilla bean|ancho pepper|spice|spices)\\b",

  "Grains and grain-based products",
  "\\b(wheat|barley|oats|oatmeal|rye|triticale|spelt|millet|sorghum|quinoa|amaranth|buckwheat|teff|farro|bulgur|freekeh|corn|maize|popcorn|cornmeal|polenta|semolina|bran|wheat germ|wheat flour|rye flour|barley flour|oat flour|rice flour|rice|brown rice|white rice|wild rice|basmati rice|jasmine rice|arborio rice|sticky rice|puffed rice|rice cakes|rice cereal|bread|toast|bagel|roll|bun|pita|naan|tortilla|flatbread|sourdough|croissant|baguette|muffin|biscuit|cracker|pretzel|popover|bread crumbs|breadcrumbs|croutons|taco shell|tostada shell|cereal|granola|muesli|corn flakes|bran flakes|breakfast cereal|pasta|noodles|macaroni|spaghetti|penne|linguine|fettuccine|couscous|corn flour|corn grits|corn chips|corn cones|breadsticks|focaccia|frybread|matzo crackers|graham crackers|soft pretzels|hushpuppies|arepa|arepas|wonton wrappers|pancake mix|waffle mix|lasagna noodles|pizza crust|egg noodles)\\b",

  "Fruit and fruit products",
  "\\b(apple|apples|applesauce|apple sauce|pear|pears|banana|bananas|orange|oranges|mandarin|tangerine|lemon|lemons|lime|limes|grapefruit|pomelo|grapes|raisins|strawberry|strawberries|blueberry|blueberries|raspberry|raspberries|blackberry|blackberries|cranberry|cranberries|cherry|cherries|peach|peaches|nectarine|nectarines|plum|plums|apricot|apricots|mango|mangoes|mangos|papaya|pineapple|kiwi|kiwifruit|watermelon|cantaloupe|honeydew melon|melon|melons|fig|figs|date|dates|pomegranate|guava|lychee|passion fruit|dragon fruit|pitaya|persimmon|mangosteen|sapote|mamey|feijoa|kiwano|horned melon|starfruit|carambola|durian|jackfruit|rambutan|tamarind|quince|elderberry|gooseberry|boysenberry|mulberry|currant|black currant|fruit cocktail|crab apple|prunes|elderberries|gooseberries|chokecherries|loquats|sapodilla|soursop|pummelo|groundcherries|loganberries|ohelo berries|rose hips|rowan|naranjilla|fruit leather|dried fruit|avocado)\\b",

  "Vegetables and vegetable products",
  "\\b(tomato|tomatoes|cucumber|cucumbers|lettuce|spinach|kale|cabbage|broccoli|cauliflower|brussels sprouts|asparagus|celery|onion|onions|garlic|leek|shallot|carrot|carrots|radish|radishes|beetroot|beets|zucchini|courgette|eggplant|aubergine|bell pepper|capsicum|jalapeno|chili pepper|okra|artichoke|fennel|green beans|snap beans|snow peas|sugar snap peas|mushroom|mushrooms|pumpkin|squash|butternut squash|acorn squash|bamboo shoots|watercress|arugula|rocket|chard|collard greens|mustard greens|endive|radicchio|turnip greens|beet greens|dandelion greens|collard|borage|butterbur|cardoon|cattail|celeriac|celtuce|chayote|garden cress|fireweed leaves|drumstick leaves|drumstick pods|hearts of palm|nopales|purslane|romanesco|tomatillo|tomatillos|witloof chicory|seaweed|kelp|grape leaves|parsnip|turnip|rutabaga|vegetable|vegetables|sweet corn|corn on the cob|frozen vegetables|mixed vegetables)\\b"
)

# Composite dish detection is handled separately because a clear dish name
# should not be mistaken for one of its ingredients.
composite_pattern <- paste0(
  "\\b(",
  "sandwich|burger|hamburger|cheeseburger|pizza|lasagna|lasagne|ravioli|tortellini|",
  "dumpling|pierogi|casserole|stew|soup|chowder|burrito|chimichanga|enchilada|",
  "quesadilla|taco|tamale|tostada|nachos|pupusa|sushi|spring roll|egg roll|wonton|",
  "chow mein|stir fry|fried rice|succotash|meatloaf|beef stroganoff|shepherd.?s pie|",
  "pot pie|pancake|hotcake|waffle|crepe|stuffed peppers|stuffed cabbage|",
  "potato salad|chicken salad|tuna salad|egg salad|fruit salad|pasta salad|",
  "seafood salad|coleslaw|fish and chips|macaroni and cheese|mac and cheese|",
  "chili con carne|paella|risotto|fajitas|empanada|gnocchi|quiche|frittata|",
  "ready meal|frozen meal|mixed dish|meal entree|dinner entree|",
  "apple crisp|fruit crisp|potato gratin|spinach souffle|onion rings|",
  "corn dog|crab cake|general tso.?s chicken|kung pao chicken|",
  "sweet sour pork|chicken chow mein|chicken pot pie|beef empanada|",
  "pot roast dinner|pot roast|french toast|bread pudding|orange chicken|",
  "apple pie|cherry pie|pumpkin pie|pecan pie|meat pie|fish pie|",
  "hot dog with chili|arroz con (frijoles|gandules|abichuelas)",
  ")\\b"
)

composite_exclusion_pattern <- paste0(
  "\\b(sandwich steak|hamburger patty|burger patty|pancake mix|waffle mix|",
  "taco shell|tostada shell|pizza crust|lasagna noodles|sushi rice|",
  "egg roll wrapper|spring roll wrapper|soup base|soup mix)\\b"
)

ingredient_groups <- list(
  meat = "\\b(beef|pork|chicken|turkey|ham|bacon|sausage|lamb|steak|venison|bison)\\b",
  fish = "\\b(fish|salmon|tuna|cod|trout|tilapia|haddock|pollock|shrimp|crab|lobster)\\b",
  dairy = "\\b(cheese|milk|cream|yogurt|yoghurt|butter)\\b",
  vegetable = "\\b(potato|tomato|carrot|onion|spinach|broccoli|pepper|cabbage|pumpkin)\\b",
  grain = "\\b(rice|pasta|noodle|bread|wheat|oat|flour|roll|bun)\\b",
  legume = "\\b(bean|beans|lentil|chickpea|pea|soy|tofu)\\b",
  fruit = "\\b(apple|banana|berry|blueberry|strawberry|peach|pear|mango)\\b",
  egg = "\\b(egg|eggs)\\b"
)

heuristic_match_one <- function(food_key) {
  # Explicit exceptions for common substring/semantic collisions.
  is_composite_excluded <- str_detect(food_key, regex(composite_exclusion_pattern))

  # A named prepared dish is classified as Composite dishes. Do not classify
  # wrappers, crusts, mixes, or individual sandwich-steak/burger-patty cuts as dishes.
  if (!is_composite_excluded && str_detect(food_key, regex(composite_pattern))) {
    return(tibble(
      Heuristic_Category = "Composite dishes",
      Heuristic_Matches = "Composite dishes",
      Heuristic_Match_Count = 1L,
      Heuristic_Reason = "Explicit prepared-dish term"
    ))
  }

  # Detect clear ingredient combinations only when there is a dish-like head.
  has_connector <- str_detect(food_key, "\\b(with|and|topped with|filled with|stuffed with)\\b")
  dish_context <- str_detect(
    food_key,
    "\\b(baked|cooked|fried|roasted|stuffed|roll|wrap|bowl|salad|potato|rice|pasta|noodle|sandwich|casserole|pie|toast|bread)\\b"
  )
  component_groups <- names(ingredient_groups)[
    vapply(ingredient_groups, function(p) str_detect(food_key, regex(p)), logical(1))
  ]
  product_context <- str_detect(
    food_key,
    "\\b(juice|nectar|drink|beverage|oil|sauce|dressing|syrup|powder|flour|extract|concentrate|mix)\\b"
  )

  has_multi_component_dish <- str_detect(
    food_key,
    "\\b(roll|wrap|pancake|waffle|biscuit|croissant|tortilla|tostada|tamale|empanada)\\b"
  ) && length(component_groups) >= 2

  if (!is_composite_excluded && !product_context &&
      ((has_connector && dish_context && length(component_groups) >= 2) ||
       has_multi_component_dish)) {
    return(tibble(
      Heuristic_Category = "Composite dishes",
      Heuristic_Matches = "Composite dishes",
      Heuristic_Match_Count = 1L,
      Heuristic_Reason = "Dish-like description with multiple ingredient groups"
    ))
  }

  hits <- heuristic_rules$Food_Category[
    vapply(
      heuristic_rules$Pattern,
      function(p) str_detect(food_key, regex(p)),
      logical(1)
    )
  ]
  hits <- unique(hits)

  # Resolve known, systematic collisions using the complete product phrase.
  if (str_detect(food_key, "\\bginger ale\\b")) {
    hits <- setdiff(hits, c("Alcoholic beverages", "Legumes, nuts, oilseeds and spices"))
  }
  if (str_detect(food_key, "\\bsyrup\\b")) {
    hits <- setdiff(hits, c("Grains and grain-based products", "Fruit and fruit products"))
  }
  if (str_detect(food_key, "\\b(jam|jelly|marmalade|fruit preserve|preserves)\\b")) {
    hits <- setdiff(hits, "Fruit and fruit products")
  }
  if (str_detect(food_key, "\\b(pumpkin|sunflower|flax|chia|sesame|hemp|poppy|watermelon) seeds?\\b|\\bflaxseeds?\\b|\\blinseeds?\\b")) {
    hits <- setdiff(hits, "Vegetables and vegetable products")
  }
  if (str_detect(food_key, "\\b(flaxseed|flax seed|sunflower|corn|soybean|sesame|coconut|olive|peanut|fish|cod liver|vegetable) oil\\b|\\bvegetable fat\\b|\\bcorn syrup\\b|\\bcorn starch\\b|\\bcornstarch\\b")) {
    hits <- setdiff(hits, "Legumes, nuts, oilseeds and spices")
    hits <- setdiff(hits, "Fish and seafood")
    hits <- setdiff(hits, "Grains and grain-based products")
  }
  if (str_detect(food_key, "\\b(orange roughy)\\b")) {
    hits <- setdiff(hits, "Fruit and fruit products")
  }
  if (str_detect(food_key, "\\b(lemon chicken|lemon pepper chicken)\\b")) {
    hits <- setdiff(hits, "Fruit and fruit products")
  }
  if (str_detect(food_key, "\\b(orange|apple|grape|tomato|carrot|vegetable) juice\\b|\\bjuice\\b")) {
    hits <- setdiff(hits, c("Fruit and fruit products", "Vegetables and vegetable products"))
  }
  if (str_detect(food_key, "\\b(soft drink|soft drinks|soda|cola|lemonade|limeade|fruit drink|fruit punch|energy drink|sports drink|flavoured water|flavored water|ginger ale)\\b")) {
    hits <- setdiff(hits, c("Fruit and fruit products", "Fruit and vegetable juices and nectars (including concentrates)"))
  }
  if (str_detect(food_key, "\\b(tomato|pasta|soy|fish|oyster) sauce\\b|\\b(tomato paste|ketchup|catsup|soup base|broth|bouillon|stock cube)\\b")) {
    hits <- setdiff(hits, c("Vegetables and vegetable products", "Fish and seafood", "Legumes, nuts, oilseeds and spices", "Meat and meat products", "Grains and grain-based products"))
  }
  if (str_detect(food_key, "\\b(applesauce|apple sauce)\\b")) {
    hits <- setdiff(hits, "Seasoning, sauces and condiments")
  }
  if (str_detect(food_key, "\\b(vegetable oil|vegetable fat)\\b")) {
    hits <- setdiff(hits, "Vegetables and vegetable products")
  }
  if (str_detect(food_key, "\\b(fish sauce|oyster sauce|fish oil|cod liver oil)\\b")) {
    hits <- setdiff(hits, "Fish and seafood")
  }
  if (str_detect(food_key, "\\b(cocoa butter|butter|margarine|ghee|lard|tallow|shortening)\\b")) {
    hits <- setdiff(hits, "Milk and dairy products")
    hits <- setdiff(hits, "Coffee, cocoa, tea and infusions")
  }
  if (str_detect(food_key, "\\b(ice cream|gelato|sorbet)\\b")) {
    hits <- setdiff(hits, "Milk and dairy products")
  }
  if (str_detect(food_key, "\\b(chocolate milk|chocolate yogurt|chocolate yoghurt|chocolate milkshake)\\b")) {
    hits <- setdiff(hits, "Sugar and similar, confectionery and water-based sweet desserts")
  }
  if (str_detect(food_key, "\\b(rice pudding|fruitcake|ladyfinger biscuit|ladyfingers)\\b")) {
    hits <- setdiff(hits, c("Grains and grain-based products", "Fruit and fruit products"))
  }
  if (str_detect(food_key, "\\b(hot chocolate|chocolate drink)\\b")) {
    hits <- setdiff(hits, "Sugar and similar, confectionery and water-based sweet desserts")
  }
  if (str_detect(food_key, "\\b(almond|soy|oat|rice|coconut) milk\\b")) {
    hits <- setdiff(hits, c(
      "Milk and dairy products",
      "Legumes, nuts, oilseeds and spices",
      "Grains and grain-based products"
    ))
  }
  if (str_detect(food_key, "\\bcoconut water\\b")) {
    hits <- setdiff(hits, "Legumes, nuts, oilseeds and spices")
  }
  if (str_detect(food_key, "\\b(green beans|snap beans|snow peas|sugar snap peas)\\b")) {
    hits <- setdiff(hits, "Legumes, nuts, oilseeds and spices")
  }
  if (str_detect(food_key, "\\bacorn squash\\b")) {
    hits <- setdiff(hits, "Legumes, nuts, oilseeds and spices")
  }
  if (str_detect(food_key, "\\borange pekoe\\b")) {
    hits <- setdiff(hits, "Fruit and fruit products")
  }
  if (str_detect(food_key, "\\bmustard greens\\b")) {
    hits <- setdiff(hits, "Seasoning, sauces and condiments")
  }
  if (str_detect(food_key, "\\b(sweet corn|corn on the cob)\\b")) {
    hits <- setdiff(hits, "Grains and grain-based products")
  }
  if (str_detect(food_key, "\\b(corn starch|cornstarch|glucose syrup|maltodextrin|modified starch)\\b")) {
    hits <- setdiff(hits, "Grains and grain-based products")
  }
  if (str_detect(food_key, "\\b(mustard seed|mustard seeds)\\b")) {
    hits <- setdiff(hits, "Seasoning, sauces and condiments")
  }
  if (str_detect(food_key, "\\b(tahini|soy sauce|miso)\\b")) {
    hits <- setdiff(hits, "Legumes, nuts, oilseeds and spices")
  }
  if (str_detect(food_key, "\\b(peanut butter|almond butter|cashew butter|sunflower butter|pumpkin seed butter|chia seed butter)\\b")) {
    hits <- setdiff(hits, "Animal and vegetable fats and oils and primary derivatives thereof")
    hits <- setdiff(hits, "Milk and dairy products")
  }
  if (str_detect(food_key, "\\bapple butter\\b")) {
    hits <- setdiff(hits, "Animal and vegetable fats and oils and primary derivatives thereof")
  }
  if (str_detect(food_key, "\\b(meat substitute|plant based meat|vegan cheese substitute)\\b")) {
    hits <- setdiff(hits, c("Meat and meat products", "Milk and dairy products"))
  }
  if (str_detect(food_key, "\\b(egg noodles|egg roll wrapper|spring roll wrapper)\\b")) {
    hits <- setdiff(hits, "Eggs and egg products")
  }
  if (str_detect(food_key, "\\b(chicken broth|beef broth|vegetable broth|soup base)\\b")) {
    hits <- setdiff(hits, c("Meat and meat products", "Vegetables and vegetable products"))
  }

  hits <- unique(hits)
  tibble(
    Heuristic_Category = if (length(hits) == 1) hits[[1]] else NA_character_,
    Heuristic_Matches = if (length(hits) == 0) NA_character_ else paste(hits, collapse = " | "),
    Heuristic_Match_Count = as.integer(length(hits)),
    Heuristic_Reason = if (length(hits) == 1) "One unambiguous heuristic category" else if (length(hits) > 1) "Multiple heuristic categories; FoodEx2 fallback" else "No heuristic match; FoodEx2 fallback"
  )
}

heuristic_matches <- purrr::map_dfr(food_lookup$food_key, heuristic_match_one)
heuristic_results <- dplyr::bind_cols(food_lookup, heuristic_matches)

# Validate that every heuristic category is an official L1 label.
heuristic_labels <- unique(heuristic_rules$Food_Category)
invalid_heuristics <- setdiff(heuristic_labels, valid_l1_labels)
if (length(invalid_heuristics) > 0 || !("Composite dishes" %in% valid_l1_labels)) {
  stop(
    "Heuristic category labels do not match the official L1 hierarchy: ",
    paste(c(invalid_heuristics, setdiff("Composite dishes", valid_l1_labels)), collapse = "; ")
  )
}

heuristic_results <- heuristic_results %>%
  left_join(corrections, by = "food_key")


# ----------------------------
# 5. FOODEX2 API CACHE + REQUESTS
# ----------------------------

empty_cache <- tibble(
  food = character(),
  api_status = character(),
  response_json = character()
)

if (file.exists(api_cache_file)) {
  api_cache <- readr::read_csv(api_cache_file, show_col_types = FALSE) %>%
    select(any_of(c("food", "api_status", "response_json"))) %>%
    mutate(
      food = as.character(food),
      api_status = as.character(api_status),
      response_json = as.character(response_json)
    ) %>%
    filter(!is.na(food)) %>%
    group_by(food) %>%
    slice_tail(n = 1) %>%
    ungroup()
} else {
  api_cache <- empty_cache
}

has_usable_bt <- function(response_json) {
  if (is.na(response_json) || !nzchar(response_json)) return(FALSE)
  parsed <- tryCatch(
    jsonlite::fromJSON(response_json, simplifyVector = FALSE),
    error = function(e) NULL
  )
  if (is.null(parsed)) return(FALSE)
  candidates <- parsed$BT
  if (is.null(candidates)) candidates <- parsed$bt
  !is.null(candidates) && length(candidates) > 0
}

request_foodex2 <- function(food) {
  response <- tryCatch(
    httr::GET(
      url = api_url,
      query = list(
        desc = food,
        thld = api_threshold,
        lang = api_language,
        model = api_model,
        smartAcc = tolower(as.character(smart_accuracy))
      ),
      httr::user_agent("R FoodEx2 L1 food categorization"),
      httr::timeout(api_timeout_seconds)
    ),
    error = function(e) e
  )

  if (inherits(response, "error")) {
    return(tibble(
      food = food,
      api_status = paste0("request_error: ", conditionMessage(response)),
      response_json = NA_character_
    ))
  }

  response_text <- httr::content(response, as = "text", encoding = "UTF-8")
  if (httr::http_error(response)) {
    return(tibble(
      food = food,
      api_status = paste0("http_", httr::status_code(response)),
      response_json = response_text
    ))
  }

  parsed <- tryCatch(
    jsonlite::fromJSON(response_text, simplifyVector = FALSE),
    error = function(e) NULL
  )
  status <- if (is.null(parsed)) {
    "invalid_json"
  } else if (is.null(parsed$BT) && is.null(parsed$bt)) {
    "no_bt_candidates"
  } else if (length(if (is.null(parsed$BT)) parsed$bt else parsed$BT) == 0) {
    "no_bt_candidates"
  } else {
    "ok"
  }

  tibble(food = food, api_status = status, response_json = response_text)
}

valid_cached_foods <- api_cache %>%
  filter(api_status == "ok") %>%
  mutate(has_candidates = purrr::map_lgl(response_json, has_usable_bt)) %>%
  filter(has_candidates) %>%
  pull(food) %>%
  unique()

foods_to_query <- setdiff(food_names, valid_cached_foods)
cat("Rows in input:", nrow(data), "\n")
cat("Unique non-empty foods:", length(food_names), "\n")
cat("Valid cached FoodEx2 responses:", length(valid_cached_foods), "\n")
cat("New FoodEx2 requests:", length(foods_to_query), "\n")

if (length(foods_to_query) > 0) {
  for (i in seq_along(foods_to_query)) {
    current_food <- foods_to_query[[i]]
    cat(
      "\rFoodEx2 API ", i, "/", length(foods_to_query),
      " — ", substr(current_food, 1, 60), "                 ",
      sep = ""
    )

    one_result <- request_foodex2(current_food)
    api_cache <- bind_rows(
      api_cache %>% filter(food != current_food),
      one_result
    )
    # Save after each request so an interrupted run can resume.
    readr::write_csv(api_cache, api_cache_file)
    Sys.sleep(request_delay)
  }
  cat("\n")
}

readr::write_csv(api_cache, api_cache_file)


# ----------------------------
# 6. PARSE CANDIDATES + SELECT HIGHEST-ACC BASE TERM
# ----------------------------

empty_candidates <- tibble(
  food = character(),
  candidate_order = integer(),
  termCode = character(),
  FoodEx2_Term = character(),
  acc = double(),
  deprecated = integer()
)

extract_candidates <- function(food, response_json) {
  if (is.na(response_json) || !nzchar(response_json)) return(empty_candidates)
  parsed <- tryCatch(
    jsonlite::fromJSON(response_json, simplifyVector = FALSE),
    error = function(e) NULL
  )
  if (is.null(parsed)) return(empty_candidates)
  candidates <- parsed$BT
  if (is.null(candidates)) candidates <- parsed$bt
  if (is.null(candidates) || length(candidates) == 0) return(empty_candidates)

  purrr::map_dfr(seq_along(candidates), function(i) {
    candidate <- candidates[[i]]
    if (!is.list(candidate)) return(empty_candidates)
    tibble(
      food = food,
      candidate_order = as.integer(i),
      termCode = if (is.null(candidate$termCode)) NA_character_ else as.character(candidate$termCode),
      FoodEx2_Term = if (is.null(candidate$termExtendedName)) NA_character_ else as.character(candidate$termExtendedName),
      acc = if (is.null(candidate$acc)) NA_real_ else suppressWarnings(as.numeric(candidate$acc)),
      deprecated = if (is.null(candidate$deprecated)) NA_integer_ else suppressWarnings(as.integer(candidate$deprecated))
    )
  })
}

api_cache_current <- api_cache %>% filter(food %in% food_names)
api_candidates <- if (nrow(api_cache_current) > 0) {
  purrr::map_dfr(seq_len(nrow(api_cache_current)), function(i) {
    if (!identical(api_cache_current$api_status[[i]], "ok")) return(empty_candidates)
    extract_candidates(api_cache_current$food[[i]], api_cache_current$response_json[[i]])
  })
} else {
  empty_candidates
}

# Map candidates to official L1, discard deprecated candidates when active
# candidates exist, then select the single highest-acc mapped BT per food.
# This is an individual-candidate maximum, NOT an average across categories.
foodex2_top <- api_candidates %>%
  left_join(term_to_l1, by = "termCode") %>%
  filter(
    !is.na(FoodEx2_L1_Code),
    !is.na(Food_Category),
    !is.na(acc)
  ) %>%
  group_by(food) %>%
  mutate(has_active = any(is.na(deprecated) | deprecated == 0)) %>%
  filter(!has_active | is.na(deprecated) | deprecated == 0) %>%
  arrange(desc(acc), candidate_order, .by_group = TRUE) %>%
  slice(1) %>%
  ungroup() %>%
  transmute(
    food,
    FoodEx2_Category = Food_Category,
    FoodEx2_L1_Code,
    FoodEx2_Term,
    FoodEx2_Accuracy = acc
  )


# ----------------------------
# 7. FINAL CLASSIFICATION
# ----------------------------

food_classification <- heuristic_results %>%
  left_join(foodex2_top, by = "food") %>%
  mutate(
    Food_Category = case_when(
      !is.na(Manual_Category) ~ Manual_Category,
      Heuristic_Match_Count == 1L & !is.na(Heuristic_Category) ~ Heuristic_Category,
      !is.na(FoodEx2_Category) ~ FoodEx2_Category,
      TRUE ~ NA_character_
    ),
    Classification_Source = case_when(
      !is.na(Manual_Category) ~ "Manual correction",
      Heuristic_Match_Count == 1L & !is.na(Heuristic_Category) ~ "Heuristic",
      !is.na(FoodEx2_Category) ~ "FoodEx2 highest-acc BT",
      TRUE ~ "Unclassified"
    ),
    FoodEx2_Disagrees = (
      !is.na(FoodEx2_Category) &
        !is.na(Food_Category) &
        FoodEx2_Category != Food_Category
    ),
    Needs_Review = (
      is.na(Food_Category) |
        FoodEx2_Disagrees |
        Heuristic_Match_Count > 1L |
        (Classification_Source == "FoodEx2 highest-acc BT" &
           (is.na(FoodEx2_Accuracy) | FoodEx2_Accuracy < 0.50))
    ),
    FoodEx2_L1_Code = official_l1$FoodEx2_L1_Code[
      match(Food_Category, official_l1$Food_Category)
    ]
  )

# Check that all assigned categories and codes exist in the official L1 table.
invalid_final <- food_classification %>%
  filter(
    !is.na(Food_Category) &
      (is.na(FoodEx2_L1_Code) | !Food_Category %in% valid_l1_labels)
  )
if (nrow(invalid_final) > 0) {
  stop("At least one final category could not be mapped to an official L1 code.")
}


# ----------------------------
# 8. WRITE THE TWO USER-FACING CSV FILES
# ----------------------------

# Preserve the original input columns and add only the two requested columns.
food_categorized <- data %>%
  left_join(
    food_classification %>%
      select(food, Food_Category, FoodEx2_L1_Code),
    by = "food"
  )

readr::write_csv(
  food_categorized,
  file.path(output_dir, "food_categorized.csv")
)

review <- food_classification %>%
  filter(Needs_Review) %>%
  transmute(
    food,
    Heuristic_Category = case_when(
      !is.na(Manual_Category) ~ paste0("Manual: ", Manual_Category),
      Heuristic_Match_Count == 1L ~ Heuristic_Category,
      Heuristic_Match_Count > 1L ~ Heuristic_Matches,
      TRUE ~ NA_character_
    ),
    FoodEx2_Category,
    FoodEx2_Term,
    FoodEx2_Accuracy,
    Review_Reason = case_when(
      is.na(Food_Category) ~ "No usable manual, heuristic, or FoodEx2 classification",
      Heuristic_Match_Count > 1L ~ "Multiple heuristic categories; FoodEx2 fallback used",
      FoodEx2_Disagrees ~ "FoodEx2 highest-accuracy candidate disagrees with manual/heuristic",
      Classification_Source == "FoodEx2 highest-acc BT" &
        (is.na(FoodEx2_Accuracy) | FoodEx2_Accuracy < 0.50) ~ "Low FoodEx2 relevance score; inspect manually",
      TRUE ~ "Review"
    )
  ) %>%
  distinct(food, .keep_all = TRUE)

readr::write_csv(review, file.path(output_dir, "review.csv"))


# ----------------------------
# 9. SUMMARY
# ----------------------------

cat("\n========================================\n")
cat("FOOD CATEGORIZATION COMPLETE\n")
cat("========================================\n")
cat("Input rows: ", nrow(data), "\n", sep = "")
cat("Unique foods: ", length(food_names), "\n", sep = "")
cat("Manual corrections: ", sum(food_classification$Classification_Source == "Manual correction"), "\n", sep = "")
cat("Heuristic assignments: ", sum(food_classification$Classification_Source == "Heuristic"), "\n", sep = "")
cat("FoodEx2 highest-acc assignments: ", sum(food_classification$Classification_Source == "FoodEx2 highest-acc BT"), "\n", sep = "")
cat("Unclassified: ", sum(is.na(food_classification$Food_Category)), "\n", sep = "")
cat("FoodEx2 disagreements: ", sum(food_classification$FoodEx2_Disagrees, na.rm = TRUE), "\n", sep = "")
cat("Review rows: ", nrow(review), "\n", sep = "")

cat("\nCategory counts:\n")
print(food_classification %>% count(Food_Category, sort = TRUE, name = "N"))

cat("\nSaved:\n")
cat(" - ", file.path(output_dir, "food_categorized.csv"), "\n", sep = "")
cat(" - ", file.path(output_dir, "review.csv"), "\n", sep = "")
cat(" - API cache: ", api_cache_file, "\n", sep = "")
