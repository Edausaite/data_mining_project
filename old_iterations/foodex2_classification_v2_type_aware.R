# ============================================================
# FOODEX2 EXPOSURE HIERARCHY LEVEL 1 CLASSIFICATION
# TYPE-AWARE VERSION 2
# ============================================================
# Strategy:
# 1. Identify each food as Raw, Derived, Composite or Uncertain.
# 2. RAW: use unambiguous FoodEx2 L1 heuristics first; API resolves
#    ambiguous or unmatched descriptions.
# 3. DERIVED: query FoodEx2 first; use a clear heuristic only if
#    FoodEx2 returns no usable L1 category.
# 4. COMPOSITE: default to official "Composite dishes" L1.
#    Query the original and a normalized full-dish description.
#    Override the default only when BOTH queries independently
#    agree on the same non-composite L1, with strong scores and
#    a clear margin over their second-best category.
# 5. UNCERTAIN: FoodEx2 first; use an unambiguous heuristic only
#    as a fallback.
# 6. All final categories/codes come from Appendix B official L1.
#
# IMPORTANT:
# - No individual food-name semantic overrides are used.
# - Ingredient extraction supports the composite query; it does
#   not classify a composite dish by averaging ingredient groups.
# - API acc is a relevance score, NOT a calibrated probability.
# - Composite override thresholds are conservative operational
#   criteria and should be validated against manual review.
#
# Required files (run from project root):
#   data/food_per100g_clean.csv
#   data/efs310069e-sup-0002_appendixb.xlsx
#
# Outputs in output/:
#   foodex2_stage1_food_type_and_identity.csv
#   foodex2_stage2_api_candidates.csv
#   foodex2_stage2_query_scores.csv
#   foodex2_stage2_classification_audit.csv
#   foodex2_stage2_manual_review.csv
#   food_per100g_foodex2_type_aware_v2.csv
#   foodex2_type_aware_api_cache.csv
# ============================================================

# ----------------------------
# 0. PACKAGES
# ----------------------------
packages <- c(
  "readr", "dplyr", "stringr", "httr", "jsonlite",
  "readxl", "tibble", "purrr", "tidyr"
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
# 1. SETTINGS AND INPUTS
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
  stop("FoodEx2 hierarchy workbook not found: ", hierarchy_file)
}

api_url <- paste0(
  "https://efsa-innovation-01.efsa.europa.eu/",
  "foodexwebcomponentbackend/predict"
)
language <- "en"
api_model <- "BT"
smart_accuracy <- FALSE
request_delay <- 0.10
api_timeout_seconds <- 60
primary_threshold <- 40
fallback_threshold <- 20

# Conservative criteria for a composite-food API override.
# acc is a relevance score, not a probability.
composite_override_min_mean <- 0.95
composite_override_min_margin <- 0.10

cache_file <- file.path(output_dir, "foodex2_type_aware_api_cache.csv")

# ----------------------------
# 2. READ DATA AND OFFICIAL L1
# ----------------------------
data_clean <- readr::read_csv(input_file, show_col_types = FALSE)

if (!"food" %in% names(data_clean)) {
  stop("Input CSV must contain a column named 'food'.")
}

data_clean <- data_clean %>%
  mutate(
    food = stringr::str_squish(as.character(food)),
    .row_id_typeaware = dplyr::row_number()
  )

food_names <- data_clean %>%
  filter(!is.na(food), food != "") %>%
  distinct(food) %>%
  pull(food)

terms <- readxl::read_excel(
  hierarchy_file,
  sheet = "term",
  .name_repair = "unique"
)

required_term_columns <- c(
  "termCode", "termExtendedName",
  "expoParentCode", "expoHierarchyCode"
)
missing_term_columns <- setdiff(required_term_columns, names(terms))
if (length(missing_term_columns) > 0) {
  stop(
    "Appendix B is missing columns: ",
    paste(missing_term_columns, collapse = ", ")
  )
}

terms <- terms %>%
  mutate(
    termCode = as.character(termCode),
    expoParentCode = as.character(expoParentCode),
    expoHierarchyCode = as.character(expoHierarchyCode)
  )

l1_categories <- terms %>%
  filter(expoParentCode == "root") %>%
  transmute(
    FoodEx2_Level1_Code = termCode,
    FoodEx2_Category = as.character(termExtendedName),
    Level1_Hierarchy_Code = expoHierarchyCode
  ) %>%
  distinct()

if (nrow(l1_categories) == 0) {
  stop("No official Exposure Hierarchy L1 roots found in Appendix B.")
}

normalize_text <- function(x) {
  x <- stringr::str_to_lower(as.character(x))
  x <- stringr::str_replace_all(x, "[^[:alnum:]]+", " ")
  stringr::str_squish(x)
}

l1_categories <- l1_categories %>%
  mutate(Category_Normalized = normalize_text(FoodEx2_Category))

get_l1 <- function(category_name) {
  key <- normalize_text(category_name)
  z <- l1_categories %>% filter(Category_Normalized == key)
  if (nrow(z) != 1) {
    stop("Could not uniquely map official L1 label: ", category_name)
  }
  z
}

composite_l1 <- get_l1("Composite dishes")

# ----------------------------
# 3. GENERAL FOODEX2 L1 HEURISTIC RULES
# ----------------------------
# These are general category rules retained from the previous
# implementation. Individual food-name exception overrides are
# intentionally excluded.

rules <- tibble::tribble(
  
  ~FoodEx2_Category, ~Pattern,
  
  # ----------------------------------------------------------
  # COMPOSITE DISHES
  # ----------------------------------------------------------
  
  "Composite dishes",
  "\\b(lasagna|lasagne|pizza|casserole|stew|risotto|paella|dumplings?|pierogi|sushi|sandwiches?|hamburgers?|cheeseburgers?|burritos?|enchiladas?|quesadillas?|tacos?|taco salad|meatloaf|macaroni and cheese|mac and cheese|succotash|pot pie|shepherd.?s pie|fried rice|stuffed peppers|stuffed cabbage|mixed vegetables with|chicken pot pie|beef stroganoff|chili con carne|arroz con abichuelas|arroz con frijoles|arroz con gandules|fruit salad|chicken salad|tuna salad|egg salad|potato salad|pasta salad|seafood salad|salad(?! dressing)|soup(?! base)|chowder|egg rolls?|tamales?|pupusas?|hummus|tostadas?|hotdogs? with chili|steak sandwich|filet o fish|premium fish sandwich|big mac|big n tasty|whoppers?|quarter pounder)\\b",
  
  
  "Composite dishes",
  "\\b(ready meal|prepared meal|frozen meal|mixed dish|mixed meal|meal entree|entree|dinner entree)\\b",
  
  # ----------------------------------------------------------
  # FOOD FOR YOUNG POPULATION
  # ----------------------------------------------------------
  
  "Food products for young population",
  "\\b(infant formula|baby formula|follow up formula|follow-on formula|baby food|infant food|baby cereal|infant cereal|baby puree|baby puree|weaning food)\\b",
  
  # ----------------------------------------------------------
  # AMPHIBIANS, REPTILES AND TERRESTRIAL INVERTEBRATES
  # ----------------------------------------------------------

  "Amphibians, reptiles, and terrestrial invertebrates",
  "\\b(turtle|alligator|crocodile|frog legs|frog|iguana|snake meat)\\b",

  # ----------------------------------------------------------
  # FISH AND SEAFOOD
  # ----------------------------------------------------------
  
  "Fish and seafood",
  "\\b(salmon|tuna|cod|haddock|hake|pollock|tilapia|trout|seatrout|catfish|bass|seabass|sea bass|halibut|flounder|sole|plaice|sardine|anchovy|mackerel|herring|swordfish|marlin|mahi mahi|snapper|grouper|walleye|pike|lingcod|orange roughy|cisco|scup|sablefish|cusk|yellowtail|perch|bluefish|monkfish|carp|eel|sturgeon|shark|whiting|barramundi|arctic char|rockfish|sunfish|crappie|pompano|tilefish|weakfish|menhaden|shad|croaker|burbot|smelt|whitefish|wolffish|mullet|butterfish|dolphinfish|sheepshead|pout|ling|spot|drum|milkfish|sucker|jellyfish)\\b",
  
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
  "\\b(bacon|ham|sausage|salami|pepperoni|prosciutto|pastrami|bologna|mortadella|frankfurter|hot dog|luncheon meat|deli meat|pork loin|pork chop|beef steak|ground beef|minced beef|ground pork|minced pork|meatball|meat balls|liver|kidney|heart|tripe|sweetbread|tongue|boston butt|chuck blade|chuck eye|porterhouse|rib eye|mock tender|t bone|ground emu|emu fillet|squab|yachtwurst|scrapple)\\b",
  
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
  "\\b(bread|toast|bagel|roll|bun|pita|naan|tortilla|flatbread|sourdough|croissant|baguette|muffin|biscuit|cracker|pretzel|popover|pancakes?|hotcakes?|waffles?|pancake mix|waffle mix|hotcake mix|arepa|arepas|bread crumbs|breadcrumbs|croutons|taco shell|tostada shell|cereal|granola|muesli|corn flakes|bran flakes|breakfast cereal|pasta|noodles|macaroni|spaghetti|penne|linguine|fettuccine|couscous|corn flour|corn grits|corn chips|corn cones|breadsticks|focaccia|frybread|matzo crackers|graham crackers|soft pretzels|hushpuppies|wonton wrappers)\\b",
  
  # ----------------------------------------------------------
  # STARCHY ROOTS OR TUBERS
  # ----------------------------------------------------------
  
  "Starchy roots or tubers and products thereof, sugar plants",
  "\\b(potato|potatoes|sweet potato|sweet potatoes|yam|yams|cassava|tapioca|manioc|taro|plantain|arrowroot|arrowhead|yucca|jicama|parsnip|turnip|rutabaga|burdock root|jerusalem artichoke|lotus root|salsify|yautia|prairie turnip|beet sugar|sugar beet|sugar cane)\\b",
  
  # ----------------------------------------------------------
  # LEGUMES, NUTS, OILSEEDS AND SPICES
  # ----------------------------------------------------------
  
  "Legumes, nuts, oilseeds and spices",
  "\\b(bean|beans|black beans|kidney beans|pinto beans|navy beans|lima beans|cannellini beans|chickpeas|garbanzo beans|lentils|peas|split peas|soybeans|edamame|mung beans|fava beans|broad beans|legumes|tofu|tempeh|textured vegetable protein|cowpeas|black eyed cowpeas|catjang cowpeas|lupins|mothbeans|lotus seeds|chickpea flour|sesame flour|soy flour|carob flour|safflower seed meal|flaxseeds|fenugreek seeds|caraway seeds|tahini|sesame butter|soy meal|soy protein|soy vermicelli|mixed nuts|trail mix|breadfruit seeds|breadnut tree seeds|ginkgo nuts|pili nuts|butternuts|beechnuts|acorn)\\b",
  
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
  "\\b(tomato|tomatoes|cucumber|cucumbers|lettuce|spinach|kale|cabbage|broccoli|cauliflower|brussels sprouts|asparagus|celery|onion|onions|garlic|leek|shallot|carrot|carrots|radish|radishes|beetroot|beets|zucchini|courgette|eggplant|aubergine|bell pepper|capsicum|jalapeno|chili pepper|okra|artichoke|fennel|green beans|snap beans|snow peas|sugar snap peas|mushroom|mushrooms|pumpkin|squash|butternut squash|acorn squash|zucchini|bamboo shoots|watercress|arugula|rocket|chard|collard greens|mustard greens|endive|radicchio|turnip greens|beet greens|dandelion greens|collard|borage|butterbur|cardoon|cattail|celeriac|celtuce|chayote|garden cress|fireweed leaves|drumstick leaves|drumstick pods|hearts of palm|nopales|purslane|romanesco|tomatillo|tomatillos|witloof chicory|vegetable)\\b",
  
  # ----------------------------------------------------------
  # WATER AND WATER-BASED BEVERAGES
  # ----------------------------------------------------------
  
  "Water and water-based beverages",
  "\\b(water|mineral water|sparkling water|carbonated water|seltzer|tonic water|soda water|soft drink|soft drinks|soda|cola|energy drink|sports drink|lemonade|iced tea drink|flavored water|fruit drink|fruit punch|horchata|limeade|amp energy|pepsi|gatorade|powerade)\\b",
  
  # ----------------------------------------------------------
  # COFFEE, COCOA, TEA AND INFUSIONS
  # ----------------------------------------------------------
  
  "Coffee, cocoa, tea and infusions",
  "\\b(coffee|espresso|cappuccino|latte|americano|instant coffee|coffee beans|decaffeinated coffee|tea|black tea|green tea|white tea|oolong|herbal tea|chamomile|peppermint tea|matcha|cocoa|cacao|hot chocolate|chocolate drink|infusion)\\b",
  
  # ----------------------------------------------------------
  # ALCOHOLIC BEVERAGES
  # ----------------------------------------------------------
  
  "Alcoholic beverages",
  "\\b(beer|lager|ale|stout|porter|wine|red wine|white wine|rose wine|rosé|champagne|prosecco|cider alcoholic|mead|sake|daiquiri|malt beverage|vodka|whiskey|whisky|rum|gin|tequila|brandy|cognac|liqueur|cocktail|alcoholic beverage)\\b",
  
  # ----------------------------------------------------------
  # ANIMAL AND VEGETABLE FATS AND OILS
  # ----------------------------------------------------------
  
  "Animal and vegetable fats and oils and primary derivatives thereof",
  "\\b(babassu oil|olive oil|vegetable oil|canola oil|rapeseed oil|sunflower oil|corn oil|soybean oil|sesame oil|peanut oil|coconut oil|palm oil|avocado oil|flaxseed oil|grapeseed oil|cottonseed oil|safflower oil|poppyseed oil|sheanut oil|teaseed oil|tomatoseed oil|soy oil|fish oil|cod liver oil|butter oil|cocoa butter|lard|tallow|shortening|margarine|ghee|animal fat|vegetable fat|cooking oil)\\b",
  
  # ----------------------------------------------------------
  # SUGAR, CONFECTIONERY AND SWEET DESSERTS
  # ----------------------------------------------------------
  
  "Sugar and similar, confectionery and water-based sweet desserts",
  "\\b(sugar|brown sugar|white sugar|powdered sugar|icing sugar|honey|molasses|maple syrup|corn syrup|agave syrup|candy|candies|chocolate|chocolate bar|fudge|caramel|toffee|marshmallow|marshmallows|gummy|gummies|jelly beans|lollipop|lollipops|chewing gum|jam|jelly|marmalade|pudding|custard|sorbet|gelatin dessert|jello|fruit snacks|sweet dessert|cake|cupcake|brownie|cookie|cookies|doughnut|donut|pie|tart|pastry|sweet roll|ladyfinger biscuit|arroz con leche|butterscotch|caramels|eclair|cheesecake|fruitcake|fruit coffeecake|gingerbread|halavah|praline|gum drops|fruit leather|fondant|dulce de leche|vanilla frosting|white frosting|after eight mints|skittles|shortcake)\\b",
  
  # ----------------------------------------------------------
  # FRUIT AND FRUIT PRODUCTS
  # ----------------------------------------------------------

  "Fruit and fruit products",
  "\\b(apple|apples|applesauce|apple sauce|pear|pears|banana|bananas|orange|oranges|mandarin|tangerine|lemon|lemons|lime|limes|grapefruit|pomelo|grapes|raisins|strawberry|strawberries|blueberry|blueberries|raspberry|raspberries|blackberry|blackberries|cranberry|cranberries|cherry|cherries|peach|peaches|nectarine|nectarines|plum|plums|apricot|apricots|mango|mangoes|mangos|papaya|pineapple|kiwi|kiwifruit|watermelon|cantaloupe|honeydew melon|melon|melons|fig|figs|date|dates|pomegranate|guava|lychee|passion fruit|dragon fruit|pitaya|persimmon|mangosteen|sapote|mamey|feijoa|kiwano|horned melon|starfruit|carambola|durian|jackfruit|rambutan|tamarind|quince|elderberry|gooseberry|boysenberry|boysenberries|mulberry|currant|currants|black currant|black currants|fruit cocktail|crab apple|crab apples|pineapples|prunes|elderberries|gooseberries|chokecherries|loquats|sapodilla|soursop|pummelo|groundcherries|loganberries|ohelo berries|rose hips|rowan|naranjilla|abiyuch|jeijoa)\\b",

  # ----------------------------------------------------------
  # SEASONING, SAUCES AND CONDIMENTS
  # ----------------------------------------------------------
  
  "Seasoning, sauces and condiments",
  "\\b(salt|table salt|sea salt|seasoning|bouillon|stock cube|broth|consomme|consommé|soup base|gravy|au jus|soy sauce|tamari|worcestershire sauce|hot sauce|tabasco|ketchup|mustard|mayonnaise|mayo|salad dressing|ranch dressing|vinaigrette|barbecue sauce|bbq sauce|pesto|salsa|relish|chutney|vinegar|balsamic vinegar|fish sauce|oyster sauce|teriyaki sauce|tomato paste|tomato sauce|curry sauce|pasta sauce|marinade|caesar dressing|coleslaw dressing|french dressing|green goddess dressing|sofrito|adobo|catsup|sour pickles|sweet pickles|chowchow pickles|poppyseed dressing|peppercorn dressing|spray dressing|sauce|condiment)\\b",
  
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


# Attach official L1 codes to the general rules.
rules <- rules %>%
  mutate(
    FoodEx2_Category = as.character(FoodEx2_Category),
    Pattern = as.character(Pattern)
  )

rule_category_lookup <- purrr::map_dfr(
  unique(rules$FoodEx2_Category),
  get_l1
) %>%
  select(FoodEx2_Category, FoodEx2_Level1_Code) %>%
  distinct()

rules <- rules %>%
  left_join(rule_category_lookup, by = "FoodEx2_Category")

if (any(is.na(rules$FoodEx2_Level1_Code))) {
  stop("At least one heuristic rule does not map to official L1.")
}

# ----------------------------
# 4. STAGE 1: FOOD TYPE + IDENTITY
# ----------------------------

# Explicit composite dish/product indicators.
composite_dish_pattern <- paste0(
  "\\b(",
  "pizza|lasagn?a|casserole|stew|risotto|paella|",
  "dumplings?|pierogi|sushi|sandwich(?:es)?|hamburgers?|",
  "cheeseburgers?|burritos?|enchiladas?|quesadillas?|tacos?|",
  "taco salad|meatloaf|macaroni and cheese|mac and cheese|",
  "succotash|pot pie|shepherd.?s pie|fried rice|stuffed peppers|",
  "stuffed cabbage|fruit salad|chicken salad|tuna salad|egg salad|",
  "potato salad|pasta salad|seafood salad|chowder|soup|",
  "egg rolls?|tamales?|pupusas?|tostadas?|chimichanga|",
  "enchirito|fajitas?|nachos|quesadilla|",
  "ravioli|tortellini|gnocchi|parmigiana|",
  "mcmuffin|breakfast sandwich|hotcakes?|burgers?|chow mein|",
  "pancakes?|waffles?|french toast|bread pudding|",
  "egg breakfast sandwich|pot roast dinner|",
  "prepared meal|ready meal|frozen meal|mixed dish|",
  "meal entree|dinner entree|",
  "potato gratin|spinach souffle|onion rings|hushpuppies|",
  "apple crisp|fruit crisp|pies?|cakes?|puddings?|desserts?|",
  "mousse|fudge|corn dog|fish and chips|chicken chow mein|",
  "chili con carne|general tso.?s chicken|sweet sour (?:pork|chicken)|",
  "kung pao chicken|beef empanada|crab cake|",
  "fruit burrito|hotdog with chili|",
  "arroz con [a-z ]+|",
  "pasta with|rice with|beans with|pulled pork",
  ")\\b"
)

# Ingredient/component vocabulary. Used only to extract information
# and detect multi-component descriptions; not to assign L1 directly.
component_patterns <- tibble::tribble(
  ~Component, ~Pattern,
  "beef", "\\bbeef\\b",
  "pork", "\\bpork\\b",
  "ham", "\\bham\\b",
  "bacon", "\\bbacon\\b",
  "sausage", "\\bsausage\\b",
  "chicken", "\\bchicken\\b",
  "turkey", "\\bturkey\\b",
  "fish", "\\b(fish|salmon|tuna|cod|trout|tilapia|haddock|pollock|sardine|mackerel|herring)\\b",
  "seafood", "\\b(shrimp|prawn|crab|lobster|clam|mussel|oyster|scallop|squid|octopus)\\b",
  "egg", "\\beggs?\\b",
  "cheese", "\\bcheese\\b",
  "milk/cream", "\\b(milk|cream|sour cream)\\b",
  "potato", "\\bpotatoes?\\b",
  "tomato", "\\btomatoes?\\b",
  "onion", "\\bonions?\\b",
  "pepper", "\\b(peppers?|jalapenos?)\\b",
  "carrot", "\\bcarrots?\\b",
  "spinach", "\\bspinach\\b",
  "mushroom", "\\bmushrooms?\\b",
  "broccoli", "\\bbroccoli\\b",
  "corn", "\\b(corn|maize)\\b",
  "beans", "\\b(beans?|kidney beans|black beans|pinto beans)\\b",
  "peas", "\\bpeas?\\b",
  "rice", "\\brice\\b",
  "pasta/noodles", "\\b(pasta|noodles?|spaghetti|macaroni)\\b",
  "bread/roll", "\\b(bread|rolls?|bun|buns|bagel|croissant|tortilla)\\b",
  "wheat/flour", "\\b(wheat|flour)\\b",
  "apple", "\\bapples?\\b",
  "banana", "\\bbananas?\\b",
  "blueberry", "\\bblueberries\\b",
  "strawberry", "\\bstrawberries\\b",
  "lemon", "\\blemons?\\b",
  "nuts", "\\b(almonds?|walnuts?|peanuts?|pecans?|cashews?|pistachios?)\\b",
  "chocolate", "\\bchocolate\\b",
  "sugar/syrup", "\\b(sugar|syrup|honey)\\b",
  "herbs/spices", "\\b(cinnamon|pepper|basil|oregano|cumin|paprika|ginger|garlic)\\b"
)

derived_pattern <- paste0(
  "\\b(",
  "cheese|yogurt|yoghurt|butter|margarine|cream cheese|",
  "juice|nectar|oil|flour|starch|jam|jelly|marmalade|",
  "preserve|syrup|vinegar|sauce|dressing|condiment|",
  "bread|cracker|biscuit|cookie|pasta|noodle|cereal|",
  "coffee|tea|cocoa|chocolate|wine|beer|spirit|liqueur|",
  "tofu|tempeh|miso|soy sauce|",
  "canned|tinned|smoked|cured|pickled|fermented|",
  "dried|dehydrated|powder|concentrate|extract|paste|",
  "processed|salted|preserved|tallow|",
  "coconut milk|stock|broth|tahini|",
  "meat substitute|plant based meat|veggie burger|vegetarian fillet|",
  "protein isolate|protein concentrate",
  ")\\b"
)

# Terms indicating a simple food/commodity, including common categories.
raw_identity_pattern <- paste0(
  "\\b(",
  "beef|veal|pork|lamb|mutton|goat|venison|bison|rabbit|",
  "chicken|turkey|duck|goose|quail|",
  "salmon|tuna|cod|haddock|trout|tilapia|shrimp|crab|lobster|",
  "egg|eggs|milk|",
  "apple|banana|orange|pear|peach|plum|grape|berry|berries|",
  "carrot|potato|tomato|onion|lettuce|spinach|broccoli|",
  "cabbage|cauliflower|pepper|cucumber|zucchini|squash|",
  "rice|wheat|oats|barley|corn|maize|",
  "beans|peas|lentils|chickpeas|soybeans|",
  "almond|walnut|peanut|pecan|cashew|pistachio|",
  "mushroom|garlic|ginger|basil|parsley|cinnamon|",
  "honey|water|coconut|avocado|olive|",
  "turbot|pike|sardine|mackerel|herring|eel|",
  "turtle|frog",
  ")\\b"
)

extract_components <- function(txt) {
  if (is.na(txt) || txt == "") return(character())
  hits <- component_patterns$Component[
    vapply(
      component_patterns$Pattern,
      function(p) stringr::str_detect(txt, stringr::regex(p)),
      logical(1)
    )
  ]
  unique(hits)
}

extract_main_identity <- function(txt, food_type, components) {
  if (is.na(txt) || txt == "") return(NA_character_)

  if (food_type == "Composite") {
    # Prefer the dish head, not an ingredient.
    dish_terms <- c(
      "pizza", "lasagna", "lasagne", "sandwich", "soup", "stew",
      "casserole", "salad", "taco", "burrito", "enchilada",
      "quesadilla", "tostada", "tamale", "pupusa", "chimichanga",
      "egg roll", "pot pie", "pancake", "waffle", "fried rice",
      "dumpling", "chow mein", "risotto", "paella", "nachos",
      "empanada", "gratin", "souffle", "succotash", "crisp",
      "pie", "cake", "pudding", "dessert", "mousse", "fudge"
    )
    for (term in dish_terms) {
      if (stringr::str_detect(txt, paste0("\\b", term, "s?\\b"))) {
        return(term)
      }
    }
    return(txt)
  }

  # For derived products preserve the complete product identity:
  # "apple juice" must not be reduced to "apple".
  txt
}

identify_food <- function(food_name) {
  txt <- normalize_text(food_name)
  components <- extract_components(txt)

  has_dish_head <- stringr::str_detect(
    txt, stringr::regex(composite_dish_pattern)
  )

  has_connector <- stringr::str_detect(
    txt, "\\b(with|and|topped with|filled with|stuffed with)\\b"
  )

  # Multi-component names with a dish/product head are composite.
  # "ham cheese roll" is detected through roll + 2 components.
  component_count <- length(components)
  has_multi_component_dish <- component_count >= 2 &&
    stringr::str_detect(
      txt,
      "\\b(roll|wrap|pancake|waffle|biscuit|croissant|tortilla|tostada|tamale|empanada)\\b"
    )

  is_sauce_or_condiment <- stringr::str_detect(
    txt, "\\b(sauce|dressing|condiment|gravy|marinade)\\b"
  )

  is_composite <- has_dish_head ||
    (!is_sauce_or_condiment && has_connector && component_count >= 1) ||
    has_multi_component_dish

  is_derived <- stringr::str_detect(
    txt, stringr::regex(derived_pattern)
  )

  if (is_composite) {
    food_type <- "Composite"
    reason <- "Composite dish pattern or multiple components"
  } else if (is_derived) {
    food_type <- "Derived"
    reason <- "Processed or derived product indicator"
  } else if (stringr::str_detect(txt, stringr::regex(raw_identity_pattern))) {
    food_type <- "Raw"
    reason <- "Recognized single-food identity without composite/derived cue"
  } else {
    food_type <- "Uncertain"
    reason <- "Food type could not be determined confidently"
  }

  main_identity <- extract_main_identity(txt, food_type, components)

  normalized_composite_query <- if (food_type == "Composite") {
    if (length(components) > 0) {
      paste0(
        "composite dish: ", main_identity,
        " containing ", paste(components, collapse = ", ")
      )
    } else {
      paste0("composite dish: ", txt)
    }
  } else {
    NA_character_
  }

  tibble::tibble(
    food = food_name,
    normalized_food = txt,
    Food_Type = food_type,
    Main_Food_Identity = main_identity,
    Extracted_Components = if (length(components) == 0) {
      NA_character_
    } else {
      paste(components, collapse = "; ")
    },
    Component_Count = as.integer(component_count),
    Type_Reason = reason,
    Normalized_Composite_Query = normalized_composite_query
  )
}

stage1 <- purrr::map_dfr(food_names, identify_food)

readr::write_csv(
  stage1,
  file.path(output_dir, "foodex2_stage1_food_type_and_identity.csv")
)

cat("\nStage 1 food type counts:\n")
print(stage1 %>% count(Food_Type, sort = TRUE))

# ----------------------------
# 5. GENERAL HEURISTIC MATCHING
# ----------------------------

match_heuristics <- function(food_name) {
  txt <- normalize_text(food_name)
  matched_idx <- which(vapply(
    seq_len(nrow(rules)),
    function(i) {
      stringr::str_detect(txt, stringr::regex(rules$Pattern[i]))
    },
    logical(1)
  ))

  if (length(matched_idx) == 0) {
    return(tibble::tibble(
      heuristic_categories = NA_character_,
      heuristic_n_categories = 0L,
      heuristic_category = NA_character_,
      heuristic_code = NA_character_,
      heuristic_rules = NA_character_
    ))
  }

  matched <- rules[matched_idx, , drop = FALSE]
  categories <- unique(matched$FoodEx2_Category)
  codes <- unique(matched$FoodEx2_Level1_Code)

  tibble::tibble(
    heuristic_categories = paste(categories, collapse = " | "),
    heuristic_n_categories = length(categories),
    heuristic_category = if (length(categories) == 1 && length(codes) == 1) {
      categories[[1]]
    } else {
      NA_character_
    },
    heuristic_code = if (length(categories) == 1 && length(codes) == 1) {
      codes[[1]]
    } else {
      NA_character_
    },
    heuristic_rules = paste(matched_idx, collapse = ";")
  )
}

heuristic_results <- purrr::map_dfr(
  stage1$food,
  match_heuristics
)

stage1 <- bind_cols(stage1, heuristic_results)

# ----------------------------
# 6. BUILD FOODEx2 QUERY PLAN
# ----------------------------

query_plan <- purrr::map_dfr(seq_len(nrow(stage1)), function(i) {
  x <- stage1[i, ]

  if (x$Food_Type == "Composite") {
    tibble::tibble(
      food = x$food,
      query_role = c("original", "normalized_composite"),
      query_text = c(x$food, x$Normalized_Composite_Query)
    )
  } else if (x$Food_Type == "Derived") {
    tibble::tibble(
      food = x$food,
      query_role = "original",
      query_text = x$food
    )
  } else if (
    x$Food_Type == "Raw" &&
      (is.na(x$heuristic_category) || x$heuristic_n_categories != 1)
  ) {
    tibble::tibble(
      food = x$food,
      query_role = "original",
      query_text = x$food
    )
  } else if (x$Food_Type == "Uncertain") {
    tibble::tibble(
      food = x$food,
      query_role = "original",
      query_text = x$food
    )
  } else {
    tibble::tibble(
      food = character(),
      query_role = character(),
      query_text = character()
    )
  }
}) %>%
  filter(!is.na(query_text), query_text != "") %>%
  distinct(food, query_role, query_text)

unique_queries <- unique(query_plan$query_text)

cat(
  "\nFoodEx2 query plan: ", nrow(query_plan),
  " food-query pairs; ", length(unique_queries),
  " unique query strings.\n",
  sep = ""
)

# ----------------------------
# 7. FOODEx2 API CACHE + REQUESTS
# ----------------------------

empty_cache <- tibble::tibble(
  query_text = character(),
  threshold = integer(),
  api_status = character(),
  response_json = character()
)

load_cache <- function(path) {
  if (!file.exists(path)) return(empty_cache)

  x <- readr::read_csv(path, show_col_types = FALSE)
  required <- c("query_text", "threshold", "api_status", "response_json")
  if (!all(required %in% names(x))) {
    stop("Unexpected API cache structure: ", path)
  }

  x %>%
    select(all_of(required)) %>%
    mutate(
      query_text = as.character(query_text),
      threshold = as.integer(threshold),
      api_status = as.character(api_status),
      response_json = as.character(response_json)
    ) %>%
    distinct(query_text, threshold, .keep_all = TRUE)
}

request_foodex2 <- function(query_text, threshold) {
  response <- tryCatch(
    httr::GET(
      url = api_url,
      query = list(
        desc = query_text,
        thld = threshold,
        lang = language,
        model = api_model,
        smartAcc = tolower(as.character(smart_accuracy))
      ),
      httr::user_agent("R FoodEx2 type-aware L1 classification"),
      httr::timeout(api_timeout_seconds)
    ),
    error = function(e) e
  )

  if (inherits(response, "error")) {
    return(tibble::tibble(
      query_text = query_text,
      threshold = as.integer(threshold),
      api_status = paste0("request_error: ", conditionMessage(response)),
      response_json = NA_character_
    ))
  }

  response_text <- httr::content(
    response, as = "text", encoding = "UTF-8"
  )

  if (httr::http_error(response)) {
    return(tibble::tibble(
      query_text = query_text,
      threshold = as.integer(threshold),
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
      query_text = query_text,
      threshold = as.integer(threshold),
      api_status = "invalid_json",
      response_json = response_text
    ))
  }

  tibble::tibble(
    query_text = query_text,
    threshold = as.integer(threshold),
    api_status = "ok",
    response_json = response_text
  )
}

query_with_cache <- function(queries, threshold, cache_path) {
  cache <- load_cache(cache_path)
  successful <- cache %>%
    filter(threshold == !!threshold, api_status == "ok") %>%
    pull(query_text)

  to_query <- setdiff(queries, successful)

  cat(
    "\nFoodEx2 threshold ", threshold, ": ",
    length(successful), " cached; ",
    length(to_query), " new queries.\n",
    sep = ""
  )

  if (length(to_query) > 0) {
    for (i in seq_along(to_query)) {
      q <- to_query[[i]]
      cat(
        "\rQuery ", i, "/", length(to_query), ": ",
        substr(q, 1, 65), "                         ",
        sep = ""
      )

      one <- request_foodex2(q, threshold)
      cache <- bind_rows(
        cache %>% filter(!(query_text == q & threshold == !!threshold)),
        one
      )
      readr::write_csv(cache, cache_path)
      Sys.sleep(request_delay)
    }
    cat("\n")
  }

  cache
}

cache40 <- query_with_cache(
  unique_queries, primary_threshold, cache_file
)

# ----------------------------
# 8. PARSE + MAP API CANDIDATES TO OFFICIAL L1
# ----------------------------

extract_candidates <- function(query_text, threshold, response_json) {
  if (is.na(response_json) || response_json == "") {
    return(tibble::tibble())
  }

  parsed <- tryCatch(
    jsonlite::fromJSON(response_json, simplifyVector = FALSE),
    error = function(e) NULL
  )
  if (is.null(parsed)) return(tibble::tibble())

  candidates <- parsed$BT
  if (is.null(candidates)) candidates <- parsed$bt
  if (is.null(candidates) || length(candidates) == 0) {
    return(tibble::tibble())
  }

  purrr::map_dfr(seq_along(candidates), function(i) {
    x <- candidates[[i]]
    tibble::tibble(
      query_text = query_text,
      threshold = as.integer(threshold),
      prediction = as.integer(i),
      termCode = if (is.null(x$termCode)) NA_character_ else as.character(x$termCode),
      termExtendedName = if (is.null(x$termExtendedName)) NA_character_ else as.character(x$termExtendedName),
      scopeNote = if (is.null(x$termScopeNote)) NA_character_ else as.character(x$termScopeNote),
      acc = if (is.null(x$acc)) NA_real_ else suppressWarnings(as.numeric(x$acc)),
      deprecated = if (is.null(x$deprecated)) NA_integer_ else suppressWarnings(as.integer(x$deprecated)),
      detailLevel = if (is.null(x$detailLevel)) NA_character_ else as.character(x$detailLevel),
      fullCode = if (is.null(x$allFacets)) NA_character_ else as.character(x$allFacets)
    )
  })
}

parse_cache <- function(cache, threshold) {
  x <- cache %>% filter(threshold == !!threshold, api_status == "ok")
  if (nrow(x) == 0) return(tibble::tibble())

  purrr::map_dfr(seq_len(nrow(x)), function(i) {
    extract_candidates(
      x$query_text[i], x$threshold[i], x$response_json[i]
    )
  })
}

term_to_l1 <- terms %>%
  filter(!is.na(expoHierarchyCode), expoHierarchyCode != "") %>%
  mutate(
    Level1_Hierarchy_Code = stringr::str_extract(
      expoHierarchyCode, "^[^.]+"
    )
  ) %>%
  left_join(
    l1_categories %>%
      select(Level1_Hierarchy_Code, FoodEx2_Level1_Code, FoodEx2_Category),
    by = "Level1_Hierarchy_Code"
  ) %>%
  select(termCode, FoodEx2_Level1_Code, FoodEx2_Category) %>%
  distinct(termCode, .keep_all = TRUE)

map_candidates <- function(x) {
  if (nrow(x) == 0) return(x)
  x %>% left_join(term_to_l1, by = "termCode")
}

score_candidates <- function(x) {
  if (nrow(x) == 0) {
    return(tibble::tibble(
      query_text = character(), threshold = integer(),
      FoodEx2_Level1_Code = character(),
      FoodEx2_Category = character(),
      Mean_Accuracy = double(), Max_Accuracy = double(),
      Candidate_Count = integer(), Margin = double()
    ))
  }

  active <- x %>%
    group_by(query_text, threshold) %>%
    mutate(has_active = any(is.na(deprecated) | deprecated == 0)) %>%
    filter(!has_active | is.na(deprecated) | deprecated == 0) %>%
    ungroup()

  scores <- active %>%
    filter(
      !is.na(FoodEx2_Level1_Code),
      !is.na(FoodEx2_Category),
      !is.na(acc)
    ) %>%
    group_by(
      query_text, threshold,
      FoodEx2_Level1_Code, FoodEx2_Category
    ) %>%
    summarise(
      Mean_Accuracy = mean(acc, na.rm = TRUE),
      Max_Accuracy = max(acc, na.rm = TRUE),
      Candidate_Count = dplyr::n(),
      .groups = "drop"
    ) %>%
    group_by(query_text, threshold) %>%
    arrange(
      desc(Mean_Accuracy), desc(Max_Accuracy),
      desc(Candidate_Count), .by_group = TRUE
    ) %>%
    mutate(
      Rank = dplyr::row_number(),
      Second_Best_Mean = if (dplyr::n() >= 2) dplyr::nth(Mean_Accuracy, 2) else 0,
      Margin = Mean_Accuracy - Second_Best_Mean
    ) %>%
    ungroup()

  scores
}

candidates40 <- parse_cache(cache40, primary_threshold) %>%
  map_candidates()

scores40 <- score_candidates(candidates40)

# Retry at threshold 20 only for query strings without a mapped L1 at 40.
queries_with_l1_40 <- unique(scores40$query_text)
queries_without_l1_40 <- setdiff(unique_queries, queries_with_l1_40)

if (length(queries_without_l1_40) > 0) {
  cache20 <- query_with_cache(
    queries_without_l1_40,
    fallback_threshold,
    cache_file
  )
  candidates20 <- parse_cache(cache20, fallback_threshold) %>%
    map_candidates()
  scores20 <- score_candidates(candidates20)
} else {
  candidates20 <- tibble::tibble()
  scores20 <- tibble::tibble()
}

all_candidates <- bind_rows(candidates40, candidates20)
all_scores <- bind_rows(scores40, scores20)

# Best score per query: threshold 40 preferred, threshold 20 fallback.
best_query_scores <- all_scores %>%
  arrange(query_text, desc(threshold), desc(Mean_Accuracy), desc(Max_Accuracy)) %>%
  group_by(query_text) %>%
  slice(1) %>%
  ungroup()

# Join query-level results back to food/query roles.
query_results <- query_plan %>%
  left_join(
    best_query_scores %>%
      select(
        query_text, threshold, FoodEx2_Level1_Code,
        FoodEx2_Category, Mean_Accuracy, Max_Accuracy,
        Candidate_Count, Margin
      ),
    by = "query_text"
  )

readr::write_csv(
  all_candidates,
  file.path(output_dir, "foodex2_stage2_api_candidates.csv")
)
readr::write_csv(
  query_results,
  file.path(output_dir, "foodex2_stage2_query_scores.csv")
)

# ----------------------------
# 9. STAGE 3: TYPE-AWARE FINAL DECISION
# ----------------------------

get_query_result <- function(food_name, role) {
  z <- query_results %>%
    filter(food == food_name, query_role == role)
  if (nrow(z) == 0) return(NULL)
  z[1, , drop = FALSE]
}

classification <- purrr::map_dfr(seq_len(nrow(stage1)), function(i) {
  x <- stage1[i, ]
  food <- x$food
  hcat <- x$heuristic_category
  hcode <- x$heuristic_code

  final_cat <- NA_character_
  final_code <- NA_character_
  source <- NA_character_
  reason <- NA_character_
  review <- TRUE

  original <- get_query_result(food, "original")
  normalized <- get_query_result(food, "normalized_composite")

  if (x$Food_Type == "Raw") {
    if (!is.na(hcat) && x$heuristic_n_categories == 1) {
      final_cat <- hcat
      final_code <- hcode
      source <- "Raw: heuristic"
      reason <- "Single unambiguous official L1 heuristic match"
      review <- FALSE
    } else if (!is.null(original) && !is.na(original$FoodEx2_Category)) {
      final_cat <- original$FoodEx2_Category
      final_code <- original$FoodEx2_Level1_Code
      source <- paste0("Raw: FoodEx2 threshold ", original$threshold)
      reason <- "Heuristic was ambiguous or unmatched; FoodEx2 selected an L1"
      review <- is.na(original$Mean_Accuracy) ||
        original$Mean_Accuracy < 0.50 ||
        is.na(original$Margin) || original$Margin < 0.10 ||
        original$threshold == fallback_threshold
    } else {
      reason <- "Raw food: no unambiguous heuristic or mapped FoodEx2 result"
      source <- "Unclassified"
    }

  } else if (x$Food_Type == "Derived") {
    if (!is.null(original) && !is.na(original$FoodEx2_Category)) {
      final_cat <- original$FoodEx2_Category
      final_code <- original$FoodEx2_Level1_Code
      source <- paste0("Derived: FoodEx2 threshold ", original$threshold)
      reason <- "FoodEx2-first classification for derived product"
      review <- is.na(original$Mean_Accuracy) ||
        original$Mean_Accuracy < 0.50 ||
        is.na(original$Margin) || original$Margin < 0.10 ||
        original$threshold == fallback_threshold
    } else if (!is.na(hcat) && x$heuristic_n_categories == 1) {
      final_cat <- hcat
      final_code <- hcode
      source <- "Derived: heuristic fallback"
      reason <- "FoodEx2 had no mapped L1; one unambiguous heuristic matched"
      review <- TRUE
    } else {
      reason <- "Derived product: no mapped FoodEx2 result or unambiguous heuristic"
      source <- "Unclassified"
    }

  } else if (x$Food_Type == "Composite") {
    # Composite is the default. Override only if both full-description
    # queries agree on the same non-composite category and meet both
    # score and margin criteria at threshold 40.
    composite_override <- FALSE

    if (
      !is.null(original) && !is.null(normalized) &&
      !is.na(original$FoodEx2_Category) &&
      !is.na(normalized$FoodEx2_Category) &&
      original$FoodEx2_Category == normalized$FoodEx2_Category &&
      original$FoodEx2_Category != "Composite dishes" &&
      original$threshold == primary_threshold &&
      normalized$threshold == primary_threshold &&
      !is.na(original$Mean_Accuracy) &&
      !is.na(normalized$Mean_Accuracy) &&
      !is.na(original$Margin) &&
      !is.na(normalized$Margin) &&
      original$Mean_Accuracy >= composite_override_min_mean &&
      normalized$Mean_Accuracy >= composite_override_min_mean &&
      original$Margin >= composite_override_min_margin &&
      normalized$Margin >= composite_override_min_margin
    ) {
      composite_override <- TRUE
    }

    if (composite_override) {
      final_cat <- original$FoodEx2_Category
      final_code <- original$FoodEx2_Level1_Code
      source <- "Composite: FoodEx2 consensus override"
      reason <- paste0(
        "Original and normalized full-dish queries independently agreed; ",
        "both met strong relevance and margin criteria"
      )
      review <- TRUE
    } else {
      final_cat <- composite_l1$FoodEx2_Category
      final_code <- composite_l1$FoodEx2_Level1_Code
      source <- "Composite: default"
      reason <- if (
        !is.null(original) && !is.null(normalized)
      ) {
        "Defaulted to Composite dishes; FoodEx2 did not meet strict consensus override criteria"
      } else {
        "Composite food identified from description; defaulted to Composite dishes"
      }
      api_suggests_alternative <- (
        !is.null(original) &&
          !is.na(original$FoodEx2_Category) &&
          original$FoodEx2_Category != "Composite dishes" &&
          !is.na(original$Mean_Accuracy) &&
          original$Mean_Accuracy >= 0.90
      ) || (
        !is.null(normalized) &&
          !is.na(normalized$FoodEx2_Category) &&
          normalized$FoodEx2_Category != "Composite dishes" &&
          !is.na(normalized$Mean_Accuracy) &&
          normalized$Mean_Accuracy >= 0.90
      )
      review <- api_suggests_alternative
    }

  } else {
    # Uncertain: FoodEx2 first, then one unambiguous heuristic fallback.
    if (!is.null(original) && !is.na(original$FoodEx2_Category)) {
      final_cat <- original$FoodEx2_Category
      final_code <- original$FoodEx2_Level1_Code
      source <- paste0("Uncertain: FoodEx2 threshold ", original$threshold)
      reason <- "Food type uncertain; FoodEx2 used as primary classifier"
      review <- TRUE
    } else if (!is.na(hcat) && x$heuristic_n_categories == 1) {
      final_cat <- hcat
      final_code <- hcode
      source <- "Uncertain: heuristic fallback"
      reason <- "FoodEx2 returned no mapped L1; one heuristic category matched"
      review <- TRUE
    } else {
      source <- "Unclassified"
      reason <- "Food type uncertain and no usable FoodEx2/heuristic result"
    }
  }

  tibble::tibble(
    food = food,
    Food_Category = final_cat,
    FoodEx2_L1_Code = final_code,
    Classification_Source = source,
    Classification_Reason = reason,
    Review_Required = review
  )
})

accuracy_by_food <- query_results %>%
  group_by(food) %>%
  summarise(
    FoodEx2_Mean_Accuracy = if (all(is.na(Mean_Accuracy))) {
      NA_real_
    } else {
      max(Mean_Accuracy, na.rm = TRUE)
    },
    .groups = "drop"
  )

food_classification <- stage1 %>%
  left_join(classification, by = "food") %>%
  left_join(accuracy_by_food, by = "food")

# Check final categories and codes against Appendix B.
invalid_categories <- food_classification %>%
  filter(
    !is.na(Food_Category),
    !Food_Category %in% l1_categories$FoodEx2_Category
  )
invalid_codes <- food_classification %>%
  filter(
    !is.na(FoodEx2_L1_Code),
    !FoodEx2_L1_Code %in% l1_categories$FoodEx2_Level1_Code
  )

if (nrow(invalid_categories) > 0 || nrow(invalid_codes) > 0) {
  stop("Final output contains a category/code not found in official L1.")
}

# Classification audit: one row per distinct food name.
audit <- food_classification %>%
  select(
    food, Food_Type, Main_Food_Identity, Extracted_Components,
    Component_Count, Type_Reason,
    heuristic_categories, heuristic_n_categories,
    heuristic_category, heuristic_code, heuristic_rules,
    Food_Category, FoodEx2_L1_Code,
    Classification_Source, FoodEx2_Mean_Accuracy,
    Classification_Reason, Review_Required
  )

readr::write_csv(
  audit,
  file.path(output_dir, "foodex2_stage2_classification_audit.csv")
)

readr::write_csv(
  audit %>% filter(Review_Required | is.na(Food_Category)),
  file.path(output_dir, "foodex2_stage2_manual_review.csv")
)

# Join classifications back to the full nutritional dataset.
classification_output <- food_classification %>%
  select(
    food, Food_Type, Main_Food_Identity, Extracted_Components,
    Food_Category, FoodEx2_L1_Code,
    Classification_Source, FoodEx2_Mean_Accuracy,
    Classification_Reason, Review_Required
  )

data_final <- data_clean %>%
  left_join(classification_output, by = "food") %>%
  select(-.row_id_typeaware)

final_file <- file.path(
  output_dir,
  "food_per100g_foodex2_type_aware_v2.csv"
)
readr::write_csv(data_final, final_file)

# ----------------------------
# 10. SUMMARY + VALIDATION
# ----------------------------

cat("\n============================================\n")
cat("FOODEX2 TYPE-AWARE CLASSIFICATION V2\n")
cat("============================================\n")
cat("Input rows:", nrow(data_clean), "\n")
cat("Unique food names:", length(food_names), "\n")

cat("\nFood type counts:\n")
print(stage1 %>% count(Food_Type, sort = TRUE))

cat("\nFinal category counts:\n")
print(data_final %>% count(Food_Category, sort = TRUE), n = Inf)

cat("\nClassification source counts:\n")
print(food_classification %>% count(Classification_Source, sort = TRUE))

cat(
  "\nReview required:",
  sum(food_classification$Review_Required, na.rm = TRUE), "\n"
)
cat(
  "Unclassified:",
  sum(is.na(food_classification$Food_Category)), "\n"
)
cat("\nFinal dataset: ", final_file, "\n", sep = "")
cat("Audit: output/foodex2_stage2_classification_audit.csv\n")
cat("Review: output/foodex2_stage2_manual_review.csv\n")
cat("API cache: ", cache_file, "\n", sep = "")
cat("\nAll final categories and codes are validated against Appendix B L1.\n")
