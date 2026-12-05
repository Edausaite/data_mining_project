# ============================================================
# FOODEX2 L1 CLASSIFICATION: FOOD TYPE -> IDENTITY -> FOODEX2
# ============================================================
# Workflow:
# 1. Identify each food as Raw, Derived, Composite or Uncertain.
# 2. Extract a main food identity and, where possible, components.
# 3. Apply existing FoodEx2 L1 heuristic rules to the extracted
#    identity for non-composite foods.
# 4. Send ambiguous/unmatched foods and composite dishes to FoodEx2.
#    Composite descriptions remain intact; extracted components are
#    supplementary information, not replacements for the dish name.
# 5. Map all API Base Term candidates to official Exposure Hierarchy L1.
# 6. Select the L1 category with the highest mean candidate acc.
# 7. Retry at threshold 20 only when threshold 40 has no usable L1.
# 8. Export the intermediate food-type/identity table, API candidates,
#    final classifications and manual-review table.
#
# IMPORTANT:
# - No individual-food semantic override table is used.
# - Raw/Derived/Composite is an intermediate description, NOT the
#   final FoodEx2 category.
# - API acc is a relevance score, not a calibrated probability.
#
# Run from project root with:
#   data/food_per100g_clean.csv
#   data/efs310069e-sup-0002_appendixb.xlsx
# ============================================================

packages <- c("readr", "dplyr", "stringr", "httr", "jsonlite",
              "readxl", "tibble", "purrr", "tidyr")
missing_packages <- packages[!vapply(packages, requireNamespace, logical(1), quietly=TRUE)]
if (length(missing_packages)) install.packages(missing_packages)
invisible(lapply(packages, library, character.only=TRUE))
set.seed(321)

input_file <- "data/food_per100g_clean.csv"
hierarchy_file <- "data/efs310069e-sup-0002_appendixb.xlsx"
output_dir <- "output"
if (!dir.exists(output_dir)) dir.create(output_dir, recursive=TRUE)
if (!file.exists(input_file)) stop("Input file not found: ", input_file)
if (!file.exists(hierarchy_file)) stop("FoodEx2 hierarchy workbook not found: ", hierarchy_file)

api_url <- paste0("https://efsa-innovation-01.efsa.europa.eu/",
                  "foodexwebcomponentbackend/predict")
language <- "en"
api_model <- "BT"
smart_accuracy <- FALSE
request_delay <- 0.10
api_timeout_seconds <- 60
primary_threshold <- 40
fallback_threshold <- 20
primary_cache_file <- file.path(output_dir, "foodex2_api_cache_stage2.csv")
fallback_cache_file <- file.path(output_dir, "foodex2_api_cache_stage2_thld20.csv")

# ----------------------------
# 1. INPUT + OFFICIAL FOODEX2 HIERARCHY
# ----------------------------
data_clean <- readr::read_csv(input_file, show_col_types=FALSE)
if (!"food" %in% names(data_clean)) stop("Input CSV must contain a column named 'food'.")
data_clean <- data_clean %>% mutate(food=trimws(as.character(food)), .row_id=dplyr::row_number())
food_names <- data_clean %>% filter(!is.na(food), food!="") %>% distinct(food) %>% pull(food)
terms <- readxl::read_excel(hierarchy_file, sheet="term", .name_repair="unique")
required_term_columns <- c("termCode", "termExtendedName", "expoParentCode", "expoHierarchyCode")
missing_term_columns <- setdiff(required_term_columns, names(terms))
if (length(missing_term_columns)) stop("Hierarchy workbook missing columns: ", paste(missing_term_columns, collapse=", "))
terms <- terms %>% mutate(termCode=as.character(termCode), expoParentCode=as.character(expoParentCode), expoHierarchyCode=as.character(expoHierarchyCode))
l1_categories <- terms %>% filter(expoParentCode=="root") %>%
  transmute(FoodEx2_Level1_Code=termCode, FoodEx2_Category=as.character(termExtendedName),
            Level1_Hierarchy_Code=expoHierarchyCode) %>% distinct()
if (!nrow(l1_categories)) stop("No official FoodEx2 Exposure Hierarchy L1 roots found.")
normalize_text <- function(x) stringr::str_squish(stringr::str_replace_all(stringr::str_to_lower(as.character(x)), "[^[:alnum:]]+", " "))
l1_categories <- l1_categories %>% mutate(Category_Normalized=normalize_text(FoodEx2_Category))
get_l1 <- function(category_name) {
  z <- l1_categories %>% filter(Category_Normalized==normalize_text(category_name))
  if (nrow(z)!=1) stop("Could not uniquely map category to official FoodEx2 L1: ", category_name)
  z
}

# ----------------------------
# 2. FOOD TYPE IDENTIFICATION + MAIN IDENTITY EXTRACTION
# ----------------------------
# These are conservative linguistic rules. A food is not called
# composite merely because its name contains several keywords.
composite_pattern <- paste0(
  "\\b(lasagna|lasagne|pizza|casserole|stew|risotto|paella|dumpling|pierogi|sushi|",
  "sandwich|hamburger|cheeseburger|burrito|enchilada|quesadilla|taco|meatloaf|pancakes?|waffles?|omelet|omelette|quiche|wraps?|",
  "macaroni and cheese|mac and cheese|succotash|pot pie|shepherd.?s pie|fried rice|",
  "stuffed pepper|stuffed cabbage|chicken pot pie|stroganoff|chili con carne|soup|chowder|",
  "fruit salad|chicken salad|tuna salad|egg salad|potato salad|pasta salad|seafood salad|",
  "chowder|egg roll|tamale|pupusa|tostada|ready meal|prepared meal|frozen meal|",
  "mixed dish|mixed meal|meal entree|entree|hotdog with chili)\\b"
)
# A combination phrase is composite only when there is a connector and
# at least two recognizable food components are detected.
component_terms <- c(
  "chicken","turkey","beef","pork","ham","bacon","sausage","fish","tuna","salmon","shrimp","crab",
  "egg","cheese","milk","cream","yogurt","potato","tomato","onion","pepper","carrot","spinach",
  "broccoli","corn","beans","peas","rice","pasta","noodles","bread","wheat","apple","banana",
  "blueberry","strawberry","mushroom","lettuce","cabbage","avocado","sour cream","butter"
)
processing_words <- c("raw","cooked","boiled","baked","fried","roasted","grilled","steamed","smoked",
                      "dried","dehydrated","frozen","fresh","canned","tinned","pickled","salted",
                      "unsalted","sliced","diced","chopped","whole","skinless","boneless","lean",
                      "ground","minced","shredded","crushed")
derived_pattern <- paste0("\\b(cheese|yogurt|yoghurt|butter|ghee|margarine|oil|juice|nectar|flour|meal|starch|",
                          "bread|toast|bagel|cracker|pasta|noodle|cereal|granola|jam|jelly|marmalade|syrup|",
                          "sauce|dressing|vinegar|ketchup|mustard|mayonnaise|pudding|custard|ice cream|",
                          "chocolate|candy|confectionery|sausage|salami|ham|bacon|protein powder|chips|crisps|snack|",
                          "infant formula|formula|extract|powder|concentrate|preserve|spread)\\b")

strip_prep_words <- function(x) {
  x <- normalize_text(x)
  for (w in processing_words) x <- stringr::str_replace_all(x, paste0("\\b", w, "\\b"), " ")
  stringr::str_squish(x)
}

extract_components <- function(x) {
  z <- normalize_text(x)
  hits <- component_terms[vapply(component_terms, function(term) stringr::str_detect(z, stringr::regex(paste0("\\b", term, "\\b"))), logical(1))]
  unique(hits)
}

identify_food <- function(food_name) {
  original <- normalize_text(food_name)
  if (is.na(food_name) || !nzchar(original)) {
    return(tibble::tibble(food_type="Uncertain", main_food=NA_character_, extracted_components=NA_character_,
                          food_type_reason="Empty food description", api_query=NA_character_))
  }
  components <- extract_components(original)
  has_connector <- stringr::str_detect(original, "\\b(with|and|plus|topped with|served with)\\b")
  explicit_composite <- stringr::str_detect(original, stringr::regex(composite_pattern))
  has_composite_form <- stringr::str_detect(original, "\\b(roll|wrap|pie|bowl|burrito|sandwich|pastry)\\b")
  is_composite <- explicit_composite || (has_connector && length(components)>=2) || (length(components)>=2 && has_composite_form)

  if (is_composite) {
    # Keep full description for API matching. Components are metadata only.
    dish_head <- stringr::str_extract(original, composite_pattern)
    if (is.na(dish_head)) dish_head <- original
    main_food <- stringr::str_squish(dish_head)
    food_type <- "Composite"
    reason <- if (explicit_composite) "Explicit composite-dish descriptor" else "Multiple food components joined by a connector"
    api_query <- original
  } else {
    main_food <- strip_prep_words(original)
    if (!nzchar(main_food)) main_food <- original
    is_derived <- stringr::str_detect(original, stringr::regex(derived_pattern)) ||
      stringr::str_detect(original, "\\b(smoked|cured|pickled|canned|tinned|dehydrated|fermented|dried)\\b")
    if (is_derived) {
      food_type <- "Derived"
      reason <- "Recognized processed food/product form"
    } else if (length(components)>=1 || stringr::str_count(original, "\\w+")<=5) {
      food_type <- "Raw"
      reason <- "Single identifiable food identity without a composite-dish pattern"
    } else {
      food_type <- "Uncertain"
      reason <- "Food form or identity could not be determined confidently"
    }
    # Query the extracted identity; original remains available in output.
    api_query <- main_food
  }
  tibble::tibble(food_type=food_type, main_food=main_food,
                 extracted_components=if (length(components)) paste(components, collapse="; ") else NA_character_,
                 food_type_reason=reason, api_query=api_query)
}

food_identity <- purrr::map_dfr(food_names, function(f) dplyr::bind_cols(tibble::tibble(food=f), identify_food(f)))
api_query_lookup <- food_identity %>% select(food, api_query)
readr::write_csv(food_identity, file.path(output_dir, "foodex2_food_type_and_identity.csv"))
cat("Food type summary:\n")
print(food_identity %>% count(food_type, sort=TRUE))

# ----------------------------
# 3. OFFICIAL FOODEX2 L1 HEURISTIC RULES
# ----------------------------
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

# Validate rule labels against the official Appendix B hierarchy.
rules <- rules %>% mutate(FoodEx2_Category=as.character(FoodEx2_Category), Pattern=as.character(Pattern))
rule_category_lookup <- purrr::map_dfr(unique(rules$FoodEx2_Category), get_l1) %>%
  select(FoodEx2_Category, FoodEx2_Level1_Code) %>% distinct()
rules <- rules %>% left_join(rule_category_lookup, by="FoodEx2_Category")
if (any(is.na(rules$FoodEx2_Level1_Code))) stop("A heuristic category is not an official FoodEx2 L1.")

classify_identity <- function(identity) {
  if (is.na(identity) || !nzchar(identity)) return(tibble::tibble(heuristic_category=NA_character_, heuristic_code=NA_character_, heuristic_status="No identity"))
  idx <- which(vapply(seq_len(nrow(rules)), function(i) stringr::str_detect(identity, stringr::regex(rules$Pattern[i])), logical(1)))
  if (!length(idx)) return(tibble::tibble(heuristic_category=NA_character_, heuristic_code=NA_character_, heuristic_status="No heuristic match"))
  matched <- rules[idx, , drop=FALSE]
  cats <- unique(matched$FoodEx2_Category)
  # Do not infer a composite dish from ingredient overlaps.
  if (length(cats)==1 && cats != "Composite dishes") {
    return(tibble::tibble(heuristic_category=cats, heuristic_code=matched$FoodEx2_Level1_Code[1], heuristic_status="Single L1 identity match"))
  }
  if (length(cats)==1 && cats == "Composite dishes" && stringr::str_detect(identity, stringr::regex(composite_pattern))) {
    z <- get_l1("Composite dishes")
    return(tibble::tibble(heuristic_category=z$FoodEx2_Category, heuristic_code=z$FoodEx2_Level1_Code, heuristic_status="Explicit composite identity match"))
  }
  tibble::tibble(heuristic_category=NA_character_, heuristic_code=NA_character_, heuristic_status="Ambiguous heuristic matches")
}

heuristic_results <- food_identity %>%
  rowwise() %>%
  mutate(.heur= list(if (food_type=="Composite") tibble::tibble(heuristic_category=NA_character_, heuristic_code=NA_character_, heuristic_status="Composite routed to FoodEx2") else classify_identity(main_food))) %>%
  tidyr::unnest_wider(.heur) %>% ungroup()

# Composite foods are always sent to FoodEx2 using the full original description.
# Uncertain, ambiguous and unmatched identities are also sent to the API.
foods_for_foodex2 <- heuristic_results %>%
  filter(food_type %in% c("Composite", "Uncertain") | is.na(heuristic_category)) %>%
  pull(food)
cat("\nHeuristic direct assignments:", sum(!is.na(heuristic_results$heuristic_category)),
    "\nFoodEx2 queries:", length(foods_for_foodex2), "\n")

# ----------------------------
# 4. FOODEX2 API + CACHE + CANDIDATE MAPPING
# ----------------------------
# 5. FOODEx2 API CACHE + REQUESTS
# ----------------------------

empty_cache <- tibble::tibble(
  food = character(),
  api_status = character(),
  response_json = character()
)

load_cache <- function(path) {
  if (!file.exists(path)) {
    return(empty_cache)
  }

  x <- readr::read_csv(path, show_col_types = FALSE)

  required <- c("food", "api_status", "response_json")
  if (!all(required %in% names(x))) {
    stop("Unexpected FoodEx2 cache structure: ", path)
  }

  x %>%
    select(all_of(required)) %>%
    mutate(
      food = as.character(food),
      api_status = as.character(api_status),
      response_json = as.character(response_json)
    ) %>%
    distinct(food, .keep_all = TRUE)
}

request_foodex2 <- function(food, threshold) {

  response <- tryCatch(
    httr::GET(
      url = api_url,
      query = list(
        desc = api_query_lookup$api_query[match(food, api_query_lookup$food)],
        thld = threshold,
        lang = language,
        model = api_model,
        smartAcc = tolower(as.character(smart_accuracy))
      ),
      httr::user_agent("R FoodEx2 L1 hybrid categorization"),
      httr::timeout(api_timeout_seconds)
    ),
    error = function(e) e
  )

  if (inherits(response, "error")) {
    return(tibble::tibble(
      food = food,
      api_status = paste0(
        "request_error: ", conditionMessage(response)
      ),
      response_json = NA_character_
    ))
  }

  response_text <- httr::content(
    response,
    as = "text",
    encoding = "UTF-8"
  )

  if (httr::http_error(response)) {
    return(tibble::tibble(
      food = food,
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
      api_status = "invalid_json",
      response_json = response_text
    ))
  }

  tibble::tibble(
    food = food,
    api_status = "ok",
    response_json = response_text
  )
}

query_foods_with_cache <- function(foods, threshold, cache_path) {

  cache <- load_cache(cache_path)

  successful <- cache %>%
    filter(api_status == "ok") %>%
    pull(food)

  to_query <- setdiff(foods, successful)

  cat(
    "\nFoodEx2 threshold ", threshold,
    ": ", length(successful), " cached; ",
    length(to_query), " new requests.\n",
    sep = ""
  )

  if (length(to_query) > 0) {
    for (i in seq_along(to_query)) {

      current_food <- to_query[[i]]

      cat(
        "\rFoodEx2 thld=", threshold, " ",
        i, "/", length(to_query),
        " - ", substr(current_food, 1, 50),
        "                    ",
        sep = ""
      )

      one <- request_foodex2(current_food, threshold)

      cache <- bind_rows(
        cache %>% filter(food != current_food),
        one
      )

      # Persist after every request for resumability.
      readr::write_csv(cache, cache_path)
      Sys.sleep(request_delay)
    }

    cat("\n")
  }

  cache
}

if (length(foods_for_foodex2) > 0) {
  cache40 <- query_foods_with_cache(
    foods_for_foodex2,
    primary_threshold,
    primary_cache_file
  )
} else {
  cache40 <- load_cache(primary_cache_file)
}

# ----------------------------
# 6. EXTRACT ALL BASE TERM CANDIDATES
# ----------------------------

extract_candidates <- function(food, response_json, threshold) {

  if (is.na(response_json) || response_json == "") {
    return(tibble::tibble())
  }

  parsed <- tryCatch(
    jsonlite::fromJSON(response_json, simplifyVector = FALSE),
    error = function(e) NULL
  )

  if (is.null(parsed)) {
    return(tibble::tibble())
  }

  candidates <- parsed$BT
  if (is.null(candidates)) candidates <- parsed$bt

  if (is.null(candidates) || length(candidates) == 0) {
    return(tibble::tibble())
  }

  purrr::map_dfr(seq_along(candidates), function(i) {

    x <- candidates[[i]]

    tibble::tibble(
      food = food,
      threshold = as.integer(threshold),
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
}

parse_cache <- function(cache, threshold) {

  if (nrow(cache) == 0) {
    return(tibble::tibble())
  }

  parsed <- purrr::map_dfr(seq_len(nrow(cache)), function(i) {

    if (cache$api_status[i] != "ok") {
      return(tibble::tibble())
    }

    extract_candidates(
      cache$food[i],
      cache$response_json[i],
      threshold
    )
  })

  parsed
}

candidates40 <- parse_cache(cache40, primary_threshold)

# Map each Base Term to its official L1 using the first hierarchy path node.
term_to_l1 <- terms %>%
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
    l1_categories %>%
      select(
        Level1_Hierarchy_Code,
        FoodEx2_Level1_Code,
        FoodEx2_Category
      ),
    by = "Level1_Hierarchy_Code"
  ) %>%
  select(
    termCode,
    FoodEx2_Level1_Code,
    FoodEx2_Category
  ) %>%
  distinct(termCode, .keep_all = TRUE)

map_candidates_to_l1 <- function(x) {
  if (nrow(x) == 0) {
    return(tibble::tibble(
      food = character(),
      threshold = integer(),
      prediction = integer(),
      termCode = character(),
      termExtendedName = character(),
      scopeNote = character(),
      acc = double(),
      deprecated = integer(),
      detailLevel = character(),
      fullCode = character(),
      FoodEx2_Level1_Code = character(),
      FoodEx2_Category = character()
    ))
  }

  x %>%
    left_join(term_to_l1, by = "termCode")
}

candidates40 <- map_candidates_to_l1(candidates40)

# Mean acc per L1 category, excluding deprecated terms when active
# candidates exist for that food.
score_l1_candidates <- function(candidates) {

  if (nrow(candidates) == 0) {
    return(tibble::tibble(
      food = character(),
      threshold = integer(),
      FoodEx2_Level1_Code = character(),
      FoodEx2_Category = character(),
      Mean_Accuracy = double(),
      Max_Accuracy = double(),
      Candidate_Count = integer()
    ))
  }

  candidates_for_scoring <- candidates %>%
    group_by(food) %>%
    mutate(
      has_active_candidate = any(
        is.na(deprecated) | deprecated == 0
      )
    ) %>%
    filter(
      !has_active_candidate |
        is.na(deprecated) |
        deprecated == 0
    ) %>%
    ungroup()

  candidates_for_scoring %>%
    filter(
      !is.na(FoodEx2_Level1_Code),
      !is.na(FoodEx2_Category),
      !is.na(acc)
    ) %>%
    group_by(
      food,
      threshold,
      FoodEx2_Level1_Code,
      FoodEx2_Category
    ) %>%
    summarise(
      Mean_Accuracy = mean(acc),
      Max_Accuracy = max(acc),
      Candidate_Count = n(),
      .groups = "drop"
    ) %>%
    arrange(
      food,
      desc(Mean_Accuracy),
      desc(Max_Accuracy),
      desc(Candidate_Count)
    )
}

scores40 <- score_l1_candidates(candidates40)

select_best_l1 <- function(scores) {
  if (nrow(scores) == 0) {
    return(tibble::tibble(
      food = character(),
      threshold = integer(),
      FoodEx2_Level1_Code = character(),
      FoodEx2_Category = character(),
      Mean_Accuracy = double(),
      Max_Accuracy = double(),
      Candidate_Count = integer()
    ))
  }

  scores %>%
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
}

best40 <- select_best_l1(scores40)

# Retry at lower threshold only when threshold 40 has no usable L1.
foods_without_l1_40 <- setdiff(
  foods_for_foodex2,
  best40$food
)

if (length(foods_without_l1_40) > 0) {

  cache20 <- query_foods_with_cache(
    foods_without_l1_40,
    fallback_threshold,
    fallback_cache_file
  )

  candidates20 <- parse_cache(cache20, fallback_threshold)
  candidates20 <- map_candidates_to_l1(candidates20)
  scores20 <- score_l1_candidates(candidates20)
  best20 <- select_best_l1(scores20)

} else {

  cache20 <- load_cache(fallback_cache_file)
  candidates20 <- tibble::tibble()
  scores20 <- tibble::tibble(
    food = character(),
    threshold = integer(),
    FoodEx2_Level1_Code = character(),
    FoodEx2_Category = character(),
    Mean_Accuracy = double(),
    Max_Accuracy = double(),
    Candidate_Count = integer()
  )
  best20 <- scores20
}

# Threshold 40 takes precedence. Threshold 20 is only a fallback.
best_foodex2 <- bind_rows(
  best40,
  best20 %>% filter(!food %in% best40$food)
) %>%
  arrange(food)

# ----------------------------

# ----------------------------
# 5. FINAL CLASSIFICATION + AUDIT EXPORTS
# ----------------------------
food_classification <- heuristic_results %>%
  left_join(best_foodex2 %>% select(food, API_Threshold=threshold,
                                    API_L1_Code=FoodEx2_Level1_Code,
                                    API_L1_Category=FoodEx2_Category,
                                    FoodEx2_Mean_Accuracy=Mean_Accuracy), by="food") %>%
  mutate(
    final_category=coalesce(heuristic_category, API_L1_Category),
    final_l1_code=coalesce(heuristic_code, API_L1_Code),
    classification_source=case_when(
      !is.na(heuristic_category) & food_type=="Composite" ~ "Heuristic: explicit composite",
      !is.na(heuristic_category) ~ "Heuristic: extracted identity",
      !is.na(API_L1_Category) & API_Threshold==primary_threshold ~ "FoodEx2 threshold 40",
      !is.na(API_L1_Category) & API_Threshold==fallback_threshold ~ "FoodEx2 threshold 20",
      TRUE ~ "Unclassified"
    ),
    classification_reason=case_when(
      !is.na(heuristic_category) ~ paste0(food_type, " identity matched one official L1 category"),
      food_type=="Composite" & !is.na(API_L1_Category) ~ "Full composite food description matched by FoodEx2",
      !is.na(API_L1_Category) ~ "FoodEx2 candidates mapped to official L1 and ranked by mean acc",
      TRUE ~ "No usable heuristic or FoodEx2 L1 match"
    ),
    review_required=case_when(
      classification_source=="Unclassified" ~ TRUE,
      classification_source=="FoodEx2 threshold 20" ~ TRUE,
      classification_source=="FoodEx2 threshold 40" ~ is.na(FoodEx2_Mean_Accuracy) | FoodEx2_Mean_Accuracy < 0.50,
      food_type=="Uncertain" ~ TRUE,
      TRUE ~ FALSE
    )
  )

# Export full classification trace, including intermediate variables.
readr::write_csv(food_classification %>% select(
  food, food_type, main_food, extracted_components, food_type_reason, api_query,
  heuristic_category, heuristic_code, heuristic_status,
  API_Threshold, API_L1_Category, API_L1_Code, FoodEx2_Mean_Accuracy,
  final_category, final_l1_code, classification_source, classification_reason, review_required
), file.path(output_dir, "foodex2_classification_audit.csv"))

readr::write_csv(food_classification %>% filter(review_required) %>% select(
  food, food_type, main_food, extracted_components, heuristic_status,
  API_L1_Category, final_category, final_l1_code, classification_source,
  FoodEx2_Mean_Accuracy, classification_reason, review_required
), file.path(output_dir, "foodex2_manual_review_stage2.csv"))

# Export candidate-level evidence for every API query.
readr::write_csv(bind_rows(candidates40, candidates20),
                 file.path(output_dir, "foodex2_all_api_candidates_stage2.csv"))

invalid <- food_classification %>% filter(!is.na(final_category) & !final_category %in% l1_categories$FoodEx2_Category)
if (nrow(invalid)) stop("Final category contains a non-official FoodEx2 L1 label.")
invalid_code <- food_classification %>% filter(!is.na(final_l1_code) & !final_l1_code %in% l1_categories$FoodEx2_Level1_Code)
if (nrow(invalid_code)) stop("Final code contains a non-official FoodEx2 L1 code.")

classification_output <- food_classification %>% transmute(
  food, Food_Type=food_type, Main_Food_Identity=main_food,
  Extracted_Components=extracted_components,
  Food_Category=final_category, FoodEx2_L1_Code=final_l1_code,
  Classification_Source=classification_source,
  FoodEx2_Mean_Accuracy=FoodEx2_Mean_Accuracy,
  Classification_Reason=classification_reason, Review_Required=review_required
)
data_final <- data_clean %>% left_join(classification_output, by="food") %>% select(-.row_id)
final_output_file <- file.path(output_dir, "food_per100g_foodex2_three_stage.csv")
readr::write_csv(data_final, final_output_file)

cat("\n=============================================\n")
cat("THREE-STAGE FOODEX2 CLASSIFICATION COMPLETE\n")
cat("=============================================\n")
cat("Rows:", nrow(data_final), "\n")
cat("Unique foods:", length(food_names), "\n")
cat("Food type counts:\n")
print(food_identity %>% count(food_type, sort=TRUE))
cat("\nFinal category counts:\n")
print(data_final %>% count(Food_Category, sort=TRUE), n=Inf)
cat("\nNeeds review:", sum(food_classification$review_required), "\n")
cat("Output:", final_output_file, "\n")
cat("Audit: output/foodex2_classification_audit.csv\n")
cat("Food identity: output/foodex2_food_type_and_identity.csv\n")
cat("Review: output/foodex2_manual_review_stage2.csv\n")
cat("API cache files are resumable. No per-food semantic overrides were applied.\n")
