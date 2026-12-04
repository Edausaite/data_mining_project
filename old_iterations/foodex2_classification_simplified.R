# ============================================================
# HYBRID FOOD CATEGORIZATION — OFFICIAL FOODEX2 LEVEL 1
# Heuristic rules + FoodEx2 API fallback
# Run from the project root.
# ============================================================

library(readr)
library(dplyr)
library(stringr)
library(httr)
library(jsonlite)
library(readxl)
library(tibble)
library(purrr)

# Files and API settings
input_file <- "data/food_per100g_clean.csv"
hierarchy_file <- "data/efs310069e-sup-0002_appendixb.xlsx"
output_dir <- "output"

dir.create(output_dir, showWarnings = FALSE, recursive = TRUE)

api_url <- "https://efsa-innovation-01.efsa.europa.eu/foodexwebcomponentbackend/predict"
api_model <- "BT"
language <- "en"
smart_accuracy <- FALSE
request_delay <- 0.10
api_timeout_seconds <- 60
primary_threshold <- 40
fallback_threshold <- 20

primary_cache_file <- file.path(output_dir, "foodex2_api_cache.csv")
fallback_cache_file <- file.path(output_dir, "foodex2_api_cache_thld20.csv")

# Read food data and the official FoodEx2 Exposure Hierarchy
data_clean <- read_csv(input_file, show_col_types = FALSE) %>%
  mutate(food = str_trim(as.character(food)))

food_names <- data_clean %>%
  filter(!is.na(food), food != "") %>%
  distinct(food) %>%
  pull(food)

terms <- read_excel(hierarchy_file, sheet = "term") %>%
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

normalize_text <- function(x) {
  x %>%
    str_to_lower() %>%
    str_replace_all("[^[:alnum:]]+", " ") %>%
    str_squish()
}

get_l1 <- function(category) {
  l1_categories %>%
    filter(normalize_text(FoodEx2_Category) == normalize_text(category)) %>%
    select(FoodEx2_Category, FoodEx2_Level1_Code)
}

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




# Attach official FoodEx2 codes to heuristic rules.
rules <- rules %>%
  left_join(
    map_dfr(unique(rules$FoodEx2_Category), get_l1),
    by = "FoodEx2_Category"
  )

# Explicit exceptions retained from the previous heuristic script.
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
  "\\bbacon tomato dressing\\b", "Seasoning, sauces and condiments",
  "\\boyster mushrooms?\\b", "Vegetables and vegetable products",
  "\\boyster sauce\\b", "Seasoning, sauces and condiments",
  "\\bred wine vinegar\\b", "Seasoning, sauces and condiments",
  "\\bcoffee liqueur\\b", "Alcoholic beverages",
  "\\bcocoa butter( oil)?\\b", "Animal and vegetable fats and oils and primary derivatives thereof",
  "\\bturnip greens?\\b", "Vegetables and vegetable products",
  "\\btapioca pudding\\b", "Sugar and similar, confectionery and water-based sweet desserts",
  "\\bcoconut water\\b", "Water and water-based beverages",
  "\\bginger ale\\b", "Water and water-based beverages",
  "\\bcocktail sauce\\b", "Seasoning, sauces and condiments",
  "\\brice sake\\b", "Alcoholic beverages",
  "\\bscallop squash\\b", "Vegetables and vegetable products",
  "\\bsnap beans?\\b", "Vegetables and vegetable products",
  "\\bpeanut butter fudge\\b", "Sugar and similar, confectionery and water-based sweet desserts",
  "\\bspaghetti with meat sauce\\b", "Composite dishes",
  "\\bcrab cake\\b", "Composite dishes",
  "\\bfruit cocktail( canned)?\\b", "Fruit and fruit products",
  "\\bmargarine with salt\\b", "Animal and vegetable fats and oils and primary derivatives thereof",
  "\\b(chicken|pork|vegetable) egg rolls?\\b", "Composite dishes",
  "\\btostada with guacamole\\b", "Composite dishes",
  "\\bcorn tamale\\b", "Composite dishes",
  "\\bdaiquiri\\b", "Alcoholic beverages",
  "\\bfruit punch\\b", "Water and water-based beverages",
  "\\bfrench fries\\b", "Starchy roots or tubers and products thereof, sugar plants",
  "\\bcorn on the cob( with butter)?\\b", "Vegetables and vegetable products",
  "\\b(sweet corn|white corn|yellow corn)\\b", "Vegetables and vegetable products",
  "\\bchickpea flour\\b", "Legumes, nuts, oilseeds and spices",
  "\\btahini\\b", "Legumes, nuts, oilseeds and spices",
  "\\bsesame flour\\b", "Legumes, nuts, oilseeds and spices",
  "\\bsoy flour\\b", "Legumes, nuts, oilseeds and spices",
  "\\bacorn (dried|raw|flour)\\b", "Legumes, nuts, oilseeds and spices",
  "\\bporterhouse steak\\b", "Meat and meat products",
  "\\brib eye steak\\b", "Meat and meat products",
  "\\bchuck (blade|eye) steak\\b", "Meat and meat products",
  "\\bboston butt steak\\b", "Meat and meat products",
  "\\bburbot (raw|cooked)\\b", "Fish and seafood",
  "\\b(butterfish|dolphinfish|whitefish|wolffish|mullet|sheepshead|rainbow smelt|turbot|milkfish|sucker|spot|drum|pout|ling) (raw|cooked|smoked)\\b", "Fish and seafood",
  "\\bgreen turtle\\b", "Amphibians, reptiles, and terrestrial invertebrates",
  "\\b(arroz con grandules|arroz con gandules|tamale navajo|pupusas?)( con [a-z ]+)?\\b", "Composite dishes",
  "\\b(big mac|big n tasty|whopper|double whopper|quarter pounder|filet o fish|premium fish sandwich|steak sandwich|hotdog with chili)\\b", "Composite dishes",
  "\\bhotdog\\b", "Meat and meat products",
  "\\bfish stock\\b", "Seasoning, sauces and condiments",
  "\\b(hummus|hommos)\\b", "Legumes, nuts, oilseeds and spices",
  "\\b(cottonseed oil|grapeseed oil|safflower oil|soy oil|poppyseed oil|sheanut oil|teaseed oil|tomatoseed oil|cupu assu oil)\\b", "Animal and vegetable fats and oils and primary derivatives thereof",
  "\\b(soy proteins? (concentrate|isolate)|meatless meatballs|vegetarian fillets|veggie burger|glucerna)\\b", "Products for non-standard diets, food imitates and food supplements",
  "\\b(soymilk|soy milk|vanilla soymilk)\\b", "Products for non-standard diets, food imitates and food supplements",
  "\\b(fruitcake|fruit coffeecake|shortcake|cheesecake|eclair|gingerbread|halavah|praline|butterscotch|gum drops|fondant|dulce de leche|vanilla frosting|white frosting|after eight mints|skittles|caramels)\\b", "Sugar and similar, confectionery and water-based sweet desserts",
  "\\bfruit leather\\b", "Fruit and fruit products",
  "\\b(pineapples|prunes|elderberries|gooseberries|chokecherries|loquats|sapodilla|soursop|pummelo|groundcherries|loganberries|ohelo berries|rose hips|rowan|naranjilla|abiyuch|jeijoa)\\b", "Fruit and fruit products",
  "\\b(blue mussels|clams?|scallops?|dolphinfish|butterfish|whitefish|wolffish|mullet|sheepshead|rainbow smelt|turbot|milkfish|sucker|spot|drum|pout|ling) (raw|cooked|smoked|canned|fried)\\b", "Fish and seafood",
  "\\b(boston butt steak|chuck blade roast|chuck eye steak|porterhouse steak|rib eye steak|mock tender steak|t bone steak|ground emu|emu fillet|squab meat)\\b", "Meat and meat products"
)

food_overrides <- food_overrides %>%
  left_join(
    map_dfr(unique(food_overrides$FoodEx2_Category), get_l1),
    by = "FoodEx2_Category"
  )

# Apply the first matching override, otherwise evaluate all general rules.
classify_food <- function(food_name) {
  override_match <- which(map_lgl(food_overrides$Pattern, ~ str_detect(food_name, regex(.x))))

  if (length(override_match)) {
    chosen <- food_overrides[override_match[1], ]
    return(tibble(
      food = food_name,
      heuristic_categories = chosen$FoodEx2_Category,
      n_heuristic_categories = 1L,
      heuristic_l1_code = chosen$FoodEx2_Level1_Code,
      heuristic_l1_category = chosen$FoodEx2_Category,
      heuristic_status = "Override: single official L1",
      heuristic_rule = paste0("Override_", override_match[1])
    ))
  }

  matched <- which(map_lgl(rules$Pattern, ~ str_detect(food_name, regex(.x))))

  if (!length(matched)) {
    return(tibble(
      food = food_name, heuristic_categories = NA_character_,
      n_heuristic_categories = 0L, heuristic_l1_code = NA_character_,
      heuristic_l1_category = NA_character_,
      heuristic_status = "No heuristic match", heuristic_rule = NA_character_
    ))
  }

  hits <- rules[matched, ]
  categories <- unique(hits$FoodEx2_Category)
  codes <- unique(hits$FoodEx2_Level1_Code)
  composite <- which(hits$FoodEx2_Category == "Composite dishes")

  if (length(composite)) {
    chosen <- hits[composite[1], ]
    return(tibble(
      food = food_name,
      heuristic_categories = paste(categories, collapse = " | "),
      n_heuristic_categories = length(categories),
      heuristic_l1_code = chosen$FoodEx2_Level1_Code,
      heuristic_l1_category = chosen$FoodEx2_Category,
      heuristic_status = if (length(categories) > 1)
        "Composite priority; ingredient overlaps recorded" else "Single official L1 match",
      heuristic_rule = paste0("Rule_", matched[composite[1]])
    ))
  }

  if (length(categories) == 1 && length(codes) == 1) {
    return(tibble(
      food = food_name, heuristic_categories = categories,
      n_heuristic_categories = 1L, heuristic_l1_code = codes,
      heuristic_l1_category = categories,
      heuristic_status = "Single official L1 match",
      heuristic_rule = paste0("Rule_", matched[1])
    ))
  }

  tibble(
    food = food_name,
    heuristic_categories = paste(categories, collapse = " | "),
    n_heuristic_categories = length(categories),
    heuristic_l1_code = NA_character_,
    heuristic_l1_category = NA_character_,
    heuristic_status = "Multiple L1 matches; FoodEx2 fallback",
    heuristic_rule = paste0("Rules_", paste(matched, collapse = ";"))
  )
}

heuristic_results <- map_dfr(food_names, ~ classify_food(normalize_text(.x))) %>%
  mutate(food = food_names)

foods_for_foodex2 <- heuristic_results %>%
  filter(is.na(heuristic_l1_category)) %>%
  pull(food)

# FoodEx2 API cache: successful responses are reused; failed requests can be retried.
empty_cache <- tibble(food = character(), api_status = character(), response_json = character())

load_cache <- function(path) {
  if (!file.exists(path)) return(empty_cache)
  read_csv(path, show_col_types = FALSE) %>%
    select(food, api_status, response_json) %>%
    distinct(food, .keep_all = TRUE)
}

request_foodex2 <- function(food, threshold) {
  response <- tryCatch(
    GET(
      api_url,
      query = list(
        desc = food, thld = threshold, lang = language,
        model = api_model, smartAcc = tolower(as.character(smart_accuracy))
      ),
      user_agent("R FoodEx2 L1 hybrid categorization"),
      timeout(api_timeout_seconds)
    ),
    error = function(e) e
  )

  if (inherits(response, "error")) {
    return(tibble(food, api_status = paste0("request_error: ", conditionMessage(response)),
                  response_json = NA_character_))
  }

  response_text <- content(response, as = "text", encoding = "UTF-8")
  if (http_error(response)) {
    return(tibble(food, api_status = paste0("http_", status_code(response)),
                  response_json = response_text))
  }

  parsed <- tryCatch(fromJSON(response_text, simplifyVector = FALSE),
                     error = function(e) NULL)

  tibble(food, api_status = if (is.null(parsed)) "invalid_json" else "ok",
         response_json = response_text)
}

query_foods <- function(foods, threshold, cache_file) {
  cache <- load_cache(cache_file)
  to_query <- setdiff(foods, filter(cache, api_status == "ok") %>% pull(food))

  cat("\\nFoodEx2 threshold ", threshold, ": ", length(to_query), " new requests.\\n", sep = "")

  for (i in seq_along(to_query)) {
    current_food <- to_query[i]
    cat("\\r", i, "/", length(to_query), " — ", substr(current_food, 1, 50), "          ", sep = "")
    cache <- bind_rows(filter(cache, .data$food != .env$current_food),
                       request_foodex2(current_food, threshold))
    write_csv(cache, cache_file)
    Sys.sleep(request_delay)
  }

  cache
}

empty_candidates <- tibble(
  food = character(), threshold = integer(), prediction = integer(),
  termCode = character(), termExtendedName = character(), scopeNote = character(),
  acc = double(), deprecated = integer(), detailLevel = character(), fullCode = character()
)

extract_candidates <- function(food, response_json, threshold) {
  if (is.na(response_json) || response_json == "") return(empty_candidates)

  parsed <- tryCatch(fromJSON(response_json, simplifyVector = FALSE),
                     error = function(e) NULL)
  if (is.null(parsed)) return(empty_candidates)

  candidates <- parsed$BT
  if (is.null(candidates)) candidates <- parsed$bt
  if (is.null(candidates) || !length(candidates)) return(empty_candidates)

  map_dfr(seq_along(candidates), function(i) {
    x <- candidates[[i]]
    tibble(
      food = food, threshold = as.integer(threshold), prediction = as.integer(i),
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
  if (!nrow(cache)) return(empty_candidates)
  map_dfr(seq_len(nrow(cache)), function(i) {
    if (cache$api_status[i] != "ok") return(empty_candidates)
    extract_candidates(cache$food[i], cache$response_json[i], threshold)
  })
}

# Map API Base Terms to the official Exposure Hierarchy Level 1.
term_to_l1 <- terms %>%
  filter(!is.na(expoHierarchyCode), expoHierarchyCode != "") %>%
  mutate(Level1_Hierarchy_Code = str_extract(expoHierarchyCode, "^[^.]+")) %>%
  left_join(
    select(l1_categories, Level1_Hierarchy_Code, FoodEx2_Level1_Code, FoodEx2_Category),
    by = "Level1_Hierarchy_Code"
  ) %>%
  select(termCode, FoodEx2_Level1_Code, FoodEx2_Category) %>%
  distinct(termCode, .keep_all = TRUE)

empty_scores <- tibble(
  food = character(), threshold = integer(), FoodEx2_Level1_Code = character(),
  FoodEx2_Category = character(), Mean_Accuracy = double(),
  Max_Accuracy = double(), Candidate_Count = integer()
)

score_candidates <- function(candidates) {
  if (!nrow(candidates)) return(empty_scores)

  candidates %>%
    group_by(food) %>%
    mutate(has_active = any(is.na(deprecated) | deprecated == 0)) %>%
    filter(!has_active | is.na(deprecated) | deprecated == 0) %>%
    ungroup() %>%
    filter(!is.na(FoodEx2_Level1_Code), !is.na(FoodEx2_Category), !is.na(acc)) %>%
    group_by(food, threshold, FoodEx2_Level1_Code, FoodEx2_Category) %>%
    summarise(
      Mean_Accuracy = mean(acc), Max_Accuracy = max(acc),
      Candidate_Count = n(), .groups = "drop"
    ) %>%
    group_by(food) %>%
    arrange(desc(Mean_Accuracy), desc(Max_Accuracy), desc(Candidate_Count),
            FoodEx2_Level1_Code, .by_group = TRUE) %>%
    slice(1) %>%
    ungroup()
}

if (length(foods_for_foodex2)) {
  cache40 <- query_foods(foods_for_foodex2, primary_threshold, primary_cache_file)
  candidates40 <- parse_cache(cache40, primary_threshold) %>%
    left_join(term_to_l1, by = "termCode")
  best40 <- score_candidates(candidates40)

  foods_without_l1_40 <- setdiff(foods_for_foodex2, best40$food)

  if (length(foods_without_l1_40)) {
    cache20 <- query_foods(foods_without_l1_40, fallback_threshold, fallback_cache_file)
    candidates20 <- parse_cache(cache20, fallback_threshold) %>%
      left_join(term_to_l1, by = "termCode")
    best20 <- score_candidates(candidates20)
  } else {
    best20 <- empty_scores
  }
} else {
  cache40 <- load_cache(primary_cache_file)
  best40 <- empty_scores
  best20 <- empty_scores
}

best_foodex2 <- bind_rows(best40, filter(best20, !food %in% best40$food))

# Combine heuristic and API classifications.
food_classification <- heuristic_results %>%
  left_join(
    best_foodex2 %>%
      transmute(
        food, FoodEx2_API_Threshold = threshold,
        FoodEx2_Level1_Code_API = FoodEx2_Level1_Code,
        FoodEx2_Category_API = FoodEx2_Category,
        FoodEx2_Mean_Accuracy = Mean_Accuracy
      ),
    by = "food"
  ) %>%
  mutate(
    final_l1_code = coalesce(heuristic_l1_code, FoodEx2_Level1_Code_API),
    final_category = coalesce(heuristic_l1_category, FoodEx2_Category_API),
    classification_source = case_when(
      str_detect(heuristic_status, "Composite") ~ "Heuristic composite",
      !is.na(heuristic_l1_category) & str_detect(heuristic_status, "Override") ~ "Heuristic override",
      !is.na(heuristic_l1_category) ~ "Heuristic",
      !is.na(FoodEx2_Category_API) & FoodEx2_API_Threshold == primary_threshold ~ "FoodEx2 threshold 40",
      !is.na(FoodEx2_Category_API) & FoodEx2_API_Threshold == fallback_threshold ~ "FoodEx2 threshold 20",
      TRUE ~ "Unclassified"
    )
  )

semantic_overrides <- tibble::tribble(
  ~Pattern, ~FoodEx2_Category, ~Reason, ~Needs_Review,

  # Prepared mixed dishes / complete meals
  "^baked potato with sour cream$",
  "Composite dishes", "Prepared potato dish with added topping", FALSE,
  "^baked potato with cheese sauce( bacon)?$",
  "Composite dishes", "Prepared potato dish with multiple components", FALSE,
  "^ham cheese roll$",
  "Composite dishes", "Prepared filled roll", FALSE,
  "^egg cheese sandwich$",
  "Composite dishes", "Prepared sandwich", FALSE,
  "^blueberry pancakes$",
  "Composite dishes", "Prepared pancakes with fruit", FALSE,
  "^chimichanga with beef cheese$",
  "Composite dishes", "Prepared filled tortilla dish", FALSE,
  "^fish sandwich with cheese$",
  "Composite dishes", "Prepared fish sandwich", FALSE,
  "^crispy chicken sandwich$",
  "Composite dishes", "Prepared chicken sandwich", FALSE,
  "^frijoles with cheese$",
  "Composite dishes", "Prepared bean and cheese dish", FALSE,
  "^kung pao chicken$",
  "Composite dishes", "Prepared mixed chicken dish", FALSE,
  "^chicken chow mein$",
  "Composite dishes", "Prepared mixed noodle dish", FALSE,
  "^sweet sour (pork|chicken)$",
  "Composite dishes", "Prepared sweet-and-sour meat dish", FALSE,
  "^meat ravioli canned$",
  "Composite dishes", "Prepared filled pasta dish", FALSE,

  # Meat and meat products: standalone animal products
  "^pork blade roll (raw|roasted)$",
  "Meat and meat products", "Standalone pork cut", FALSE,
  "^salt pork raw$",
  "Meat and meat products", "Standalone pork product", FALSE,
  "^honey smoked ham cooked$",
  "Meat and meat products", "Standalone ham product", FALSE,
  "^turkey taco meat cooked$",
  "Meat and meat products", "Cooked turkey meat", FALSE,
  "^emu drums cooked$",
  "Meat and meat products", "Standalone emu meat", FALSE,
  "^peppered loaf$",
  "Meat and meat products", "Likely luncheon-meat loaf; verify product identity", TRUE,

  # Fish and seafood
  "^salt mackerel$",
  "Fish and seafood", "Standalone fish product", FALSE,

  # Eggs
  "^(quail|duck) eggs?$",
  "Eggs and egg products", "Standalone bird egg", FALSE,

  # Legumes, nuts, oilseeds and spices
  "^black turtle beans raw$",
  "Legumes, nuts, oilseeds and spices", "Standalone bean product", FALSE,
  "^cranberry beans (raw|canned)$",
  "Legumes, nuts, oilseeds and spices", "Standalone bean product", FALSE,
  "^soybean curd cheese$",
  "Legumes, nuts, oilseeds and spices", "Soybean-derived tofu product", FALSE,
  "^hickorynuts dried$",
  "Legumes, nuts, oilseeds and spices", "Dried tree nuts", FALSE,
  "^studentenfutter alnatura$",
  "Legumes, nuts, oilseeds and spices", "Nut and dried-fruit trail mix", FALSE,
  "^cottonseed flour low fat$",
  "Legumes, nuts, oilseeds and spices", "Oilseed-derived flour", FALSE,

  # Vegetables: edible leaves, shoots, fungi and vegetable mixtures
  "^(sweet potato|taro) (leaves|shoots)( raw| cooked)?$",
  "Vegetables and vegetable products", "Edible leaves or shoots, not the root", FALSE,
  "^mustard spinach( raw| cooked)?$",
  "Vegetables and vegetable products", "Leafy vegetable", FALSE,
  "^spaghetti squash (raw|cooked)$",
  "Vegetables and vegetable products", "Standalone squash", FALSE,
  "^acorn squash (raw|cooked)$",
  "Vegetables and vegetable products", "Standalone squash", FALSE,
  "^peas (onions|carrots) (cooked|canned)$",
  "Vegetables and vegetable products", "Simple vegetable mixture", FALSE,
  "^tomatoes in tomato juice canned$",
  "Vegetables and vegetable products", "Canned tomato product", FALSE,
  "^jute cooked$",
  "Vegetables and vegetable products", "Cooked leafy vegetable", FALSE,
  "^lambs quarters cooked$",
  "Vegetables and vegetable products", "Cooked leafy vegetable", FALSE,
  "^pimento canned$",
  "Vegetables and vegetable products", "Canned pepper", FALSE,
  "^truffles$",
  "Vegetables and vegetable products", "Edible fungi", FALSE,
  "^cloud ear fungus dried$",
  "Vegetables and vegetable products", "Dried edible fungus", FALSE,
  "^navy bean sprouts raw$",
  "Vegetables and vegetable products", "Bean sprouts are classified as vegetables", FALSE,

  # Starchy roots and tubers
  "^prairie turnips boiled$",
  "Starchy roots or tubers and products thereof, sugar plants", "Edible root", FALSE,

  # Grains and grain-based products
  "^cornnuts$",
  "Grains and grain-based products", "Roasted corn snack", FALSE,
  "^hominy canned$",
  "Grains and grain-based products", "Processed corn grain", FALSE,
  "^vegetable macaroni dry$",
  "Grains and grain-based products", "Dry pasta product", FALSE,
  "^baked taco shell$",
  "Grains and grain-based products", "Grain-based tortilla product", FALSE,
  "^corn tostada shell$",
  "Grains and grain-based products", "Grain-based tortilla product", FALSE,
  "^ladyfingers$",
  "Sugar and similar, confectionery and water-based sweet desserts", "Sweet sponge biscuit", FALSE,

  # Fruit products
  "^fruit salad canned$",
  "Fruit and fruit products", "Canned fruit mixture", FALSE,
  "^orange marmalade$",
  "Sugar and similar, confectionery and water-based sweet desserts", "Sweet preserve", FALSE,

  # Sweet products / confectionery
  "^chocolate hazelnut spread$",
  "Sugar and similar, confectionery and water-based sweet desserts", "Sweet chocolate-nut spread", FALSE,
  "^milk chocolate$",
  "Sugar and similar, confectionery and water-based sweet desserts", "Chocolate confectionery", FALSE,
  "^m ms milk chocolate mars$",
  "Sugar and similar, confectionery and water-based sweet desserts", "Chocolate confectionery", FALSE,
  "^m ms peanut chocolate mars$",
  "Sugar and similar, confectionery and water-based sweet desserts", "Chocolate confectionery", FALSE,
  "^lemon pudding$",
  "Sugar and similar, confectionery and water-based sweet desserts", "Sweet pudding dessert", FALSE,

  # Dairy dressings are condiments, not dairy foods
  "^(blue cheese dressing( light)?|roquefort cheese dressing|buttermilk dressing light)$",
  "Seasoning, sauces and condiments", "Prepared salad dressing", FALSE,

  # Sauces, gravies, dressings, relishes and condiments
  "^(chicken gravy|turkey gravy (instant|dry)|pork gravy powder|beef gravy( instant)?|onion gravy dry|mushroom gravy|gravy dry|brown gravy (dry|instant)|cranberry orange relish|cranberry sauce sweetened|sweet sour dressing|guava sauce cooked|chili pepper sauce (red|green)|tomato chili sauce|tomato sauce with onions|spanish tomato sauce|tomato sauce with herbs cheese|tomato sauce with mushrooms|marinara pasta sauce|plum sauce|duck sauce|cheese sauce|sweet sour sauce( mcdonalds)?|tomato paste canned)$",
  "Seasoning, sauces and condiments", "Sauce, gravy, dressing or condiment product", FALSE,

  # Fats and oils
  "^(vegetable oil spread( fat free)?|margarine with yoghurt|lard vegetable oil|nutmeg butter oil|beef tallow|mutton tallow)$",
  "Animal and vegetable fats and oils and primary derivatives thereof", "Standalone fat or oil product", FALSE,

  # Meat alternatives are not conventional meat products
  "^(bacon meatless|meatless chicken|meatless chicken fried|meatless meatloaf)$",
  "Products for non-standard diets, food imitates and food supplements", "Plant-based meat analogue", FALSE,

  # Additional clear corrections found during the full output audit
  "^(lemon chicken|enchirito with cheese beef beans|egg dinner roll|nachos with cinnamon sugar|chicken sandwich with cheese|biscuit with egg steak|nachos with cheese jalapeno peppers|ham cheese sandwich|pasta with sliced franks in tomato sauce|hotcakes sausage mcdonalds|roast beef sandwich with cheese|pasta marinara and ground beef sauce)$",
  "Composite dishes", "Recognizable prepared mixed meal", FALSE,
  "^sweet gefilte fish$",
  "Fish and seafood", "Prepared fish product", FALSE,
  "^(beef flavored rice cooked|chicken flavored rice cooked|vegetable macaroni cooked|spinach egg noodles dry|egg bread toasted|egg bread|cheese bread|egg bagel)$",
  "Grains and grain-based products", "Grain-based food or pasta product", FALSE,
  "^(chocolate cream pie|warm cinnamon roll mcdonalds|cinnamon toaster pastry|peanut butter sandwich cookies|chocolate covered graham crackers)$",
  "Sugar and similar, confectionery and water-based sweet desserts", "Sweet bakery or confectionery product", FALSE,
  "^chocolate coffee beans$",
  "Sugar and similar, confectionery and water-based sweet desserts", "Chocolate-coated confectionery", FALSE,
  "^chocolate yogurt$",
  "Milk and dairy products", "Yogurt-based dairy dessert", FALSE,
  "^chocolate powder for milk$",
  "Coffee, cocoa, tea and infusions", "Cocoa-based drink powder", FALSE,
  "^(amp energy sugar free pepsi|lemon lime soda|ice tea lemon flavor nestle|cream soda)$",
  "Water and water-based beverages", "Non-alcoholic beverage", FALSE,
  "^(cranberry apple juice|pineapple orange juice|tomato vegetable juice|carrot juice)$",
  "Fruit and vegetable juices and nectars (including concentrates)", "Fruit or vegetable juice", FALSE,
  "^(safflower seed kernels dried|woca seeds dried|green soybean raw|soybean raw)$",
  "Legumes, nuts, oilseeds and spices", "Seed or soybean product", FALSE,
  "^vegetable oil$",
  "Animal and vegetable fats and oils and primary derivatives thereof", "Standalone vegetable oil", FALSE,
  "^(waxgourd cooked|mustard greens raw|tree fern cooked)$",
  "Vegetables and vegetable products", "Standalone vegetable", FALSE,
  "^corn dried$",
  "Grains and grain-based products", "Dried cereal grain", FALSE,
  "^honey mustard dressing fat free$",
  "Seasoning, sauces and condiments", "Prepared salad dressing", FALSE,
  "^pickle pimiento loaf$",
  "Meat and meat products", "Likely luncheon-meat loaf; verify product identity", TRUE,
  "^trail mix with chocolate chips$",
  "Legumes, nuts, oilseeds and spices", "Nut and dried-fruit snack mix", FALSE,

  "^beef empanada$",
  "Composite dishes", "Prepared filled pastry", FALSE,
  "^(sausage mcmuffin mcdonalds|sausage mcgriddles mcdonalds|original chicken sandwich burger king)$",
  "Composite dishes", "Prepared fast-food sandwich", FALSE,
  "^(cheese ravioli canned|cheese tortellini)$",
  "Composite dishes", "Prepared filled pasta dish", FALSE,

  # Unclassified items with clear identities
  "^guava sauce cooked$",
  "Seasoning, sauces and condiments", "Prepared fruit-based sauce", FALSE,
  "^meat extender$",
  "Products for non-standard diets, food imitates and food supplements", "Likely meat-extender ingredient; verify product identity", TRUE
)

# Apply the audited semantic corrections after the general classification.
semantic_overrides <- semantic_overrides %>%
  left_join(
    map_dfr(unique(semantic_overrides$FoodEx2_Category), get_l1),
    by = "FoodEx2_Category"
  )

semantic_matches <- map_dfr(food_classification$food, function(food_name) {
  matched <- which(map_lgl(
    semantic_overrides$Pattern,
    ~ str_detect(normalize_text(food_name), regex(.x))
  ))

  if (!length(matched)) {
    return(tibble(
      food = food_name, semantic_category = NA_character_,
      semantic_code = NA_character_, semantic_reason = NA_character_,
      semantic_review = NA
    ))
  }

  chosen <- semantic_overrides[matched[1], ]
  tibble(
    food = food_name,
    semantic_category = chosen$FoodEx2_Category,
    semantic_code = chosen$FoodEx2_Level1_Code,
    semantic_reason = chosen$Reason,
    semantic_review = chosen$Needs_Review
  )
})

food_classification <- food_classification %>%
  left_join(semantic_matches, by = "food") %>%
  mutate(
    semantic_applied = !is.na(semantic_category),
    final_category = coalesce(semantic_category, final_category),
    final_l1_code = if_else(semantic_applied, semantic_code, final_l1_code),
    classification_source = if_else(semantic_applied, "Semantic correction", classification_source),
    classification_reason = case_when(
      semantic_applied ~ semantic_reason,
      !is.na(final_category) & classification_source == "Heuristic" ~
        "One unambiguous heuristic match to official FoodEx2 L1",
      !is.na(final_category) & classification_source == "Heuristic composite" ~
        "Explicit prepared-dish pattern",
      !is.na(final_category) & str_detect(classification_source, "FoodEx2") ~
        "FoodEx2 candidates aggregated by mean accuracy within L1",
      is.na(final_category) ~ "No usable heuristic or FoodEx2 L1 classification",
      TRUE ~ NA_character_
    ),
    review_required = case_when(
      semantic_applied ~ coalesce(semantic_review, FALSE),
      classification_source == "Unclassified" ~ TRUE,
      classification_source == "FoodEx2 threshold 20" ~ TRUE,
      classification_source == "FoodEx2 threshold 40" ~
        is.na(FoodEx2_Mean_Accuracy) | FoodEx2_Mean_Accuracy < 0.50,
      TRUE ~ FALSE
    )
  ) %>%
  select(-semantic_category, -semantic_code, -semantic_reason,
         -semantic_review, -semantic_applied)

# Export the correction log and foods flagged for review.
write_csv(
  food_classification %>%
    filter(classification_source == "Semantic correction") %>%
    select(food, final_category, final_l1_code, classification_reason, review_required),
  file.path(output_dir, "foodex2_semantic_correction_log.csv")
)

write_csv(
  food_classification %>%
    filter(review_required) %>%
    select(food, final_category, final_l1_code, classification_source,
           classification_reason, FoodEx2_Mean_Accuracy, review_required),
  file.path(output_dir, "foodex2_manual_review.csv")
)

# Add classification columns to the original nutritional dataset.
classification_output <- food_classification %>%
  transmute(
    food,
    Food_Category = final_category,
    FoodEx2_L1_Code = final_l1_code,
    Classification_Source = classification_source,
    FoodEx2_Mean_Accuracy,
    Classification_Reason = classification_reason,
    Review_Required = review_required
  )

data_final <- data_clean %>%
  left_join(classification_output, by = "food")

final_output_file <- file.path(output_dir, "food_per100g_foodex2_hybrid_categories.csv")
write_csv(data_final, final_output_file)

cat("\\nClassification complete.\\n")
cat("Rows:", nrow(data_final), "\\n")
cat("Unique foods:", length(food_names), "\\n")
cat("Final category counts:\\n")
print(count(data_final, Food_Category, sort = TRUE), n = Inf)
cat("\\nSaved:", final_output_file, "\\n")
