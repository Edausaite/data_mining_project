# ============================================================
# FOODON FOOD-DESCRIPTION RETRIEVAL PIPELINE (OLS4)
# ============================================================
# Reads data/food_per100g_clean.csv ("food" column), searches FoodOn
# through the EMBL-EBI OLS4 API, caches responses, extracts multiple
# candidates and retrieves their hierarchical ancestors.
#
# OLS relevance scores are NOT probabilities. FoodOn is an ontology,
# not a trained classifier. This script does not automatically equate
# FoodOn terms with FoodEx2 Exposure Hierarchy L1 categories.
#
# Run from the project root. Internet access is required.
# No FoodOn OWL download is required for this API-based workflow.
# ============================================================

# 0. PACKAGES
packages <- c("readr", "dplyr", "stringr", "httr2",
              "jsonlite", "purrr", "tibble", "tidyr")

missing <- packages[!vapply(packages, requireNamespace,
                            logical(1), quietly = TRUE)]
if (length(missing)) install.packages(missing)
invisible(lapply(packages, library, character.only = TRUE))

# 1. SETTINGS
input_file <- file.path("data", "food_per100g_clean.csv")
output_dir <- file.path("output", "foodon")
if (!dir.exists(output_dir)) dir.create(output_dir, recursive = TRUE)
if (!file.exists(input_file)) stop("Input file not found: ", input_file)

ols_base <- "https://www.ebi.ac.uk/ols4/api"
ontology <- "foodon"
results_per_food <- 15L

# First run a pilot. After checking its output, change to FALSE.
test_mode <- TRUE
test_n <- 25L

search_delay <- 0.15
ancestor_delay <- 0.10
timeout_seconds <- 60
retrieve_ancestors <- TRUE

search_cache_file <- file.path(
  output_dir, paste0("foodon_search_cache_rows", results_per_food, ".csv")
)
ancestor_cache_file <- file.path(output_dir, "foodon_ancestor_cache.csv")

# 2. READ DATA
data_clean <- readr::read_csv(input_file, show_col_types = FALSE)
if (!"food" %in% names(data_clean)) {
  stop("The input CSV must contain a column named 'food'.")
}
data_clean <- data_clean %>%
  mutate(food = stringr::str_squish(as.character(food)))

all_foods <- data_clean %>%
  filter(!is.na(food), food != "") %>%
  distinct(food) %>%
  pull(food)

if (!length(all_foods)) stop("No non-empty food descriptions found.")

foods <- if (test_mode) head(all_foods, test_n) else all_foods
message("Unique foods in input: ", length(all_foods))
message("Foods in this run: ", length(foods),
        if (test_mode) " (PILOT MODE)" else " (FULL MODE)")

# 3. HELPERS
`%||%` <- function(x, y) {
  if (is.null(x) || length(x) == 0) y else x
}

as_text <- function(x) {
  if (is.null(x) || !length(x)) return(NA_character_)
  if (is.list(x)) x <- unlist(x, recursive = TRUE, use.names = FALSE)
  if (!length(x)) return(NA_character_)
  paste(as.character(x), collapse = " | ")
}

as_num <- function(x) {
  if (is.null(x) || !length(x)) return(NA_real_)
  suppressWarnings(as.numeric(x[[1]]))
}

get_terms <- function(x) {
  z <- x[["_embedded"]][["terms"]]
  if (is.null(z)) z <- x[["terms"]]
  if (is.null(z)) z <- x[["response"]][["docs"]]
  z %||% list()
}

# Common JSON request wrapper with retries.
get_json <- function(url, query = list()) {
  ans <- tryCatch(
    httr2::request(url) %>%
      httr2::req_url_query(!!!query) %>%
      httr2::req_headers(Accept = "application/json") %>%
      httr2::req_user_agent("R FoodOn categorization workflow") %>%
      httr2::req_timeout(timeout_seconds) %>%
      httr2::req_retry(max_tries = 3) %>%
      httr2::req_perform(),
    error = function(e) e
  )
  if (inherits(ans, "error")) {
    return(list(ok = FALSE, status = NA_integer_,
                body = NA_character_, json = NULL,
                error = conditionMessage(ans)))
  }
  status <- httr2::resp_status(ans)
  body <- httr2::resp_body_string(ans)
  if (status < 200 || status >= 300) {
    return(list(ok = FALSE, status = status, body = body,
                json = NULL, error = paste("HTTP", status)))
  }
  parsed <- tryCatch(
    jsonlite::fromJSON(body, simplifyVector = FALSE),
    error = function(e) NULL
  )
  if (is.null(parsed)) {
    return(list(ok = FALSE, status = status, body = body,
                json = NULL, error = "Invalid JSON response"))
  }
  list(ok = TRUE, status = status, body = body,
       json = parsed, error = NA_character_)
}

# 4. LOAD/INITIALIZE SEARCH CACHE
if (file.exists(search_cache_file)) {
  search_cache <- readr::read_csv(search_cache_file, show_col_types = FALSE)
} else {
  search_cache <- tibble(
    food = character(), api_status = character(),
    http_status = integer(), response_json = character(),
    error_message = character()
  )
}

required <- c("food", "api_status", "http_status",
              "response_json", "error_message")
if (!all(required %in% names(search_cache))) {
  stop("Search cache schema is unexpected. Rename/delete: ",
       search_cache_file)
}

done <- search_cache %>%
  filter(api_status == "ok") %>%
  distinct(food) %>% pull(food)
todo <- setdiff(foods, done)
message("Cached successful searches: ", length(intersect(foods, done)))
message("Searches to perform: ", length(todo))

# 5. SEARCH FOODON
search_one_food <- function(food) {
  z <- get_json(
    paste0(ols_base, "/search"),
    query = list(
      q = food,
      ontology = ontology,
      type = "class",
      queryFields = "label,synonym",
      fieldList = paste(
        c("iri", "label", "short_form", "obo_id", "ontology_name",
          "ontology_prefix", "description", "synonym", "type"),
        collapse = ","
      ),
      rows = results_per_food,
      start = 0,
      obsoletes = "false"
    )
  )
  tibble(
    food = food,
    api_status = if (z$ok) "ok" else "error",
    http_status = as.integer(z$status),
    response_json = z$body,
    error_message = z$error
  )
}

if (length(todo)) {
  for (i in seq_along(todo)) {
    f <- todo[[i]]
    cat(sprintf("\rOLS search %d/%d: %s",
                i, length(todo), substr(f, 1, 60)))
    one <- search_one_food(f)
    search_cache <- search_cache %>%
      filter(food != f) %>%
      bind_rows(one)
    # Checkpoint after every request.
    readr::write_csv(search_cache, search_cache_file)
    Sys.sleep(search_delay)
  }
  cat("\n")
}

search_current <- search_cache %>% filter(food %in% foods)

# 6. EXTRACT ALL SEARCH CANDIDATES
extract_candidates <- function(food, response_json) {
  if (is.na(response_json) || !nzchar(response_json)) return(tibble())
  x <- tryCatch(jsonlite::fromJSON(response_json, simplifyVector = FALSE),
                error = function(e) NULL)
  if (is.null(x)) return(tibble())
  docs <- x[["response"]][["docs"]]
  if (is.null(docs) || !length(docs)) return(tibble())

  purrr::map_dfr(seq_along(docs), function(i) {
    d <- docs[[i]]
    tibble(
      food = food,
      rank = as.integer(i),
      search_score = as_num(d[["score"]]),
      FoodOn_Label = as_text(d[["label"]]),
      FoodOn_IRI = as_text(d[["iri"]]),
      FoodOn_ID = as_text(d[["obo_id"]]),
      FoodOn_Short_ID = as_text(d[["short_form"]]),
      Ontology = as_text(d[["ontology_name"]]),
      Ontology_Prefix = as_text(d[["ontology_prefix"]]),
      Description = as_text(d[["description"]]),
      Synonyms = as_text(d[["synonym"]]),
      Term_Type = as_text(d[["type"]])
    )
  })
}

candidate_list <- lapply(seq_len(nrow(search_current)), function(i) {
  r <- search_current[i, ]
  if (r$api_status != "ok") return(tibble())
  extract_candidates(r$food, r$response_json)
})

all_candidates <- bind_rows(candidate_list) %>%
  arrange(food, rank)

readr::write_csv(
  all_candidates,
  file.path(output_dir, "foodon_all_candidates.csv")
)

if (!nrow(all_candidates)) {
  readr::write_csv(
    search_current,
    file.path(output_dir, "foodon_search_status.csv")
  )
  stop("No candidates extracted. Inspect foodon_search_cache and status CSV.")
}

# Top lexical search result for each food (not a verified class).
best_matches <- all_candidates %>%
  group_by(food) %>%
  arrange(rank, .by_group = TRUE) %>%
  slice(1) %>%
  ungroup()

readr::write_csv(
  best_matches,
  file.path(output_dir, "foodon_best_search_matches.csv")
)

# 7. RETRIEVE HIERARCHICAL ANCESTORS FOR UNIQUE CANDIDATE TERMS
# OLS documents /api/ontologies/{ontology}/ancestors?id={IRI}.
if (retrieve_ancestors) {

  if (file.exists(ancestor_cache_file)) {
    ancestor_cache <- readr::read_csv(
      ancestor_cache_file, show_col_types = FALSE
    )
  } else {
    ancestor_cache <- tibble(
      FoodOn_IRI = character(), ancestor_status = character(),
      response_json = character(), error_message = character()
    )
  }

  iris <- all_candidates %>%
    filter(!is.na(FoodOn_IRI), FoodOn_IRI != "") %>%
    distinct(FoodOn_IRI) %>% pull(FoodOn_IRI)

  cached_iris <- ancestor_cache %>%
    filter(ancestor_status == "ok") %>%
    distinct(FoodOn_IRI) %>% pull(FoodOn_IRI)

  iris_todo <- setdiff(iris, cached_iris)
  message("Unique candidate terms: ", length(iris))
  message("Ancestor requests remaining: ", length(iris_todo))

  get_ancestors <- function(iri) {
    z <- get_json(
      paste0(ols_base, "/ontologies/", ontology, "/ancestors"),
      query = list(id = iri, size = 500)
    )
    tibble(
      FoodOn_IRI = iri,
      ancestor_status = if (z$ok) "ok" else "error",
      response_json = z$body,
      error_message = z$error
    )
  }

  if (length(iris_todo)) {
    for (i in seq_along(iris_todo)) {
      iri <- iris_todo[[i]]
      cat(sprintf("\rAncestor retrieval %d/%d",
                  i, length(iris_todo)))
      one <- get_ancestors(iri)
      ancestor_cache <- ancestor_cache %>%
        filter(FoodOn_IRI != iri) %>%
        bind_rows(one)
      readr::write_csv(ancestor_cache, ancestor_cache_file)
      Sys.sleep(ancestor_delay)
    }
    cat("\n")
  }

  ancestor_current <- ancestor_cache %>% filter(FoodOn_IRI %in% iris)

  extract_ancestors <- function(iri, response_json) {
    if (is.na(response_json) || !nzchar(response_json)) return(tibble())
    x <- tryCatch(jsonlite::fromJSON(response_json, simplifyVector = FALSE),
                  error = function(e) NULL)
    if (is.null(x)) return(tibble())
    terms <- get_terms(x)
    if (!length(terms)) return(tibble())

    purrr::map_dfr(seq_along(terms), function(j) {
      a <- terms[[j]]
      tibble(
        FoodOn_IRI = iri,
        ancestor_rank = as.integer(j),
        Ancestor_Label = as_text(a[["label"]]),
        Ancestor_IRI = as_text(a[["iri"]]),
        Ancestor_ID = as_text(a[["obo_id"]]),
        Ancestor_Short_ID = as_text(a[["short_form"]]),
        Ancestor_Description = as_text(a[["description"]])
      )
    })
  }

  ancestor_list <- lapply(seq_len(nrow(ancestor_current)), function(i) {
    r <- ancestor_current[i, ]
    if (r$ancestor_status != "ok") return(tibble())
    extract_ancestors(r$FoodOn_IRI, r$response_json)
  })

  all_ancestors <- bind_rows(ancestor_list)

  readr::write_csv(
    all_ancestors,
    file.path(output_dir, "foodon_candidate_ancestors.csv")
  )

  ancestor_summary <- all_ancestors %>%
    group_by(FoodOn_IRI) %>%
    summarise(
      Ancestor_Labels = paste(unique(na.omit(Ancestor_Label)),
                              collapse = " | "),
      Ancestor_IDs = paste(unique(na.omit(Ancestor_ID)),
                           collapse = " | "),
      .groups = "drop"
    )

  candidates_with_ancestors <- all_candidates %>%
    left_join(ancestor_summary, by = "FoodOn_IRI")

  readr::write_csv(
    candidates_with_ancestors,
    file.path(output_dir, "foodon_candidates_with_ancestors.csv")
  )
}

# 8. FOOD-LEVEL SUMMARY
food_summary <- tibble(food = foods) %>%
  left_join(
    all_candidates %>%
      group_by(food) %>%
      summarise(
        Candidate_Count = n(),
        Unique_FoodOn_Terms = n_distinct(FoodOn_IRI),
        Best_Match = first(FoodOn_Label),
        Best_Match_ID = first(FoodOn_ID),
        Best_Match_Score = first(search_score),
        .groups = "drop"
      ),
    by = "food"
  ) %>%
  mutate(
    Candidate_Count = tidyr::replace_na(Candidate_Count, 0L),
    Unique_FoodOn_Terms = tidyr::replace_na(Unique_FoodOn_Terms, 0L),
    Review_Required = Candidate_Count == 0
  )

readr::write_csv(
  food_summary,
  file.path(output_dir, "foodon_food_summary.csv")
)

# 9. MERGE TOP MATCH INTO ORIGINAL DATA
data_with_foodon <- data_clean %>%
  left_join(
    best_matches %>%
      select(food, FoodOn_Label, FoodOn_ID, FoodOn_IRI,
             search_score, Description, Synonyms),
    by = "food"
  )

readr::write_csv(
  data_with_foodon,
  file.path(output_dir, "food_per100g_with_foodon_matches.csv")
)

# 10. STATUS AND UNMATCHED FOODS
readr::write_csv(
  search_current %>%
    select(food, api_status, http_status, error_message),
  file.path(output_dir, "foodon_search_status.csv")
)

unmatched <- tibble(food = foods) %>%
  anti_join(all_candidates %>% distinct(food), by = "food")

readr::write_csv(
  unmatched,
  file.path(output_dir, "foodon_unmatched_foods.csv")
)

# 11. SUMMARY
cat("\n================ FOODON SUMMARY ================\n")
cat("Rows in original data: ", nrow(data_clean), "\n", sep = "")
cat("Unique foods in full input: ", length(all_foods), "\n", sep = "")
cat("Foods queried this run: ", length(foods), "\n", sep = "")
cat("Foods with candidates: ", n_distinct(all_candidates$food), "\n", sep = "")
cat("Foods without candidates: ", nrow(unmatched), "\n", sep = "")
cat("Candidate rows: ", nrow(all_candidates), "\n", sep = "")
cat("Unique FoodOn terms: ", n_distinct(all_candidates$FoodOn_IRI), "\n", sep = "")
cat("Output directory: ", output_dir, "\n", sep = "")

cat("\nTop matches:\n")
print(
  best_matches %>%
    select(food, FoodOn_Label, FoodOn_ID, search_score) %>%
    head(25)
)

if (test_mode) {
  cat(
    "\nPILOT MODE IS ON. Inspect the CSV files, then set test_mode <- FALSE ",
    "to query the full dataset.\n",
    sep = ""
  )
}

cat(
  "\nReminder: search_score is a search relevance score, not a probability.\n",
  "A FoodOn-to-FoodEx2 L1 crosswalk still needs to be validated separately.\n",
  sep = ""
)
