# app.R
# Molecule Availability Checker – FINAL (FIXED)
# - Tab 1: Check URLs (matches only shown)
# - Tab 2: Online Search with Brave API (env var BRAVE_API_KEY)
#
# Required packages:
# install.packages(c("shiny","dplyr","stringr","readr","httr","rvest","xml2","pdftools","purrr","tibble","DT","jsonlite"))
# Optional (for JS-heavy pages):
# install.packages("chromote")

library(shiny)
library(dplyr)
library(stringr)
library(readr)
library(httr)
library(rvest)
library(xml2)
library(pdftools)
library(purrr)
library(tibble)
library(DT)
library(jsonlite)

`%||%` <- function(a, b) if (!is.null(a) && length(a) > 0) a else b
HAS_CHROMOTE <- requireNamespace("chromote", quietly = TRUE)

# ---------------------------
# Safe empty schemas (prevents 'found' not found)
# ---------------------------
empty_results <- function() {
  tibble(
    molecule = character(),
    url = character(),
    fetch_mode = character(),
    http_status = integer(),
    content_type = character(),
    fetch_note = character(),
    fetched_ok = logical(),
    found = logical(),
    match_type = character(),
    matched_term = character(),
    snippet = character()
  )
}

empty_search_results <- function() {
  tibble(
    molecule = character(),
    query = character(),
    result_rank = integer(),
    url = character(),
    fetch_mode = character(),
    fetched_ok = logical(),
    found = logical(),
    match_type = character(),
    matched_term = character(),
    snippet = character(),
    fetch_note = character()
  )
}

# ---------------------------
# Key handling (Brave API)
# ---------------------------
get_brave_key <- function() {
  key <- Sys.getenv("BRAVE_API_KEY")
  if (is.na(key) || key == "") {
    stop("BRAVE_API_KEY not found in environment. Set it via .Renviron or server env vars.")
  }
  key
}

# ---------------------------
# Normalization helpers
# ---------------------------
normalize_api <- function(x) {
  x <- tolower(x)
  x <- str_replace_all(x, "[\u0131]", "i") # Turkish dotless ı -> i
  x <- str_squish(x)
  x <- str_replace_all(x, "[^a-z0-9\\s\\-\\+\\,\\.\\/]", " ")
  x <- str_squish(x)
  
  salt_words <- c(
    "hydrochloride","hcl","sodium","potassium","calcium","magnesium",
    "phosphate","sulfate","sulphate","chloride","acetate","bitartrate",
    "mesylate","maleate","citrate","succinate","tartrate","hydrate",
    "dihydrate","trihydrate","tetrahydrate","hexahydrate","monohydrate",
    "disodium","dipotassium","trisodium"
  )
  pattern <- paste0("\\b(", paste(salt_words, collapse = "|"), ")\\b")
  x <- str_replace_all(x, pattern, " ")
  x <- str_squish(x)
  x
}

make_candidates <- function(mol) {
  mol_raw <- str_squish(mol)
  mol_norm <- normalize_api(mol_raw)
  unique(c(mol_raw, tolower(mol_raw), mol_norm))
}

extract_snippet <- function(text, needle, window = 100) {
  loc <- str_locate(text, fixed(needle, ignore_case = TRUE))
  if (is.na(loc[1, 1])) return(NA_character_)
  start <- max(1, loc[1, 1] - window)
  end <- min(nchar(text), loc[1, 2] + window)
  str_sub(text, start, end)
}

check_molecule_in_text <- function(molecule, text, use_normalization = TRUE) {
  cands <- make_candidates(molecule)
  
  hit_raw <- cands[map_lgl(cands, ~ str_detect(text, fixed(.x, ignore_case = TRUE)))]
  if (length(hit_raw) > 0) {
    needle <- hit_raw[1]
    return(list(
      found = TRUE, match_type = "raw",
      matched_term = needle,
      snippet = extract_snippet(text, needle)
    ))
  }
  
  if (isTRUE(use_normalization)) {
    text_norm <- normalize_api(text)
    cand_norm <- unique(normalize_api(cands))
    hit_norm <- cand_norm[map_lgl(cand_norm, ~ str_detect(text_norm, fixed(.x, ignore_case = TRUE)))]
    if (length(hit_norm) > 0) {
      return(list(
        found = TRUE, match_type = "normalized",
        matched_term = hit_norm[1],
        snippet = NA_character_
      ))
    }
  }
  
  list(found = FALSE, match_type = NA_character_, matched_term = NA_character_, snippet = NA_character_)
}

# ---------------------------
# Fetching & extraction (HTML / PDF / JS fallback)
# ---------------------------
fetch_url_text_basic <- function(url, timeout_sec = 20, user_agent_str = "molecule-checker/1.0") {
  resp <- httr::GET(
    url,
    httr::user_agent(user_agent_str),
    httr::timeout(timeout_sec),
    httr::add_headers(`Accept` = "text/html,application/pdf;q=0.9,*/*;q=0.8")
  )
  
  status <- httr::status_code(resp)
  ct <- httr::headers(resp)[["content-type"]] %||% ""
  body_raw <- httr::content(resp, as = "raw")
  
  is_pdf <- str_detect(tolower(url), "\\.pdf($|\\?)") || str_detect(tolower(ct), "application/pdf")
  
  if (is_pdf) {
    tf <- tempfile(fileext = ".pdf")
    writeBin(body_raw, tf)
    txt <- pdftools::pdf_text(tf)
    text_all <- paste(txt, collapse = "\n")
    text_all <- str_replace_all(text_all, "\\s+", " ")
    return(list(ok = TRUE, mode = "pdf", http_status = status, content_type = ct, text = text_all, note = NA_character_))
  }
  
  html <- httr::content(resp, as = "text", encoding = "UTF-8")
  
  if (status >= 400 || nchar(str_squish(html)) == 0) {
    return(list(ok = FALSE, mode = "html", http_status = status, content_type = ct, text = NA_character_,
                note = paste("HTTP issue or empty body:", status)))
  }
  
  doc <- tryCatch(read_html(html), error = function(e) NULL)
  if (is.null(doc)) {
    return(list(ok = FALSE, mode = "html", http_status = status, content_type = ct, text = NA_character_,
                note = "Failed to parse HTML"))
  }
  
  text_all <- doc %>% html_elements("body") %>% html_text2()
  text_all <- str_replace_all(text_all, "\\s+", " ")
  list(ok = TRUE, mode = "html", http_status = status, content_type = ct, text = text_all, note = NA_character_)
}

fetch_url_text_js <- function(url, timeout_sec = 25) {
  if (!HAS_CHROMOTE) {
    return(list(ok = FALSE, mode = "js", http_status = NA_integer_, content_type = NA_character_,
                text = NA_character_, note = "chromote not installed"))
  }
  
  b <- chromote::ChromoteSession$new()
  on.exit(try(b$close(), silent = TRUE), add = TRUE)
  
  tryCatch({
    b$Page$navigate(url = url)
    b$Page$loadEventFired(timeout = timeout_sec * 1000)
    
    res <- b$Runtime$evaluate(
      expression = "document.body ? document.body.innerText : ''",
      returnByValue = TRUE
    )
    
    text_all <- res$result$value %||% ""
    text_all <- str_replace_all(text_all, "\\s+", " ")
    
    if (nchar(str_squish(text_all)) < 80) {
      return(list(ok = FALSE, mode = "js", http_status = NA_integer_, content_type = NA_character_,
                  text = NA_character_, note = "JS rendered too little text (maybe blocked/login)"))
    }
    
    list(ok = TRUE, mode = "js", http_status = NA_integer_, content_type = NA_character_,
         text = text_all, note = NA_character_)
  }, error = function(e) {
    list(ok = FALSE, mode = "js", http_status = NA_integer_, content_type = NA_character_,
         text = NA_character_, note = paste("JS render error:", conditionMessage(e)))
  })
}

fetch_url_text_robust <- function(url, timeout_sec = 20, try_js = TRUE) {
  basic <- tryCatch(fetch_url_text_basic(url, timeout_sec = timeout_sec), error = function(e) {
    list(ok = FALSE, mode = "basic", http_status = NA_integer_, content_type = NA_character_,
         text = NA_character_, note = paste("basic fetch error:", conditionMessage(e)))
  })
  
  if (isTRUE(basic$ok) && identical(basic$mode, "pdf")) return(basic)
  if (isTRUE(basic$ok) && identical(basic$mode, "html") && nchar(str_squish(basic$text)) >= 200) return(basic)
  
  if (isTRUE(try_js)) {
    js <- fetch_url_text_js(url, timeout_sec = max(25, timeout_sec))
    if (isTRUE(js$ok)) return(js)
    basic$note <- paste("Likely JS-heavy/blocked. JS fallback failed:", js$note %||% "unknown")
    return(basic)
  }
  
  basic$note <- basic$note %||% "Likely JS-heavy/blocked."
  basic
}

# ---------------------------
# Brave Search API
# ---------------------------
brave_web_search <- function(query, count = 5, offset = 0, safesearch = "moderate", timeout_sec = 25) {
  api_key <- get_brave_key()
  
  resp <- httr::GET(
    "https://api.search.brave.com/res/v1/web/search",
    query = list(
      q = query,
      count = count,
      offset = offset,
      safesearch = safesearch
    ),
    httr::add_headers(
      "X-Subscription-Token" = api_key,
      "Accept" = "application/json"
    ),
    httr::user_agent("molecule-checker/1.0"),
    httr::timeout(timeout_sec)
  )
  
  httr::stop_for_status(resp)
  
  txt <- httr::content(resp, as = "text", encoding = "UTF-8")
  obj <- jsonlite::fromJSON(txt)
  
  links <- character(0)
  if (!is.null(obj$web$results) && nrow(obj$web$results) > 0) {
    links <- obj$web$results$url
  }
  
  unique(links[!is.na(links) & links != ""])
}

# ---------------------------
# Parsing
# ---------------------------
parse_molecules <- function(text_input, file_input) {
  mols <- character(0)
  
  if (!is.null(file_input)) {
    df <- readr::read_csv(file_input$datapath, show_col_types = FALSE)
    if ("molecule" %in% names(df)) mols <- c(mols, df$molecule)
  }
  
  txt <- str_split(text_input %||% "", "\n")[[1]]
  txt <- txt[txt != ""]
  mols <- c(mols, txt)
  
  mols <- unique(str_squish(mols))
  mols[mols != ""]
}

parse_lines_unique <- function(x) {
  v <- str_split(x %||% "", "\n")[[1]] %>% str_squish()
  unique(v[v != ""])
}

# ---------------------------
# UI
# ---------------------------
ui <- fluidPage(
  titlePanel("Molecule Availability Checker (URLs + Brave Search)"),
  tabsetPanel(
    tabPanel("Check URLs (matches only)",
             sidebarLayout(
               sidebarPanel(
                 tags$h4("Molecules"),
                 textAreaInput("mols_text", "Type molecules (one per line):", rows = 8),
                 fileInput("csv", "Or upload CSV (column: molecule)", accept = c(".csv")),
                 tags$hr(),
                 tags$h4("URLs"),
                 textAreaInput("urls", "URLs (one per line):", rows = 7),
                 checkboxInput("use_normalization", "Use salt/form normalization", value = TRUE),
                 checkboxInput("try_js", "Try JS-render fallback (chromote)", value = TRUE),
                 numericInput("timeout", "Fetch timeout (seconds)", value = 20, min = 5, max = 120),
                 actionButton("run", "Run URL check", class = "btn-primary"),
                 tags$hr(),
                 helpText("This tab displays ONLY matches (found == TRUE)."),
                 downloadButton("download_results", "Download matches CSV")
               ),
               mainPanel(
                 DTOutput("tbl"),
                 tags$hr(),
                 verbatimTextOutput("status_box")
               )
             )
    ),
    tabPanel("Online Search (Brave API)",
             sidebarLayout(
               sidebarPanel(
                 tags$h4("Molecules"),
                 textAreaInput("mols_text_search", "Type molecules (one per line):", rows = 8),
                 fileInput("csv_search", "Or upload CSV (column: molecule)", accept = c(".csv")),
                 tags$hr(),
                 tags$h4("Brave API key"),
                 helpText("Key is read from environment variable: BRAVE_API_KEY"),
                 verbatimTextOutput("brave_status"),
                 tags$hr(),
                 numericInput("top_n_results", "Top results per molecule", value = 5, min = 1, max = 20),
                 textInput("query_template", "Query template ({mol} placeholder):",
                           value = '{mol} ("active substance" OR "active ingredient" OR API) (pdf OR catalog OR products)'),
                 checkboxInput("use_normalization_search", "Use salt/form normalization", value = TRUE),
                 checkboxInput("try_js_search", "Try JS-render fallback (chromote)", value = TRUE),
                 numericInput("timeout_search", "Fetch timeout (seconds)", value = 20, min = 5, max = 120),
                 actionButton("run_search", "Search & check", class = "btn-primary"),
                 tags$hr(),
                 downloadButton("download_search_results", "Download search results CSV")
               ),
               mainPanel(
                 DTOutput("tbl_search"),
                 tags$hr(),
                 verbatimTextOutput("status_box_search")
               )
             )
    )
  )
)

# ---------------------------
# Server
# ---------------------------
server <- function(input, output, session) {
  
  results_rv <- reactiveVal(empty_results())
  status_rv <- reactiveVal("Enter molecules + URLs, then click Run.")
  
  results_search_rv <- reactiveVal(empty_search_results())
  status_search_rv <- reactiveVal("Enter molecules, then click Search & check.")
  
  output$brave_status <- renderText({
    key_present <- Sys.getenv("BRAVE_API_KEY") != ""
    paste("BRAVE_API_KEY detected:", if (key_present) "YES" else "NO")
  })
  
  # URL tab
  observeEvent(input$run, {
    mols <- parse_molecules(input$mols_text, input$csv)
    urls <- parse_lines_unique(input$urls)
    
    if (length(mols) == 0) {
      status_rv("ERROR: Enter molecules or upload a CSV with a 'molecule' column.")
      results_rv(empty_results())
      return()
    }
    if (length(urls) == 0) {
      status_rv("ERROR: Provide at least one URL.")
      results_rv(empty_results())
      return()
    }
    
    status_rv("Running URL check...")
    withProgress(message = "Fetching URLs & checking...", value = 0, {
      url_texts <- list()
      url_meta <- list()
      
      for (i in seq_along(urls)) {
        incProgress(1 / length(urls), detail = paste("Fetching:", urls[i]))
        res <- fetch_url_text_robust(urls[i], timeout_sec = input$timeout, try_js = input$try_js)
        url_texts[[urls[i]]] <- res$text
        url_meta[[urls[i]]] <- res
      }
      
      out <- purrr::cross_df(list(molecule = mols, url = urls)) %>%
        mutate(
          fetch_mode  = map_chr(url, ~ url_meta[[.x]]$mode %||% NA_character_),
          http_status = map_int(url, ~ url_meta[[.x]]$http_status %||% NA_integer_),
          content_type= map_chr(url, ~ url_meta[[.x]]$content_type %||% NA_character_),
          fetch_note  = map_chr(url, ~ url_meta[[.x]]$note %||% NA_character_),
          fetched_ok  = !is.na(map_chr(url, ~ url_texts[[.x]])),
          found       = FALSE,
          match_type  = NA_character_,
          matched_term= NA_character_,
          snippet     = NA_character_
        )
      
      for (r in seq_len(nrow(out))) {
        txt <- url_texts[[out$url[r]]]
        if (is.na(txt)) next
        hit <- check_molecule_in_text(out$molecule[r], txt, use_normalization = input$use_normalization)
        out$found[r] <- hit$found
        out$match_type[r] <- hit$match_type
        out$matched_term[r] <- hit$matched_term
        out$snippet[r] <- hit$snippet
      }
      
      results_rv(out)
      status_rv(paste0("Done. Total checks: ", nrow(out),
                       " | Matches: ", sum(out$found %in% TRUE, na.rm = TRUE)))
    })
  })
  
  output$tbl <- renderDT({
    df <- results_rv()
    if (!"found" %in% names(df)) df <- empty_results()
    df_match <- df %>% filter(found %in% TRUE)
    if (nrow(df_match) == 0) {
      df_match <- tibble(Message = "No matches yet. Enter inputs and click Run.")
    }
    datatable(df_match, options = list(pageLength = 25, scrollX = TRUE), rownames = FALSE)
  })
  
  output$status_box <- renderText(status_rv())
  
  output$download_results <- downloadHandler(
    filename = function() paste0("url_check_matches_", Sys.Date(), ".csv"),
    content = function(file) {
      df <- results_rv()
      if (!"found" %in% names(df)) df <- empty_results()
      readr::write_csv(df %>% filter(found %in% TRUE), file)
    }
  )
  
  # Search tab
  observeEvent(input$run_search, {
    mols <- parse_molecules(input$mols_text_search, input$csv_search)
    
    if (length(mols) == 0) {
      status_search_rv("ERROR: Enter molecules or upload a CSV with a 'molecule' column.")
      results_search_rv(empty_search_results())
      return()
    }
    
    if (Sys.getenv("BRAVE_API_KEY") == "") {
      status_search_rv("ERROR: BRAVE_API_KEY not found in environment.")
      results_search_rv(empty_search_results())
      return()
    }
    
    status_search_rv("Running Brave search...")
    withProgress(message = "Searching web & checking results...", value = 0, {
      all_rows <- list()
      
      for (i in seq_along(mols)) {
        incProgress(1 / length(mols), detail = paste("Searching:", mols[i]))
        q <- str_replace_all(input$query_template, fixed("{mol}"), mols[i])
        
        links <- tryCatch(
          brave_web_search(q, count = input$top_n_results, timeout_sec = input$timeout_search),
          error = function(e) character(0)
        )
        
        if (length(links) == 0) {
          all_rows[[length(all_rows) + 1]] <- tibble(
            molecule = mols[i], query = q, result_rank = NA_integer_,
            url = NA_character_, fetch_mode = NA_character_, fetched_ok = FALSE,
            found = FALSE, match_type = NA_character_, matched_term = NA_character_,
            snippet = NA_character_, fetch_note = "No search results returned (or API error)."
          )
          next
        }
        
        for (k in seq_along(links)) {
          u <- links[k]
          res <- fetch_url_text_robust(u, timeout_sec = input$timeout_search, try_js = input$try_js_search)
          txt <- res$text
          
          if (!is.na(txt)) {
            hit <- check_molecule_in_text(mols[i], txt, use_normalization = input$use_normalization_search)
          } else {
            hit <- list(found = FALSE, match_type = NA_character_, matched_term = NA_character_, snippet = NA_character_)
          }
          
          all_rows[[length(all_rows) + 1]] <- tibble(
            molecule = mols[i],
            query = q,
            result_rank = k,
            url = u,
            fetch_mode = res$mode %||% NA_character_,
            fetched_ok = !is.na(txt),
            found = hit$found,
            match_type = hit$match_type,
            matched_term = hit$matched_term,
            snippet = hit$snippet,
            fetch_note = res$note %||% NA_character_
          )
        }
      }
      
      out <- bind_rows(all_rows)
      results_search_rv(out)
      status_search_rv(paste0("Done. Rows: ", nrow(out),
                              " | Matches: ", sum(out$found %in% TRUE, na.rm = TRUE)))
    })
  })
  
  output$tbl_search <- renderDT({
    datatable(results_search_rv(), options = list(pageLength = 25, scrollX = TRUE), rownames = FALSE)
  })
  
  output$status_box_search <- renderText(status_search_rv())
  
  output$download_search_results <- downloadHandler(
    filename = function() paste0("brave_search_check_", Sys.Date(), ".csv"),
    content = function(file) readr::write_csv(results_search_rv(), file)
  )
}

shinyApp(ui, server)
