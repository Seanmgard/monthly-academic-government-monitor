# CRAN packages ------------------------------------------------------------

# Only install missing CRAN packages. No separate installation script.
packages <- c(
  "dplyr",
  "tidyr",
  "purrr",
  "stringr",
  "readr",
  "readxl",
  "httr",
  "jsonlite",
  "digest",
  "xml2",
  "openxlsx"
)
minimum_versions <- c(
  dplyr = "1.1.1",
  tidyr = "1.3.0",
  purrr = "1.0.0",
  readr = "2.0.0",
  stringr = "1.5.0"
)
missing_packages <- function() {
  installed <- rownames(installed.packages())
  current <- intersect(names(minimum_versions), installed)
  outdated <- vapply(
    current,
    function(pkg) packageVersion(pkg) < minimum_versions[[pkg]],
    logical(1)
  )
  c(setdiff(packages, installed), current[outdated])
}
needed <- missing_packages()
if (length(needed)) {
  # On Windows, use the matching CRAN binaries for the R 4.2 series.
  if (.Platform$OS.type == "windows" && getRversion() < "4.3.0") {
    install.packages(needed, repos = "https://cloud.r-project.org", type = "binary")
  } else {
    install.packages(needed, repos = "https://cloud.r-project.org")
  }
  if (length(missing_packages())) {
    stop(
      "Install or update these CRAN packages and restart RStudio: ",
      paste(missing_packages(), collapse = ", ")
    )
  }
}

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(purrr)
  library(stringr)
  library(readr)
  library(httr)
  library(xml2)
  library(openxlsx)
})

# Monthly refresh and saved records ----------------------------------------

# One portable example is included. Each live month is cached locally for reruns.
resolve_month <- function(report_month) {
  if (identical(report_month, "latest")) {
    return(shift(ym(Sys.Date()), -1L))
  }
  stopif(
    !is.character(report_month) ||
      length(report_month) != 1L ||
      is.na(report_month) ||
      !str_detect(report_month, "^[0-9]{4}-(0[1-9]|1[0-2])$"),
    'Use "YYYY-MM" or "latest" for report_month.'
  )
  report_month
}

cache_home <- "cache"

get_records <- function(end, refresh) {
  stopif(
    !is.logical(refresh) || length(refresh) != 1L || is.na(refresh),
    "Set refresh to TRUE or FALSE."
  )
  example <- "snapshot/2026-11/source_tables.rds"
  saved <- file.path("cache", "months", paste0(end, ".rds"))
  inputs <- get_inputs()
  # Keep mention rules separate so changing them never invalidates other sources.
  rules <- inputs$mentions
  inputs$mentions <- NULL
  available <- c(
    list.files("cache/months", pattern = "^[0-9]{4}-[0-9]{2}[.]rds$", full.names = TRUE),
    example
  )
  dates <- if_else(available == example, "2026-11", substr(basename(available), 1, 7))
  prior <- tibble(path = available, month = dates) |>
    filter(file.exists(path), month <= end, month >= shift(end, -33L)) |>
    arrange(desc(month)) |>
    slice_head(n = 1)

  seed <- NULL
  if (nrow(prior) && !refresh) {
    if (prior$path == example) {
      checksum <- readLines(file.path(dirname(example), "SHA256"), n = 1L)
      stopif(
        !identical(sha(example), checksum),
        "The included source file is incomplete. Download the full project."
      )
    }
    seed <- readRDS(prior$path)
    stopif(!identical(seed$end, prior$month), "Incorrect month in ", prior$path)
    # S10 classifications only use saved award titles. Apply edits offline.
    seed$cfg$tech <- inputs$tech
    seed$cfg$mfr <- inputs$mfr
    # Keep older caches usable if the compiled searches are unchanged.
    seed$cfg$panel <- select(seed$cfg$panel, any_of(names(inputs$panel)))
    if (!same_definitions(seed$cfg, inputs)) {
      message("Search or classification rules changed. Rebuilding the panel.")
      seed <- NULL
    }
  }
  if (!refresh && !is.null(seed) && identical(end, seed$end)) {
    message("Using saved ", end, " records from ", prior$path)
    return(update_mentions(seed, rules))
  }

  if (!refresh && !nrow(prior) && end == "2026-11") {
    message(
      "No saved November records found. For the offline example, place the full project's ",
      "snapshot/ folder beside run_monitor.R. Continuing with a live download."
    )
  }
  stopif(last_day(end) >= Sys.Date(), "Select a completed month in YYYY-MM format.")
  message("Pulling records through ", end)
  # Force a new vintage even for a second pull on the same day.
  if (refresh) {
    cache_home <<- file.path("cache", format(Sys.time(), "%Y%m%d-%H%M%S"))
  }
  records <- collect_records(end, inputs, rules, seed)
  validate_records(records)
  mkdir(dirname(saved))
  replace_file(saved, function(path) saveRDS(records, path))
  records
}

# Write and check a temporary file in the destination folder before swapping it in.
replace_file <- function(path, write) {
  folder <- mkdir(dirname(path))
  pending <- tempfile(tmpdir = folder, fileext = paste0(".", tools::file_ext(path)))
  backup <- tempfile(tmpdir = folder)
  on.exit(unlink(pending))
  write(pending)
  stopif(
    !file.exists(pending) || file.size(pending) == 0,
    "Empty file. Check the destination drive."
  )
  existing <- file.exists(path)
  if (existing && !file.rename(path, backup)) {
    stop("Close ", path, " in Excel, then try again.")
  }
  if (!file.rename(pending, path)) {
    if (existing && !file.rename(backup, path)) {
      stop("The previous file is safe at ", backup)
    }
    stop("Could not save ", path)
  }
  if (existing) {
    unlink(backup)
  }
  invisible(path)
}

# Live collection ----------------------------------------------------------

collect_records <- function(end, cfg, rules, seed = NULL, asof = as.character(Sys.Date())) {
  base <- months_to(end, 38L)
  freeze <- shift(end, -3L)
  # Check the Treasury release before starting the longer downloads.
  mt <- pull_mts(base, asof)
  europe <- collect_europe(end, asof)
  if (!is.null(seed) && seed$asof > asof) {
    seed <- NULL
  }
  hist <- if (is.null(seed)) character() else intersect(base[base < freeze], seed$mts$month)
  fresh <- setdiff(base, hist)
  message("Reusing ", length(hist), " months of US history. Updating ", length(fresh), " months.")
  a <- pull_nih(fresh, asof, freeze, rules)
  fed <- pull_usa(fresh, asof, freeze)
  ns <- pull_nsf(fresh, asof, freeze)
  if (length(hist)) {
    seed$nih <- filter(seed$nih, month %in% hist)
    seed <- update_mentions(seed, rules)
    a <- bind_rows(seed$nih, a) |> arrange(notice, appl_id)
    fed$data <- bind_rows(fed$data, filter(seed$fed$data, month %in% hist))
    fed$audit <- bind_rows(fed$audit, filter(seed$fed$audit, month %in% hist))
    ns$data <- bind_rows(ns$data, filter(seed$nsf, month %in% hist))
    ns$audit <- bind_rows(ns$audit, filter(seed$nsf_status, month %in% hist))
  }
  a <- eligible_nih(a)
  # Repeat all searches and retrieve article details for new or reclassified PMIDs.
  s <- search_panel(cfg$panel, base, asof, freeze)
  stopif(
    any(!s$audit$warnings %in% c("", "No items found.")),
    "Check PubMed query translations. Review warnings next to the search names."
  )
  keep <- unchanged_articles(seed, s, hist)
  if (length(keep)) {
    message("Reusing ", length(keep), " unchanged PubMed records.")
  }
  pm <- fetch_pm(setdiff(s$hits$pmid, keep), asof)
  controls <- pull_control(cfg$panel, s$hits, pm, end, asof, cfg$panel$ID)
  stopif(
    any(controls$only_search + controls$only_xml > 0),
    "Check PubMed date boundaries and in-flight index changes"
  )
  background <- pubmed_background(base, asof, freeze)
  h <- s$hits |> filter(!pmid %in% pm$books$pmid)
  art <- paper_labels(pm$papers, filter(h, !pmid %in% keep), cfg$panel) |>
    mutate(first_affiliation = str_squish(str_replace_all(first_affiliation, "[^ ]+@[^ ]+", ""))) |>
    select(-abstract)
  raw_grants <- pm$grants
  if (length(keep)) {
    art <- bind_rows(art, filter(seed$papers, pmid %in% keep)) |>
      arrange(desc(month), desc(edat), pmid)
    raw_grants <- bind_rows(
      raw_grants,
      seed$grants |> filter(pmid %in% keep) |> select(pmid, grant_id, agency, country)
    )
  }
  # Recompute matches because the 38-month NIH universe moves forward.
  g <- link_nih(raw_grants, filter(a, reason == "In scope"))
  stopif(!setequal(h$pmid, art$pmid), "Paper labels missing")
  list(
    end = end,
    asof = asof,
    cfg = cfg,
    mention_rules = rules,
    nih = a,
    mts = mt,
    nsf = ns$data,
    nsf_status = ns$audit,
    fed = fed,
    background = background,
    papers = art,
    grants = g,
    hits = h,
    search = s$audit,
    excluded_hits = anti_join(s$hits, h, by = c("ID", "pmid")),
    europe = europe$grants,
    health = europe$health,
    states = europe$states
  )
}

validate_records <- function(s) {
  months <- months_to(s$end, 38L)
  controls <- list(s$mts, s$nsf_status, s$fed$audit, s$background)
  stopif(
    !all(map_lgl(controls, ~ nrow(.x) == length(months) && setequal(.x$month, months))),
    "Missing or repeated US source month."
  )
  stopif(
    !identical(s$europe$cut, europe_end(s$end)) ||
      !identical(s$europe$months, months_to(s$europe$cut, 48L)) ||
      !identical(s$health$months, s$europe$months),
    "European grant periods disagree."
  )
  check_unique(s$nih, "appl_id")
  check_unique(s$hits, c("ID", "pmid"))
  stopif(
    !setequal(s$hits$pmid, s$papers$pmid) ||
      any(!s$grants$pmid %in% s$papers$pmid) ||
      sum(s$search$records) != nrow(s$hits) + nrow(s$excluded_hits),
    "Review PubMed search coverage."
  )
  included <- s$nih |> filter(reason == "In scope")
  stopif(
    any(!included$myf %in% c("Y", "N")) ||
      anyNA(included$mention_ids) ||
      anyNA(included$abstract_available) ||
      any(tapply(included$abstract_available, included$fy, mean) < .95),
    "Check RePORTER funding flags and abstract coverage before exporting."
  )
  invisible(TRUE)
}

# Editable search and classification inputs --------------------------------

# All input tables have headers on row 1. Read IDs as text even when they
# contain only digits.
input_sheet <- function(sheet, folder = "inputs") {
  readxl::read_xlsx(
    file.path(folder, "Monitor_inputs.xlsx"),
    sheet = sheet,
    col_types = "text",
    trim_ws = TRUE,
    .name_repair = "check_unique"
  )
}

get_inputs <- function(folder = "inputs") {
  f <- file.path(folder, "Monitor_inputs.xlsx")
  read_sheet <- function(n) {
    input_sheet(n, folder) |> mutate(across(everything(), clean))
  }
  expected <- c(
    "Searches",
    "NIH grant mentions",
    "Forward Budgets",
    "Suppliers",
    "Technology",
    "Platforms",
    "Academic cohort",
    "EU27 institutions",
    "National programmes"
  )
  missing <- setdiff(expected, readxl::excel_sheets(f))
  stopif(
    length(missing) > 0,
    "Use the updated Monitor_inputs.xlsx. Missing tabs: ",
    paste(missing, collapse = ", ")
  )
  mentions <- prepare_mentions(read_sheet("NIH grant mentions"))
  p <- prepare_panel(read_sheet("Searches"))
  stopif(
    any(str_detect(p$Tickers[p$Scope == "Named"], " ")),
    "Use a single owner tag on each Named search"
  )
  leaders <- input_sheet("Academic cohort", folder) |>
    mutate(
      rank = as.integer(rank),
      base_usd = as.numeric(base_usd),
      base_fy = as.integer(base_fy)
    ) |>
    arrange(rank)
  check_unique(leaders, "org_id")
  stopif(
    !setequal(leaders$rank, 1:50) ||
      anyNA(leaders) ||
      !all(leaders$base_fy == 2024) ||
      any(!is.finite(leaders$base_usd) | leaders$base_usd <= 0) ||
      any(!str_detect(leaders$org_id, "^[0-9]+$")) ||
      nrow(leaders) != 50L,
    "Review fixed FY2024 academic cohort"
  )
  rules <- read_sheet("Suppliers")
  stopif(
    any(!rules$Enabled %in% c("Yes", "No")) || any(!rules$Mode %in% c("Exact", "Prefix")),
    "Check supplier rule settings"
  )
  aliases <- supplier_map(rules)
  stopif(
    any(aliases$Supplier == "" | aliases$Watch == "" | aliases$norm == ""),
    "Check for blank supplier mapping"
  )
  check_unique(distinct(aliases, Supplier, Watch), "Supplier")
  instruments <- function(sheet, label) {
    dictionary <- read_sheet(sheet)
    require_cols(dictionary, c(label, "Keywords"), sheet)
    dictionary <- dictionary |>
      select(all_of(c(label, "Keywords"))) |>
      filter(if_any(everything(), ~ .x != ""))
    check_unique(dictionary, label)
    stopif(
      !nrow(dictionary) || any(dictionary[[label]] == "" | dictionary$Keywords == ""),
      "Check labels and keywords in ",
      sheet
    )
    dictionary
  }
  list(
    panel = p,
    mentions = mentions,
    cohort = leaders,
    aliases = aliases,
    tech = instruments("Technology", "Technology"),
    mfr = instruments("Platforms", "Platform family")
  )
}

same_definitions <- function(old, current) {
  # Ignore retired editorial fields from the original November snapshot.
  all(map_lgl(names(current), function(field) {
    identical(names(old[[field]]), names(current[[field]])) &&
      isTRUE(all.equal(old[[field]], current[[field]], check.attributes = FALSE))
  }))
}

# Shared dates, HTTP requests and response cache ---------------------------

stopif <- function(bad, ...) if (isTRUE(bad)) stop(..., call. = FALSE)
require_cols <- function(x, cols, label = "data") {
  absent <- setdiff(cols, names(x))
  stopif(length(absent) > 0, label, " missing ", paste(absent, collapse = ", "))
  invisible(x)
}

ym <- function(d) substr(as.character(d), 1, 7)
first_day <- function(m) as.Date(paste0(ym(m), "-01"))
shift <- function(m, n) {
  format(seq(first_day(m), by = paste(n, "months"), length.out = 2)[2], "%Y-%m")
}
last_day <- function(m) first_day(shift(m, 1)) - 1
months_to <- function(m, n) rev(format(seq(first_day(m), by = "-1 month", length.out = n), "%Y-%m"))
clean <- function(x) str_squish(coalesce(as.character(x), ""))
join_txt <- function(x, sep = " | ") paste(unique(x[!is.na(x) & x != ""]), collapse = sep)
terms_of <- function(x) {
  x <- trimws(strsplit(clean(x), ",", fixed = TRUE)[[1]])
  unique(x[nzchar(x)])
}
token <- function(x) {
  v <- unique(unlist(strsplit(x, "[, |]+")))
  paste(sort(v[!is.na(v) & nzchar(v)]), collapse = " ")
}
sha <- function(f) digest::digest(file = f, algo = "sha256")
mkdir <- function(x) {
  dir.create(x, recursive = TRUE, showWarnings = FALSE)
  x
}
check_unique <- function(x, key) {
  require_cols(x, key)
  stopif(
    anyNA(x[key]) || anyDuplicated(x[key]) > 0,
    paste(key, collapse = " + "),
    " missing or duplicated"
  )
}

# Network calls have bounded retries, a per-host request interval and immutable cache keys.
# API credentials stay in headers or request bodies and never form part of audit records.
clock_env <- new.env(parent = emptyenv())
pause_host <- function(host, seconds) {
  now <- as.numeric(Sys.time())
  previous <- clock_env[[host]]
  if (!is.null(previous) && now - previous < seconds) {
    Sys.sleep(seconds - (now - previous))
  }
  clock_env[[host]] <- as.numeric(Sys.time())
}

# httr automatically applies the user's set_config() to GET and POST.
# The optional RStudio fallback stays local to one run and is never cached.
session_proxy <- function() {
  proxy <- getOption("httr_config")$options$proxy
  is.character(proxy) && length(proxy) == 1L && !is.na(proxy) && nzchar(proxy)
}
monitor_proxy <- function() NULL

ask_work_proxy <- function() {
  if (!requireNamespace("rstudioapi", quietly = TRUE) || !rstudioapi::isAvailable()) {
    stop("Open the project in RStudio with the rstudioapi package installed to use the proxy.")
  }
  field <- function(name, prompt) {
    value <- Sys.getenv(name)
    if (!nzchar(value)) {
      value <- rstudioapi::showPrompt("Work proxy", prompt, default = "")
    }
    stopif(!length(value) || is.na(value) || !nzchar(trimws(value)), "Proxy setup cancelled.")
    trimws(value)
  }
  address <- field("MONITOR_PROXY_URL", "Proxy address including port, e.g. http://host:8080")
  stopif(
    !grepl("^https?://[[:alnum:].-]+:[0-9]{1,5}/?$", address) ||
      !between(as.integer(httr::parse_url(address)$port), 1L, 65535L),
    "Enter only the proxy address and port, e.g. http://host:8080. Enter the username separately."
  )
  user <- field("MONITOR_PROXY_USER", "Proxy username")
  password <- rstudioapi::askForPassword("Proxy password")
  stopif(!length(password) || is.na(password) || !nzchar(password), "Proxy setup cancelled.")
  list(address = address, user = user, password = password)
}

work_proxy <- function() {
  settings <- NULL
  function() {
    if (is.null(settings)) {
      login <- ask_work_proxy()
      settings <<- httr::use_proxy(
        url = login$address,
        username = login$user,
        password = login$password,
        auth = "any"
      )
    }
    settings
  }
}

# Keep the low-level cause without retaining the request or its credentials.
# Only the short summary can become a source flag in Excel.
curl_detail <- function(error, opt, bearer = NULL) {
  while (inherits(error$parent, "condition")) {
    error <- error$parent
  }
  text <- conditionMessage(error)
  pair <- opt$proxyuserpwd
  private <- c(
    bearer,
    pair,
    sub(":.*$", "", pair),
    sub("^[^:]*:", "", pair),
    opt$proxyusername,
    opt$proxypassword,
    Sys.getenv(c("NCBI_API_KEY", "NCBI_EMAIL", "SWECRIS_TOKEN"))
  )
  if (!is.null(opt$proxy)) {
    host <- sub("^.*://", "", opt$proxy)
    private <- c(private, opt$proxy, sub("[:/].*$", "", sub("^.*@", "", host)))
  }
  for (value in unique(private[!is.na(private) & nzchar(private)])) {
    text <- gsub(value, "[redacted]", text, fixed = TRUE)
    text <- gsub(curl::curl_escape(value), "[redacted]", text, fixed = TRUE)
  }
  text <- gsub("(?i)(https?://)[^/[:space:]]+@", "\\1[redacted]@", text, perl = TRUE)
  text <- gsub("\\?[^[:space:]]+", "?[redacted]", text)
  gsub("(?i)((proxy-)?authorization:|cookie:|bearer )[^\r\n]+", "\\1 [redacted]", text, perl = TRUE)
}

connection_failure <- function(host, cause, retry, proxy) {
  message("[", host, "] ", if (!startsWith(cause, "HTTP ")) "curl — ", cause)
  reason <- tolower(cause)
  auth <- grepl("(response|http|code)[: ]+407\\b|proxy authentication", reason)
  detail <- if (auth) {
    "Proxy authentication required (407). Check the proxy login and access."
  } else if (grepl("certificate|self.signed|issuer|cert_verify", reason)) {
    "Certificate validation failed. Ask IT to check the trusted certificates used by R."
  } else if (grepl("resolve proxy|proxy name", reason)) {
    "Could not resolve the proxy host. Check the proxy address and work network."
  } else if (grepl("resolve host|name resolution|name or service not known", reason)) {
    "DNS could not resolve the source host. Check network and work proxy settings."
  } else if (grepl("tunnel|connect aborted|proxy connect", reason)) {
    "The proxy could not open the HTTPS connection. Check proxy access to this host on port 443."
  } else if (grepl("timed out|timeout", reason)) {
    "Connection timed out. Check network and proxy availability."
  } else if (grepl("ssl|tls", reason)) {
    "The TLS handshake failed. Ask IT to check the HTTPS connection."
  } else if (grepl("proxy", reason) || proxy) {
    "Connection via proxy failed. Check its address, port and permission to reach this host."
  } else {
    "Connection failed. Check the network and set use_work_proxy to TRUE if required."
  }
  if (retry && !auth && !grepl("certificate|tunnel|resolve proxy", reason)) {
    return(NULL)
  }
  stop(errorCondition(
    paste0(host, if (auth) " — " else " — no HTTP response. ", detail),
    class = "monitor_connection_error",
    network_detail = cause
  ))
}

# All sources share the same proxy, TLS defaults, request pacing and error reporting.
monitor_request <- function(
  url,
  query = list(),
  post = NULL,
  form = NULL,
  spacing = .3,
  attempts = 6L,
  timeout = 150,
  handle = NULL,
  bearer = NULL,
  path = NULL,
  max_seconds = Inf
) {
  parts <- httr::parse_url(url)
  host <- parts$hostname
  if (length(query)) {
    # UKRI and Eurostat expect one query parameter per value, including repeated names.
    values <- as.list(unlist(query, use.names = FALSE))
    names(values) <- rep(names(query), lengths(query))
    parts$query <- c(parts$query, values)
    url <- httr::build_url(parts)
  }
  proxy <- monitor_proxy()
  opt <- if (is.null(proxy)) getOption("httr_config")$options else proxy$options
  settings <- c(
    httr::user_agent("AcademicGovernmentMonitor/6.0 (public research reporting)"),
    httr::timeout(timeout),
    proxy
  )
  if (!is.null(bearer)) {
    settings <- c(settings, httr::add_headers(Authorization = paste("Bearer", bearer)))
  }
  if (!is.null(path)) {
    settings <- c(settings, httr::write_disk(path, overwrite = TRUE))
  }
  send <- function() {
    if (!is.null(post)) {
      httr::POST(url, settings, body = post, encode = "json", handle = handle)
    } else if (!is.null(form)) {
      httr::POST(url, settings, body = form, encode = "form", handle = handle)
    } else {
      httr::GET(url, settings, handle = handle)
    }
  }
  deadline <- as.numeric(Sys.time()) + max_seconds
  for (i in seq_len(attempts)) {
    pause_host(host, spacing)
    resp <- tryCatch(send(), error = identity)
    failed <- inherits(resp, "error")
    code <- if (!failed) httr::status_code(resp)
    if (!failed && code == 200L) {
      size <- if (is.null(path)) length(resp$content) else file.size(path)
      if (size > 0) {
        return(resp)
      }
    }
    delay <- if (!failed) suppressWarnings(as.numeric(httr::headers(resp)[["retry-after"]]))
    wait <- if (length(delay) && is.finite(delay)) max(delay, 1) else min(2^i, 55)
    retry <- i < attempts && as.numeric(Sys.time()) + wait <= deadline
    if (failed || code == 407L) {
      cause <- if (failed) {
        curl_detail(resp, opt, bearer)
      } else {
        "HTTP 407 Proxy Authentication Required"
      }
      connection_failure(host, cause, retry, !is.null(opt$proxy))
    } else if (!retry || !code %in% c(200, 408, 425, 429, 500, 502, 503, 504, 520, 524)) {
      why <- if (code == 200L) {
        "Empty response."
      } else {
        tryCatch(httr::http_status(code)$reason, error = function(e) "Request failed.")
      }
      stop(errorCondition(paste0(host, " HTTP ", code, " — ", why), class = "monitor_http_error"))
    }
    Sys.sleep(wait)
  }
}

get_bytes <- function(...) monitor_request(...)$content

# Reuse completed chunks on restarts. Each vintage has a separate cache for mutable periods.
cache_eval <- function(key, fun) {
  f <- file.path(cache_home, paste0(key, ".rds"))
  if (file.exists(f)) {
    return(readRDS(f))
  }
  mkdir(dirname(f))
  val <- fun()
  tmp <- tempfile(tmpdir = dirname(f))
  saveRDS(val, tmp)
  stopif(!file.rename(tmp, f), "Could not write cache ", f)
  val
}

fetch <- function(key, url, query = list(), post = NULL, form = NULL, spacing = .3) {
  cache_eval(key, function() get_bytes(url, query, post, form, spacing))
}

decode <- function(bytes, simple = TRUE) {
  jsonlite::fromJSON(rawToChar(bytes), simplifyVector = simple, flatten = TRUE)
}
revkey <- function(m, asof, freeze_before) if (m < freeze_before) "history" else asof
same_month <- function(x, m) stopif(anyNA(x) || any(ym(x) != m), "Out-of-window rows for ", m)
scalar <- function(x, default = NA_character_) if (is.null(x) || !length(x)) default else x[[1]]

# NIH award eligibility and equipment classifications ----------------------

fy_of <- function(m) as.integer(substr(m, 1, 4)) + (substr(m, 6, 7) >= "10")
eligible_nih <- function(t) {
  t |>
    mutate(
      reason = case_when(
        agency != "NIH" ~ "Other agency",
        !is.na(sub_id) ~ "Subproject",
        fy != fy_of(month) ~ "Notice outside assigned FY",
        activity %in% c("OT2", "OT3") ~ "Other transactions",
        !mechanism %in%
          c("CO", "OR", "OT", "RC", "RP", "SB", "TI", "TR") ~ "Outside grant mechanisms",
        is.na(amount) | amount <= 0 ~ "Missing / nonpositive",
        TRUE ~ "In scope"
      )
    )
}

match_terms <- function(x, dictionary, default, one = TRUE) {
  stopif(nrow(dictionary) < 1, "Empty instrument dictionary")
  if (!length(x)) {
    return(character())
  }
  normalise <- function(v) {
    v |> str_to_lower(locale = "en") |> str_replace_all("[‐‑‒–—−-]", " ") |> str_squish()
  }
  s <- normalise(coalesce(x, ""))
  test <- vapply(
    dictionary$Keywords,
    function(q) {
      k <- unique(normalise(terms_of(q)))
      stopif(!length(k), "Empty dictionary keywords")
      # Technology descriptions allow stems. A vendor name must stand alone
      # or precede a model number, so "illumination" cannot match Illumina.
      Reduce(
        `|`,
        lapply(k, function(key) {
          if (!one || grepl("^[a-z]{1,3}$", key) || key == "sted") {
            grepl(paste0("(?<![a-z])", str_escape(key), "(?![a-z])"), s, perl = TRUE)
          } else {
            grepl(key, s, fixed = TRUE)
          }
        })
      )
    },
    logical(length(s))
  )
  test <- matrix(test, nrow = length(s))
  apply(test, 1, function(bits) {
    y <- dictionary[[1]][bits]
    if (!length(y)) {
      default
    } else if (one) {
      y[1]
    } else {
      join_txt(y)
    }
  })
}

instrument_table <- function(t, tech, mfr) {
  filter(t, reason == "In scope", activity == "S10") |>
    mutate(
      technology = match_terms(title, tech, "Other instruments"),
      platform = match_terms(title, mfr, "Unassigned", FALSE),
      replace_upgrade = str_detect(
        title,
        regex("replacement|replac(e|ing)|upgrade|moderniz", TRUE)
      ),
      url = paste0("https://reporter.nih.gov/project-details/", appl_id)
    ) |>
    select(month, fy, appl_id, core, org, technology, platform, amount, replace_upgrade, title, url)
}

# NIH platform and keyword matches -----------------------------------------

# Compile literal alternatives once per run. Users never have to write regex.
prepare_mentions <- function(sheet) {
  tab <- "NIH grant mentions"
  cols <- c("Enabled", "ID", "Mention", "Owner", "Ticker", "Keywords", "Join words", "Context")
  require_cols(sheet, cols, tab)
  x <- sheet |>
    select(all_of(cols)) |>
    filter(if_any(everything(), ~ .x != "")) |>
    mutate(
      Enabled = str_to_lower(Enabled),
      ID = str_to_upper(ID),
      joined = str_to_lower(`Join words`)
    )
  stopif(any(!x$Enabled %in% c("yes", "no")), tab, ": enter Yes or No in Enabled.")
  stopif(anyDuplicated(x$ID[x$ID != ""]) > 0, tab, ": IDs must be unique, including paused rows.")
  x <- filter(x, Enabled == "yes")
  stopif(
    any(!str_detect(x$ID, "^[A-Z0-9_-]+$")),
    tab,
    ": each enabled row needs an ID using letters, digits, underscores or hyphens."
  )
  stopif(
    any(x$Mention == "") || anyDuplicated(str_to_lower(x$Mention)) > 0,
    tab,
    ": give each active rule a unique Mention label."
  )
  stopif(
    any(str_detect(c(x$Mention, x$Owner), fixed("|"))),
    tab,
    ": remove vertical bars from labels and owners. Excel uses them between matches."
  )
  stopif(any(!x$joined %in% c("", "yes", "no")), tab, ": Join words must be Yes, No or blank.")

  alternatives <- function(value) terms_of(str_to_lower(value, locale = "en"))
  compile <- function(words, joined) {
    # A space in a phrase accepts a hyphen. Joining also permits no separator.
    sep <- if (joined == "yes") "[ -]*" else "[ -]+"
    words |> str_escape() |> str_replace_all(fixed(" "), sep) |> str_c(collapse = "|")
  }
  x <- x |> mutate(words = map(Keywords, alternatives), fragments = map(Context, alternatives))
  bad <- lengths(x$words) == 0 | (x$Context != "" & lengths(x$fragments) == 0)
  stopif(any(bad), tab, ": check missing Keywords or empty Context items for ", toString(x$ID[bad]))
  x |>
    transmute(
      code = ID,
      name = Mention,
      owner = Owner,
      ticker = Ticker,
      # Every phrase contains at least one literal word even with Join words on.
      # Use the longest word from each alias to shortlist texts for the full test.
      prefilter = map(words, function(terms) {
        parts <- strsplit(terms, " ", fixed = TRUE)
        unique(map_chr(parts, ~ .x[which.max(nchar(.x))]))
      }),
      expr = map2_chr(words, joined, compile),
      context = map_chr(fragments, ~ str_c(str_escape(.x), collapse = "|"))
    )
}

# Snapshots contain flags only. Look up text by application ID so editing
# a rule preserves the original awards, notice dates and dollar amounts.
update_mentions <- function(seed, rules) {
  old <- seed$mention_rules
  if (identical(rules, old)) {
    return(seed)
  }
  idx <- match(rules$code, old$code)
  changed <- anyNA(idx) || any(rules$expr != old$expr[idx] | rules$context != old$context[idx])
  if (changed) {
    message(
      "Updating NIH mentions from grant titles and abstracts. Other sources remain unchanged."
    )
    eligible <- which(seed$nih$reason == "In scope")
    batches <- split(eligible, ceiling(seq_along(eligible) / 500L))
    tags <- map(seq_along(batches), function(i) {
      if (i %% 10L == 1L || i == length(batches)) {
        message("NIH text ", i, " / ", length(batches))
      }
      rows <- batches[[i]]
      text <- grant_abstracts(seed$nih$appl_id[rows], seed$asof)
      grant_screen(seed$nih$title[rows], text, rules)
    }) |>
      list_rbind()
    seed$nih$mention_ids[eligible] <- tags$mention_ids
    seed$nih$abstract_available[eligible] <- tags$abstract_available
    if (any(!tags$abstract_available)) {
      message(
        "NIH title-only matches checked for ",
        sum(!tags$abstract_available),
        " applications without abstracts. See abstract_available."
      )
    }
  }
  # Labels, owners and paused entries can be applied directly to existing IDs.
  seed$mention_rules <- rules
  seed
}

grant_abstracts <- function(ids, vintage) {
  key <- paste("nih-text", vintage, digest::digest(ids, algo = "sha256"), sep = "/")
  cache_eval(key, function() {
    body <- list(
      criteria = list(appl_ids = as.list(as.integer(ids))),
      include_fields = c("ApplId", "AbstractText"),
      offset = 0L,
      limit = 500L,
      sort_field = "appl_id",
      sort_order = "asc"
    )
    response <- decode(get_bytes(nih_url, post = body, spacing = 1.15))
    x <- response$results
    # Archived applications may disappear from RePORTER. Keep the title and
    # flag missing abstracts. validate_records checks coverage by fiscal year.
    if (isTRUE(response$meta$total == 0) && length(ids) == 1L) {
      return(NA_character_)
    }
    stopif(
      is.null(response$meta$total) ||
        !is.data.frame(x) ||
        nrow(x) != response$meta$total ||
        !all(c("appl_id", "abstract_text") %in% names(x)) ||
        anyDuplicated(x$appl_id) > 0 ||
        !all(as.character(x$appl_id) %in% ids),
      "Unexpected NIH response. Check application IDs and result counts."
    )
    as.character(x$abstract_text[match(ids, x$appl_id)])
  })
}

# Match whole tokens, with line breaks normalised. A separator prevents a phrase
# from being joined across the boundary between title and abstract.
grant_screen <- function(title, abstract, rules) {
  stopif(length(title) != length(abstract), "Check NIH abstract join.")
  a <- as.character(abstract)
  ok <- !is.na(a) &
    nzchar(trimws(a)) &
    !(trimws(a) %in% c("N/A", "NA", "NULL", "Not Available", "No Abstract Available"))
  a[!ok] <- ""
  txt <- stringi::stri_trans_tolower(
    paste(coalesce(as.character(title), ""), "|", a),
    locale = "en"
  )
  txt <- stringi::stri_replace_all_regex(txt, "[‐‑‒–—−]", "-")
  txt <- stringi::stri_replace_all_regex(txt, "\\s+", " ")
  out <- rep("", length(txt))
  for (i in seq_len(nrow(rules))) {
    candidate <- rep(FALSE, length(txt))
    for (term in rules$prefilter[[i]]) {
      candidate <- candidate | stringi::stri_detect_fixed(txt, term)
    }
    picks <- which(candidate)
    if (!length(picks)) {
      next
    }
    picks <- picks[grepl(
      paste0("(?<![a-z0-9])(?:", rules$expr[i], ")(?![a-z0-9])"),
      txt[picks],
      perl = TRUE,
      useBytes = FALSE
    )]
    if (nzchar(rules$context[i])) {
      picks <- picks[grepl(rules$context[i], txt[picks], perl = TRUE)]
    }
    if (length(picks)) {
      out[picks] <- paste0(out[picks], ifelse(nzchar(out[picks]), "|", ""), rules$code[i])
    }
  }
  tibble(mention_ids = out, abstract_available = ok)
}

grant_labels <- function(codes, rules, vendors = FALSE) {
  u <- unique(codes)
  labels <- vapply(
    strsplit(u, "|", fixed = TRUE),
    function(hits) {
      i <- which(rules$code %in% hits)
      if (vendors) {
        return(join_txt(rules$owner[i]))
      }
      join_txt(rules$name[i])
    },
    character(1)
  )
  unname(na_if(labels[match(codes, u)], ""))
}

# NIH RePORTER and Treasury outlays ----------------------------------------

nih_url <- "https://api.reporter.nih.gov/v2/projects/search"
mts_url <- "https://api.fiscaldata.treasury.gov/services/api/fiscal_service/v1/accounting/mts/mts_table_5"
nih_fields <- c(
  "ApplId",
  "SubprojectId",
  "FiscalYear",
  "ProjectNum",
  "Organization",
  "AwardType",
  "ActivityCode",
  "AwardAmount",
  "PrincipalInvestigators",
  "AgencyIcAdmin",
  "OrganizationType",
  "AwardNoticeDate",
  "MechanismCodeDc",
  "CoreProjectNum",
  "ProjectTitle",
  "AbstractText",
  "AgencyCode",
  "FundingMechanism",
  "DirectCostAmt",
  "IndirectCostAmt",
  "MultiyearAwardFlag",
  "BudgetStart",
  "BudgetEnd",
  "ProjectEndDate",
  "ProjectStartDate",
  "OpportunityNumber",
  "CovidResponse"
)
nih_part <- function(start, end, rev, rules, offset = 0L) {
  crit <- list(
    award_notice_date = list(from_date = as.character(start), to_date = as.character(end)),
    agencies = list("NIH"),
    exclude_subprojects = TRUE
  )
  body <- list(
    criteria = crit,
    limit = 500L,
    offset = offset,
    include_fields = nih_fields,
    sort_field = "appl_id",
    sort_order = "asc"
  )
  bytes <- fetch(
    paste("nihWithAbstract", rev, start, end, offset, sep = "/"),
    nih_url,
    post = body,
    spacing = 1.13
  )
  j <- decode(bytes)
  stopif(is.null(j$meta$total) || j$meta$offset != offset, "Missing NIH response metadata")
  if (j$meta$total == 0) {
    return(list(total = 0L, rows = NULL))
  }
  x <- j$results
  require_cols(
    x,
    c(
      "appl_id",
      "subproject_id",
      "award_notice_date",
      "project_num",
      "agency_code",
      "award_amount",
      "mechanism_code_dc",
      "multiyear_award_flag",
      "organization.org_name"
    ),
    "RePORTER"
  )
  stopif(nrow(x) != min(j$meta$limit, j$meta$total - offset), "Incomplete NIH page")
  col <- function(n) if (n %in% names(x)) x[[n]] else rep(NA_character_, nrow(x))
  pis <- x$principal_investigators
  pi_all <- map_chr(pis, function(p) if (is.data.frame(p)) join_txt(p$profile_id, "|") else "")
  pi_contact <- map_chr(pis, function(p) {
    if (is.data.frame(p)) join_txt(p$profile_id[p$is_contact_pi %in% TRUE], "|") else ""
  })
  out <- tibble(
    appl_id = as.character(x$appl_id),
    sub_id = as.character(x$subproject_id),
    fy = x$fiscal_year,
    project = x$project_num,
    core = x$core_project_num,
    activity = x$activity_code,
    type = as.character(x$award_type),
    notice = substr(x$award_notice_date, 1, 10),
    month = ym(notice),
    agency = x$agency_code,
    institute = col("agency_ic_admin.abbreviation"),
    mechanism = x$mechanism_code_dc,
    funding = x$funding_mechanism,
    amount = as.numeric(x$award_amount),
    direct = as.numeric(col("direct_cost_amt")),
    indirect = as.numeric(col("indirect_cost_amt")),
    myf = x$multiyear_award_flag,
    org = x$organization.org_name,
    org_id = as.character(col("organization.org_ipf_code")),
    org_type = as.character(col("organization_type.code")),
    org_class = col("organization_type.name"),
    country = col("organization.org_country"),
    state = col("organization.org_state"),
    pi_ids = pi_all,
    contact_pi_id = pi_contact,
    title = clean(x$project_title),
    budget_start = substr(col("budget_start"), 1, 10),
    budget_end = substr(col("budget_end"), 1, 10),
    project_start = substr(col("project_start_date"), 1, 10),
    project_end = substr(col("project_end_date"), 1, 10),
    opportunity = col("opportunity_number"),
    covid = as.character(col("covid_response"))
  )
  require_cols(x, "abstract_text", "RePORTER grant text")
  out <- bind_cols(out, grant_screen(out$title, x$abstract_text, rules))
  stopif(
    anyNA(out$notice) || any(out$notice < as.character(start) | out$notice > as.character(end)),
    "NIH ignored date filter"
  )
  list(total = j$meta$total, rows = out, limit = j$meta$limit)
}

nih_window <- function(a, b, rev, rules) {
  x <- nih_part(a, b, rev, rules)
  if (!x$total) {
    return(tibble())
  }
  if (x$total > 14500L) {
    stopif(a == b, "NIH API daily cap reached, switch to ExPORTER")
    mid <- a + floor(as.numeric(b - a) / 2)
    data <- bind_rows(nih_window(a, mid, rev, rules), nih_window(mid + 1, b, rev, rules))
  } else {
    data <- x$rows
    if (x$total > x$limit) {
      more <- map(seq(x$limit, x$total - 1L, by = x$limit), function(off) {
        part <- nih_part(a, b, rev, rules, off)
        stopif(
          part$total != x$total,
          "NIH vintage changed within page set. Rerun in a fresh cache."
        )
        part$rows
      })
      data <- bind_rows(data, more)
    }
  }
  stopif(nrow(data) != x$total, "NIH record count differs from search")
  check_unique(data, "appl_id")
  data
}

pull_nih <- function(months, asof, freeze_before, rules) {
  key <- digest::digest(select(rules, code, expr, context), algo = "sha256")
  x <- map(rev(months), function(m) {
    r <- revkey(m, asof, freeze_before)
    data <- cache_eval(
      paste(
        paste0("projects-", substr(key, 1, 16)),
        r,
        m,
        sep = "/"
      ),
      function() nih_window(first_day(m), last_day(m), r, rules)
    )
    message("NIH ", m, "    ", nrow(data), " award notices")
    data
  }) |>
    bind_rows()
  check_unique(x, "appl_id")
  x |> arrange(notice, appl_id)
}

pull_mts <- function(months, asof, check_only = FALSE) {
  q <- list(
    filter = paste0(
      "record_date:gte:",
      first_day(min(months)),
      ",record_date:lte:",
      last_day(max(months)),
      ",classification_desc:eq:National Institutes of Health"
    ),
    'page[size]' = as.character(length(months) * 3)
  )
  download <- function() {
    bytes <- get_bytes(mts_url, query = q, attempts = if (check_only) 1L else 6L)
    stopif(
      !jsonlite::validate(rawToChar(bytes)),
      "Expected Treasury JSON but received another format. Check for a proxy login or block page."
    )
    bytes
  }
  key <- paste0("mts/", asof, "/", min(months), "_", max(months))
  j <- decode(if (check_only) download() else cache_eval(key, download))
  x <- j$data |>
    transmute(
      month = ym(record_date),
      outlays = as.numeric(current_month_net_outly_amt),
      line_code_nbr,
      gross = as.numeric(current_month_gross_outly_amt),
      fytd = as.numeric(current_fytd_net_outly_amt),
      prior_fytd = as.numeric(prior_fytd_net_outly_amt)
    )
  check_unique(x, "month")
  stopif(
    !setequal(x$month, months) || anyNA(x$outlays),
    "Treasury MTS month incomplete. Use the latest fully published month."
  )
  arrange(x, month)
}

# PubMed searches, article records and grant IDs ---------------------------

pull_control <- function(p, hits, papers, m, asof, ids) {
  map(ids, function(id) {
    q <- p$query[p$ID == id]
    control <- search_ids(q, first_day(m), last_day(m), asof)
    expected <- setdiff(control$ids, papers$books$pmid)
    got <- hits$pmid[hits$ID == id & hits$pmid %in% papers$papers$pmid[papers$papers$month == m]]
    tibble(
      ID = id,
      edat_month = m,
      esearch = length(expected),
      xml = length(got),
      only_search = length(setdiff(expected, got)),
      only_xml = length(setdiff(got, expected))
    )
  }) |>
    bind_rows()
}

unchanged_articles <- function(seed, query, history) {
  if (is.null(seed) || !length(history)) {
    return(character())
  }
  old <- seed$hits
  new <- query$hits
  by <- c("ID", "pmid")
  changed <- union(anti_join(old, new, by = by)$pmid, anti_join(new, old, by = by)$pmid)
  candidates <- seed$papers$pmid[seed$papers$month %in% history]
  setdiff(candidates, union(query$recent_ids, changed))
}

eutils <- "https://eutils.ncbi.nlm.nih.gov/entrez/eutils/"
fields <- c("Title/Abstract" = "tiab", "Affiliation" = "ad", "Title" = "ti", "MeSH" = "mh")
compile_query <- function(keywords, also = "", field = "Title/Abstract", id = "") {
  stopif(!field %in% names(fields), "Invalid PubMed field ", field)
  clause <- function(x) {
    terms <- terms_of(x)
    if (!length(terms)) {
      return("")
    }
    stopif(
      any(grepl('["\\[\\]\\r\\n]', terms, perl = TRUE)),
      "Use comma-separated terms without quotes or field syntax"
    )
    paste0("(", paste0('"', terms, '"[', fields[[field]], ']', collapse = " OR "), ")")
  }
  must <- vapply(c(keywords, also), clause, character(1), USE.NAMES = FALSE)
  stopif(!nzchar(must[1]), "An enabled search has no keywords")
  q <- paste(must[must != ""], collapse = " AND ")
  # Aperio also names a stent retriever. Retain the original Leica screen.
  if (id == "A08" && "aperio" %in% str_to_lower(terms_of(keywords))) {
    q <- paste0("(", q, ") NOT ", clause("thrombectomy, stent retriever, stroke"))
  }
  q
}

prepare_panel <- function(p) {
  require_cols(
    p,
    c(
      "ID",
      "Topic",
      "Scope",
      "Tickers",
      "Keywords",
      "Also include",
      "Search in",
      "Workflow",
      "Enabled"
    )
  )
  p <- p |> mutate(across(everything(), clean))
  stopif(any(!tolower(p$Enabled) %in% c("yes", "no")), "Enabled must be Yes or No")
  p <- p |> filter(tolower(Enabled) == "yes")
  stopif(
    !nrow(p) || any(p$Topic == "" | p$ID == "" | p$Tickers == "" | p$Workflow == ""),
    "Empty panel or missing search labels"
  )
  stopif(any(!p$Scope %in% c("Named", "Theme", "Institution")), "Check Scope")
  check_unique(p, "ID")
  check_unique(p, "Topic")
  p |>
    mutate(
      Tickers = map_chr(Tickers, token),
      query = pmap_chr(
        list(Keywords, `Also include`, `Search in`, ID),
        compile_query
      )
    )
}

pm_api <- function(endpoint, form, key) {
  api <- Sys.getenv("NCBI_API_KEY")
  email <- Sys.getenv("NCBI_EMAIL")
  form$tool <- "AcademicGovernmentMonitor"
  form$db <- "pubmed"
  if (nzchar(api)) {
    form$api_key <- api
  }
  if (nzchar(email)) {
    form$email <- email
  }
  fetch(
    key,
    paste0(eutils, endpoint, ".fcgi"),
    form = form,
    spacing = if (nzchar(api)) .14 else .41
  )
}
# Split ranges before the 10,000-PMID PubMed ESearch ceiling. A true zero is retained.
search_ids <- function(q, a, b, rev) {
  f <- list(
    term = q,
    datetype = "edat",
    mindate = format(a, "%Y/%m/%d"),
    maxdate = format(b, "%Y/%m/%d"),
    retmode = "json",
    retmax = "9999"
  )
  key <- paste("esearch", rev, digest::digest(f, algo = "sha256"), sep = "/")
  bytes <- pm_api("esearch", f, key)
  res <- decode(bytes, FALSE)$esearchresult
  stopif(is.null(res$count), "PubMed search failed for ", q)
  n <- as.integer(res$count)
  if (n > 9999L) {
    stopif(a == b, "Over 9,999 hits in a day; tighten the search.")
    mid <- a + floor(as.numeric(b - a) / 2)
    first <- search_ids(q, a, mid, rev)
    second <- search_ids(q, mid + 1, b, rev)
    ids <- c(first$ids, second$ids)
    stopif(length(ids) != n || anyDuplicated(ids) > 0, "PubMed changed during a split search")
    return(list(ids = ids, audit = bind_rows(first$audit, second$audit)))
  }
  ids <- as.character(unlist(res$idlist))
  stopif(length(ids) != n || anyDuplicated(ids) > 0, "ESearch truncated the result")
  warnings <- join_txt(c(unlist(res$errorlist), unlist(res$warninglist)))
  list(
    ids = ids,
    audit = tibble(
      start = as.character(a),
      end = as.character(b),
      records = n,
      translated = scalar(res$querytranslation, ""),
      warnings = warnings,
      query = q,
      hash = digest::digest(bytes, algo = "sha256", serialize = FALSE)
    )
  )
}

search_panel <- function(panel, months, asof, freeze_before) {
  # Fixed historical blocks permit cheap incremental refreshes without moving EDAT boundaries.
  blocks <- split(months, ifelse(months >= freeze_before, "recent", substr(months, 1, 4)))
  pieces <- map(seq_len(nrow(panel)), function(i) {
    p <- panel[i, ]
    r <- map(blocks, function(mm) {
      search_ids(
        p$query,
        first_day(min(mm)),
        last_day(max(mm)),
        revkey(max(mm), asof, freeze_before)
      )
    })
    ids <- as.character(unlist(map(r, "ids"), use.names = FALSE))
    stopif(anyDuplicated(ids) > 0, "Overlapping PubMed windows")
    a <- bind_rows(map(r, "audit")) |> mutate(ID = p$ID, .before = 1)
    message(
      sprintf("%s  %6d  %s", p$ID, length(ids), p$Topic),
      if (any(!a$warnings %in% c("", "No items found."))) "   [check translation]" else ""
    )
    list(hits = tibble(ID = p$ID, pmid = ids), audit = a, recent_ids = r[["recent"]]$ids)
  })
  list(
    hits = bind_rows(map(pieces, "hits")),
    audit = bind_rows(map(pieces, "audit")),
    recent_ids = unique(unlist(map(pieces, "recent_ids"), use.names = FALSE))
  )
}

parse_pm <- function(bytes) {
  doc <- read_xml(bytes, options = c("NOBLANKS", "NONET", "HUGE"))
  a <- xml_find_all(doc, "/PubmedArticleSet/PubmedArticle")
  if (!length(a)) {
    return(list(
      papers = tibble(pmid = character()),
      grants = tibble(
        pmid = character(),
        grant_id = character(),
        agency = character(),
        country = character()
      )
    ))
  }
  mc <- xml_find_first(a, "./MedlineCitation")
  art <- xml_find_first(mc, "./Article")
  text1 <- function(node, path) clean(xml_text(xml_find_first(node, path)))
  texts <- function(node, path, sep = " | ") {
    z <- xml_find_all(node, path, flatten = FALSE)
    vapply(z, function(v) join_txt(xml_text(v), sep), character(1))
  }
  ymd_xml <- function(node) {
    y <- text1(node, "./Year")
    m <- text1(node, "./Month")
    d <- text1(node, "./Day")
    m <- ifelse(m %in% month.abb, match(m, month.abb), m)
    paste0(
      y,
      ifelse(nzchar(m), paste0("-", str_pad(m, 2, pad = "0")), ""),
      ifelse(nzchar(d), paste0("-", str_pad(d, 2, pad = "0")), "")
    )
  }
  pmid <- text1(mc, "./PMID")
  ed <- ymd_xml(xml_find_first(a, "./PubmedData/History/PubMedPubDate[@PubStatus='pubmed']"))
  ep <- ymd_xml(xml_find_first(art, "./ArticleDate[@DateType='Electronic']"))
  journal_date <- xml_find_first(art, "./Journal/JournalIssue/PubDate")
  jp <- ymd_xml(journal_date)
  jp <- ifelse(jp == "", text1(journal_date, "./MedlineDate"), jp)
  author <- xml_find_first(art, "./AuthorList/Author[1]")
  lead <- trimws(paste(text1(author, "./ForeName"), text1(author, "./LastName")))
  lead <- ifelse(nzchar(lead), lead, text1(author, "./CollectiveName"))
  issues <- xml_find_all(mc, "./CommentsCorrectionsList/CommentsCorrections", flatten = FALSE)
  cc <- vapply(issues, function(z) join_txt(xml_attr(z, "RefType")), character(1))
  papers <- tibble(
    pmid = pmid,
    edat = ed,
    month = ym(ed),
    epub = ep,
    issue_date = jp,
    title = text1(art, "./ArticleTitle"),
    journal = text1(art, "./Journal/ISOAbbreviation"),
    first_author = lead,
    first_affiliation = text1(author, "./AffiliationInfo/Affiliation"),
    doi = text1(a, "./PubmedData/ArticleIdList/ArticleId[@IdType='doi']"),
    types = texts(art, "./PublicationTypeList/PublicationType"),
    corrections = cc,
    mesh = texts(mc, "./MeshHeadingList/MeshHeading/DescriptorName"),
    abstract = texts(art, "./Abstract/AbstractText", " "),
    url = paste0("https://pubmed.ncbi.nlm.nih.gov/", pmid, "/")
  )
  g <- xml_find_all(art, "./GrantList/Grant")
  grants <- tibble(
    pmid = text1(g, "ancestor::MedlineCitation/PMID"),
    grant_id = text1(g, "./GrantID"),
    agency = text1(g, "./Agency"),
    country = text1(g, "./Country")
  ) |>
    distinct()
  list(papers = papers, grants = grants)
}

pm_batch <- function(ids, rev) {
  key <- paste(rev, digest::digest(ids, algo = "sha256"), sep = "/")
  cache_eval(paste0("parsed_pubmed/", key), function() {
    x <- pm_api(
      "efetch",
      list(id = paste(ids, collapse = ","), retmode = "xml", rettype = "abstract"),
      paste0("efetch/", key)
    )
    out <- parse_pm(x)
    check_unique(out$papers, "pmid")
    missing <- setdiff(ids, out$papers$pmid)
    if (length(missing)) {
      book <- xml_text(xml_find_all(
        read_xml(x, options = c("NONET", "HUGE")),
        "//PubmedBookArticle/BookDocument/PMID"
      ))
      stopif(
        length(setdiff(missing, book)) > 0,
        "Missing PMIDs from EFetch: ",
        paste(head(missing), collapse = ", ")
      )
      out$books <- tibble(pmid = missing, exclusion = "Book record")
    }
    out
  })
}

fetch_pm <- function(ids, asof) {
  ids <- sort(unique(ids), decreasing = TRUE)
  groups <- split(ids, ceiling(seq_along(ids) / 200))
  out <- imap(groups, function(ids, i) {
    if (as.integer(i) %% 10L == 1L) {
      message("PubMed metadata ", i, " / ", length(groups))
    }
    pm_batch(ids, asof)
  })
  papers <- map(out, "papers") |> list_rbind()
  grants <- map(out, "grants") |> list_rbind()
  books <- map(out, "books") |>
    list_rbind(ptype = tibble(pmid = character(), exclusion = character()))
  check_unique(papers, "pmid")
  stopif(!setequal(ids, c(papers$pmid, books$pmid)), "PMID mismatch after EFetch")
  list(papers = papers, grants = grants, books = books)
}
# Only match NIH grant identifiers that include activity, institute and six-digit serial.
normalize_core <- function(x) {
  s <- toupper(gsub("[[:space:]-]", "", x))
  str_match(s, "^(?:[0-9])?([A-Z][A-Z0-9]{2}[A-Z]{2}[0-9]{6})")[, 2]
}

link_nih <- function(grants, awards) {
  valid <- unique(awards$core[!is.na(awards$core)])
  grants |>
    mutate(
      core = normalize_core(grant_id),
      nih_agency = str_detect(
        coalesce(agency, ""),
        regex("\\bNIH\\b|National Institutes of Health", ignore_case = TRUE)
      ),
      match_in_window = nih_agency & !is.na(core) & core %in% valid
    )
}

paper_labels <- function(papers, hits, panel) {
  tags <- hits |>
    left_join(
      select(panel, ID, Topic, Scope, Tickers, Workflow),
      by = "ID",
      relationship = "many-to-one"
    ) |>
    group_by(pmid) |>
    summarise(
      topics = join_txt(Topic),
      named = join_txt(Topic[Scope == "Named"]),
      named_tickers = token(Tickers[Scope == "Named"]),
      watch_tickers = token(Tickers),
      workflows = join_txt(Workflow),
      has_product_or_theme = any(Scope != "Institution"),
      .groups = "drop"
    )
  papers |>
    inner_join(tags, by = "pmid", relationship = "one-to-one") |>
    mutate(
      named_matches = if_else(named_tickers == "", 0L, str_count(named_tickers, " ") + 1L),
      text = tolower(paste(title, abstract)),
      comparison = str_detect(
        text,
        "head.to.head|benchmark|comparative performance|direct comparison|compared .{2,35} (with|versus)|comparison of"
      ),
      clinical_evidence = str_detect(
        text,
        "clinical utility|prospective|multicent(er|re)|external validation|randomi[sz]ed"
      ),
      review_article = str_detect(types, "Review|Meta-Analysis"),
      preprint = str_detect(types, "Preprint") |
        str_detect(journal, regex("bioRxiv|medRxiv|^Res Sq$", TRUE)),
      notice = str_detect(
        paste(types, corrections),
        regex(
          "retract|erratum|expressionofconcern|expression of concern|corrected|correction",
          TRUE
        )
      ),
      recency = if_else(
        epub != "",
        ym(epub),
        if_else(str_detect(issue_date, "^[0-9]{4}-[0-9]{2}"), ym(issue_date), "")
      ),
      older_deposit = recency != "" & recency < ym(as.Date(paste0(month, "-01")) - 92),
      in_panel = has_product_or_theme & !notice & !preprint
    ) |>
    select(-text) |>
    arrange(desc(month), desc(edat), pmid)
}
# Background intake uses all PubMed entries, including records outside the panel.
# It is a scale comparison, not an estimate of addressable market.
pubmed_background <- function(months, asof, freeze) {
  map(months, function(m) {
    a <- format(first_day(m), "%Y/%m/%d")
    b <- format(last_day(m), "%Y/%m/%d")
    q <- paste0(a, ":", b, "[edat]")
    f <- list(term = q, retmode = "json", retmax = "0")
    key <- paste("background", revkey(m, asof, freeze), m, sep = "/")
    r <- decode(pm_api("esearch", f, key), FALSE)$esearchresult
    stopif(is.null(r$count) || as.numeric(r$count) < 1, "Invalid PubMed denominator for ", m)
    tibble(
      month = m,
      all_pubmed = as.integer(r$count),
      translation = scalar(r$querytranslation, "")
    )
  }) |>
    bind_rows()
}

# USAspending contracts, NSF awards and supplier aliases -------------------

# Restrict the contract panel to two consistent awarding departments and one PSC.
# Transaction amounts include negative modifications. Never sum award ceilings.
usa_base <- "https://api.usaspending.gov/api/v2/search/"
departments <- c("Department of Health and Human Services", "Department of Veterans Affairs")
usa_fields <- c(
  "Award ID",
  "Recipient Name",
  "Action Date",
  "Transaction Amount",
  "Awarding Agency",
  "Awarding Sub Agency",
  "Transaction Description",
  "product_or_service_code",
  "Award Type",
  "Recipient UEI",
  "Mod"
)
contract_filters <- function(m) {
  list(
    time_period = list(list(
      start_date = as.character(first_day(m)),
      end_date = as.character(last_day(m))
    )),
    award_type_codes = c("A", "B", "C", "D"),
    psc_codes = list("6640"),
    agencies = lapply(departments, function(x) list(type = "awarding", tier = "toptier", name = x))
  )
}

pull_usa_month <- function(m, rev) {
  f <- contract_filters(m)
  lookup <- function(endpoint, params = list(), page = 0L) {
    b <- c(list(filters = f), params)
    k <- paste("usa", rev, m, endpoint, page, sep = "/")
    decode(fetch(k, paste0(usa_base, endpoint, "/"), post = b, spacing = .5))
  }
  tot <- lookup("spending_over_time", list(group = "month"))$results
  n <- lookup("spending_by_transaction_count")$results$contracts
  stopif(
    is.null(n) || !is.data.frame(tot) || n < 1 || nrow(tot) != 1,
    "Missing USAspending data for ",
    m
  )
  net <- tot$aggregated_amount[1]
  read_pages <- function(sort_field, size) {
    map(seq_len(ceiling(n / size)), function(i) {
      r <- lookup(
        "spending_by_transaction",
        list(page = i, limit = size, fields = usa_fields, sort = sort_field, order = "desc"),
        if (sort_field == "Transaction Amount") i else paste0("alt", i)
      )
      stopif(r$page_metadata$page != i || !is.data.frame(r$results), "USAspending paging failed")
      r$results
    }) |>
      bind_rows()
  }
  rows <- read_pages("Transaction Amount", 100L)
  action_key <- c("generated_internal_id", "Mod", "Action Date")
  # A tied value on a page edge can repeat one record and omit a different record of
  # equal size. Re-query by award ID on a different grid. Never just drop repeats.
  if (anyDuplicated(rows[action_key]) > 0) {
    message("Rechecking tied pages in ", m)
    rows <- read_pages("Award ID", 93L)
  }
  stopif(anyDuplicated(rows[action_key]) > 0, "Contract action key collision. Review ", m)
  require_cols(rows, c(usa_fields, "generated_internal_id"))
  x <- rows |>
    transmute(
      month = m,
      action = `Action Date`,
      department = if_else(`Awarding Agency` == departments[1], "HHS", "VA"),
      agency = `Awarding Sub Agency`,
      psc = product_or_service_code,
      award_id = `Award ID`,
      mod = Mod,
      award_type = `Award Type`,
      recipient = clean(`Recipient Name`),
      uei = `Recipient UEI`,
      obligation = as.numeric(`Transaction Amount`),
      description = clean(`Transaction Description`),
      key = generated_internal_id,
      url = paste0("https://www.usaspending.gov/award/", generated_internal_id)
    )
  same_month(x$action, m)
  stopif(
    any(!rows[["Awarding Agency"]] %in% departments) || any(!x$psc %in% "6640") || nrow(x) != n,
    "USAspending filter or record count mismatch in ",
    m
  )
  stopif(
    anyNA(x$obligation) || abs(sum(x$obligation) - net) > .015,
    "USAspending transactions do not tie to spending_over_time in ",
    m,
    ". Rerun in fresh cache."
  )
  message("HHS + VA   ", m, "   ", n, " actions   $", round(net))
  list(
    data = x,
    audit = tibble(month = m, api_actions = n, api_net = net, rebuild = sum(x$obligation))
  )
}

pull_usa <- function(months, asof, freeze_before) {
  m <- map(rev(months), function(m) pull_usa_month(m, revkey(m, asof, freeze_before)))
  list(data = bind_rows(map(m, "data")), audit = bind_rows(map(m, "audit")))
}
# Records are grouped by NSF Award Search date, not grant start date. Cumulative dollars are
# deliberately separated from the monthly count and do not represent transaction flows.
nsf_url <- "https://www.research.gov/awardapi-service/v1/awards.json"
nsf_slice <- function(a, b, rev) {
  q <- list(
    dateStart = format(a, "%m/%d/%Y"),
    dateEnd = format(b, "%m/%d/%Y"),
    rpp = "1000",
    offset = "0",
    printFields = "id,date,title,agency,transType,awardeeName,fundsObligatedAmt,estimatedTotalAmt,program"
  )
  j <- decode(fetch(paste("nsf0", rev, a, b, sep = "/"), nsf_url, query = q, spacing = .6))
  stopif(is.null(j$response), "Invalid NSF API reply")
  x <- j$response$award
  n <- j$response$metadata$totalCount
  stopif(
    is.null(n) || !identical(as.integer(j$response$metadata$offset), 0L),
    "Missing NSF count or wrong offset"
  )
  if (n == 0) {
    return(tibble())
  }
  stopif(!is.data.frame(x) || nrow(x) != min(1000, n), "NSF response size mismatch")
  if (n > 1000) {
    stopif(a == b, "NSF day at page ceiling")
    mid <- a + floor(as.numeric(b - a) / 2)
    whole <- bind_rows(nsf_slice(a, mid, rev), nsf_slice(mid + 1, b, rev))
    stopif(
      nrow(whole) != n,
      "NSF split changed during collection. Check agency scope and date filters."
    )
    return(whole)
  }
  require_cols(
    x,
    c("id", "date", "agency", "title", "transType", "awardeeName", "fundsObligatedAmt")
  )
  if (!"program" %in% names(x)) {
    x$program <- NA_character_
  }
  if (!"estimatedTotalAmt" %in% names(x)) {
    x$estimatedTotalAmt <- NA_real_
  }
  y <- x |>
    transmute(
      id = as.character(id),
      award_date = as.Date(date, "%m/%d/%Y"),
      month = ym(award_date),
      agency,
      transaction = transType,
      org = awardeeName,
      title = clean(title),
      program = clean(program),
      estimated_cost = as.numeric(estimatedTotalAmt),
      cumulative_obligations = as.numeric(fundsObligatedAmt),
      mri = str_detect(
        paste(title, program),
        regex("(^|[ :])MRI[ :\\-]|Major Research Instrumentation", TRUE)
      ) &
        !str_detect(title, regex("magnetic resonance", TRUE)) |
        str_detect(program, regex("Major Research Instrumentation", TRUE)),
      url = paste0("https://www.nsf.gov/awardsearch/showAward?AWD_ID=", id)
    )
  stopif(anyNA(y$award_date) || any(y$award_date < a | y$award_date > b), "NSF ignored date window")
  y
}

pull_nsf <- function(months, asof, freeze_before) {
  parts <- map(rev(months), function(m) {
    x <- nsf_slice(first_day(m), last_day(m), revkey(m, asof, freeze_before))
    y <- if (nrow(x)) filter(x, agency == "NSF") else x
    message("NSF ", m, "    ", nrow(y), " records")
    list(data = y, audit = tibble(month = m, response_records = nrow(x), records = nrow(y)))
  })
  out <- bind_rows(map(parts, "data"))
  check_unique(out, "id")
  list(data = out, audit = bind_rows(map(parts, "audit")))
}

norm_name <- function(x) {
  clean(gsub("[^A-Z0-9]+", " ", toupper(iconv(x, "UTF-8", "ASCII//TRANSLIT", sub = ""))))
}
tag_suppliers <- function(vendors, map) {
  # Exact aliases or anchored name fragments at a word boundary, applied once per vendor.
  v <- unique(vendors)
  labels <- norm_name(v)
  matches <- map_chr(labels, function(n) {
    k <- which(
      n == map$norm | (map$Mode == "Prefix" & startsWith(paste0(n, " "), paste0(map$norm, " ")))
    )
    if (length(k) == 0) {
      return("Unmapped")
    }
    stopif(length(unique(map$Supplier[k])) > 1, "Ambiguous vendor mapping: ", n)
    map$Supplier[k[1]]
  })
  tibble(vendor = v, supplier = matches)
}

supplier_map <- function(tab) {
  tab |>
    filter(Enabled == "Yes") |>
    mutate(Aliases = map(Aliases, terms_of)) |>
    unnest_longer(Aliases) |>
    mutate(norm = norm_name(Aliases))
}
