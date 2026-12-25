read_csv_table <- function(path) {
  connection <- file(path, open = "rb")
  on.exit(close(connection), add = TRUE)
  bytes <- readBin(connection, what = "raw", n = file.info(path)$size)
  if (!length(bytes)) stop("The CSV file is empty.")
  raw_text <- rawToChar(bytes)
  text <- suppressWarnings(iconv(raw_text, from = "UTF-8", to = "UTF-8", sub = NA_character_))
  encoding <- "UTF-8"
  if (is.na(text)) {
    encoding <- "CP1252"
    text <- suppressWarnings(iconv(raw_text, from = encoding, to = "UTF-8", sub = NA_character_))
    if (is.na(text)) stop("Cannot decode the CSV as UTF-8 or Windows-1252. Save it as UTF-8 CSV.")
    warning("Reading Windows-1252 text. UTF-8 CSV is recommended for the public dataset.", call. = FALSE)
  }
  text <- sub("^\ufeff", "", text)
  header <- sub("\r$", "", strsplit(text, "\n", fixed = TRUE)[[1L]][1L])
  delimiters <- c(",", ";")
  widths <- vapply(delimiters, function(separator) {
    tryCatch(length(scan(text = header, what = "", sep = separator, quote = "\"",
                         comment.char = "", quiet = TRUE)), error = function(e) 0L)
  }, integer(1))
  if (max(widths) < 2L || sum(widths == max(widths)) != 1L) {
    stop("Cannot identify a unique comma/semicolon separator from the CSV header.")
  }
  separator <- delimiters[which.max(widths)]
  if (!endsWith(text, "\n")) text <- paste0(text, "\n")
  x <- read.csv(text = text, sep = separator, check.names = FALSE,
                stringsAsFactors = FALSE, colClasses = "character",
                na.strings = c("", "NA"), encoding = "UTF-8")
  attr(x, "source_encoding") <- encoding
  attr(x, "source_separator") <- separator
  x
}

parse_match_dates <- function(value) {
  value <- trimws(as.character(value))
  value[is.na(value) | value == ""] <- NA_character_
  # Accept unambiguous year-first export dates; do not guess day/month order.
  normalized <- gsub(".", "-", value, fixed = TRUE)
  normalized <- sub("[ T][0-9]{1,2}:[0-9]{2}(:[0-9]{2})?$", "", normalized)
  has_date <- !is.na(normalized)
  valid_format <- grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}$", normalized)
  if (any(has_date & !valid_format)) {
    bad <- which(has_date & !valid_format)
    stop("Unrecognized date format at data rows ", paste(head(bad, 8L), collapse = ", "),
         ". Use YYYY-MM-DD or year-first YYYY.MM.DD, optionally followed by a time.")
  }
  parsed <- as.Date(normalized, format = "%Y-%m-%d")
  if (any(has_date & (is.na(parsed) | format(parsed, "%Y-%m-%d") != normalized))) {
    stop("Invalid calendar date in the Date column.")
  }
  parsed
}

column_aliases <- function() {
  c(
    "Home team" = "home_team", "Away team" = "away_team", "Winner" = "winner",
    "Home goals" = "home_goals", "Away goals" = "away_goals",
    "Home team UEFA coefficient" = "uefa_home", "Away team UEFA coefficient" = "uefa_away",
    "home_tm_value_eur" = "gk_home", "away_tm_value_eur" = "gk_away",
    "Extended home" = "extended_home", "First kicker" = "first_kicker",
    "Last goal" = "last_scorer", "uefa_last_goal_minute" = "last_goal_minute",
    "Date" = "date", "Season" = "season", "Competition" = "competition",
    "Round" = "round", "orig_row_id" = "match_id",
    "uefa_last_goal_time" = "last_goal_clock"
  )
}

canonical_columns <- function(x) {
  names(x) <- sub("^\ufeff", "", names(x))
  aliases <- column_aliases()
  for (from in intersect(names(aliases), names(x))) {
    to <- unname(aliases[from])
    if (to %in% names(x)) stop("Both source and canonical columns supplied: ", from, "/", to)
    names(x)[names(x) == from] <- to
  }
  if (anyDuplicated(names(x))) stop("Duplicate CSV column names.")
  x
}

parse_numeric <- function(x, name, euro = FALSE) {
  text <- trimws(as.character(x))
  missing <- is.na(text) | tolower(text) %in% c("", "na", "n/a", "unknown", "-")
  text[missing] <- NA_character_
  if (euro) {
    text <- tolower(gsub("[€[:space:]]", "", text))
    commas <- !is.na(text) & grepl(",", text, fixed = TRUE)
    grouped <- grepl("^[0-9]{1,3}(,[0-9]{3})+(\\.[0-9]+)?[mk]?$", text)
    if (any(commas & !grouped)) stop("Ambiguous comma-formatted currency in ", name,
      "; use numeric euro amounts with decimal points.")
    text <- gsub(",", "", text, fixed = TRUE)
    multiplier <- ifelse(grepl("m$", text), 1e6, ifelse(grepl("k$", text), 1e3, 1))
    text <- sub("[mk]$", "", text)
  } else multiplier <- rep(1, length(text))
  out <- suppressWarnings(as.numeric(text)) * multiplier
  bad <- !missing & (!is.finite(out) | is.na(out))
  if (any(bad)) stop("Non-numeric values in ", name, " at data rows ",
                     paste(head(which(bad), 8L), collapse = ", "), call. = FALSE)
  out
}

read_shootouts <- function(path) {
  if (!file.exists(path)) stop("Data file not found: ", path,
    ". Add the observed data as CSV; see data/README.md.", call. = FALSE)
  x <- read_csv_table(path)
  x <- canonical_columns(x)
  if (!nrow(x)) stop("The CSV contains no observed matches. The template is header-only.")
  required <- c("home_team", "away_team", "winner", "home_goals", "away_goals",
    "uefa_home", "uefa_away", "gk_home", "gk_away", "extended_home",
    "first_kicker", "last_scorer", "last_goal_minute")
  missing <- setdiff(required, names(x))
  if (length(missing)) stop("Missing CSV columns: ", paste(missing, collapse = ", "))
  for (name in intersect(c("match_id", "home_team", "away_team", "winner", "first_kicker",
                           "last_scorer", "competition", "round", "season", "last_goal_clock"), names(x))) {
    x[[name]] <- trimws(x[[name]])
    x[[name]][!is.na(x[[name]]) & x[[name]] == ""] <- NA_character_
  }
  for (name in c("home_goals", "away_goals", "uefa_home", "uefa_away",
                 "extended_home", "last_goal_minute")) x[[name]] <- parse_numeric(x[[name]], name)
  for (name in c("gk_home", "gk_away")) x[[name]] <- parse_numeric(x[[name]], name, euro = TRUE)
  for (name in c("home_goals", "away_goals", "uefa_home", "uefa_away", "gk_home", "gk_away")) {
    if (any(x[[name]] < 0, na.rm = TRUE)) stop("Negative values in ", name)
  }
  for (name in c("home_goals", "away_goals")) {
    if (any(x[[name]] != floor(x[[name]]), na.rm = TRUE)) stop("Non-integer scores in ", name)
  }
  if (any(is.na(x$home_team) | is.na(x$away_team) | x$home_team == x$away_team)) {
    stop("Each match must identify two different teams.")
  }
  if (!"match_id" %in% names(x) || all(is.na(x$match_id))) {
    x$match_id <- paste0("match-", seq_len(nrow(x)))
  }
  if (anyNA(x$match_id) || anyDuplicated(x$match_id)) stop("match_id must be non-missing and unique.")
  for (name in c("date", "season", "competition", "round", "last_goal_clock")) {
    if (!name %in% names(x)) x[[name]] <- NA_character_
  }
  x$date <- parse_match_dates(x$date)
  x$source_row <- seq_len(nrow(x))
  x
}
