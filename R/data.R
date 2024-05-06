snapshot <- '6147b6ab17fb3783e29a7d8ea4537e0c4b6ee837'
source_url <- paste0('https://raw.githubusercontent.com/amir-karami/Health-News-Tweets-Data/',
                     snapshot, '/')

read_manifest <- function(path = 'data/sources.csv') {
  feeds <- read.csv(path, colClasses = c('character', 'character', 'character', 'integer'))
  stopifnot(identical(names(feeds), c('file', 'source', 'sha256', 'records')),
            nrow(feeds) > 0L, all(grepl('^[A-Za-z_]+[.]txt$', feeds$file)),
            !anyDuplicated(feeds$file), !anyDuplicated(feeds$source),
            !anyDuplicated(feeds$sha256), all(grepl('^[0-9a-f]{64}$', feeds$sha256)),
            all(feeds$records > 0L))
  feeds
}

fetch_feed <- function(file, sha256, cache = file.path('.cache', snapshot)) {
  dir.create(cache, recursive = TRUE, showWarnings = FALSE)
  path <- file.path(cache, file)
  checksum <- function(path) digest::digest(path, algo = 'sha256', file = TRUE)
  if (file.exists(path) && identical(checksum(path), sha256)) return(path)

  tmp <- tempfile(tmpdir = cache)
  on.exit(unlink(tmp))
  status <- download.file(paste0(source_url, file), tmp, mode = 'wb', quiet = TRUE)
  if (status != 0L || !identical(checksum(tmp), sha256)) {
    stop('Download or checksum failed for ', file, call. = FALSE)
  }
  if (!file.rename(tmp, path)) stop('Could not update cache for ', file, call. = FALSE)
  path
}

parse_utc <- function(x) {
  months <- c('Jan', 'Feb', 'Mar', 'Apr', 'May', 'Jun',
              'Jul', 'Aug', 'Sep', 'Oct', 'Nov', 'Dec')
  shape <- '^(Mon|Tue|Wed|Thu|Fri|Sat|Sun) [A-Z][a-z]{2} [0-9]{2} [0-9]{2}:[0-9]{2}:[0-9]{2} [+]0000 [0-9]{4}$'
  month <- match(substr(x, 5L, 7L), months)
  normalized <- sprintf('%s-%02d-%s %s', substr(x, 27L, 30L), month,
                        substr(x, 9L, 10L), substr(x, 12L, 19L))
  parsed <- as.POSIXct(normalized, format = '%Y-%m-%d %H:%M:%S', tz = 'UTC')
  valid <- grepl(shape, x) & !is.na(month) & !is.na(parsed) &
    format(parsed, '%Y-%m-%d %H:%M:%S', tz = 'UTC') == normalized
  parsed[is.na(valid) | !valid] <- NA
  parsed
}

parse_feed <- function(lines, outlet) {
  # The first two pipes are structure. Quotes and any later pipes are tweet text.
  pattern <- '^([0-9]+)[|]([^|]+)[|](.*)$'
  valid <- grepl(pattern, lines, useBytes = TRUE)
  if (!all(valid)) stop(outlet, ': malformed record at line ', which(!valid)[1L], call. = FALSE)
  id <- sub(pattern, '\\1', lines, useBytes = TRUE)
  timestamp <- parse_utc(sub(pattern, '\\2', lines, useBytes = TRUE))
  if (anyNA(timestamp)) stop(outlet, ': invalid UTC timestamp at line ', which(is.na(timestamp))[1L], call. = FALSE)
  text <- sub(pattern, '\\3', lines, useBytes = TRUE)
  fallback <- is.na(iconv(text, from = 'UTF-8', to = 'UTF-8'))
  text[fallback] <- iconv(text[fallback], from = 'CP1252', to = 'UTF-8')
  if (anyNA(text) || any(!nzchar(trimws(text)))) stop(outlet, ': invalid or empty text', call. = FALSE)
  Encoding(text) <- 'UTF-8'
  data.frame(id, source = outlet, timestamp, text, legacy_encoding = fallback)
}

load_corpus <- function(feeds = read_manifest(), cache = file.path('.cache', snapshot)) {
  pieces <- lapply(seq_len(nrow(feeds)), function(i) {
    path <- fetch_feed(feeds$file[i], feeds$sha256[i], cache)
    # Some feeds have no final newline, and Good Health ends with a blank line.
    lines <- readLines(path, warn = FALSE, encoding = 'unknown')
    lines <- lines[nzchar(lines)]
    if (length(lines) != feeds$records[i]) stop('Unexpected row count in ', feeds$file[i], call. = FALSE)
    parse_feed(lines, feeds$source[i])
  })
  tweets <- do.call(rbind, pieces)
  if (anyDuplicated(tweets$id)) stop('Duplicate tweet IDs in the source files', call. = FALSE)
  tweets
}

select_year <- function(tweets, year = 2014L, min_tweets = 1000L) {
  within_year <- format(tweets$timestamp, '%Y', tz = 'UTC') == as.character(year)
  outlets <- sort(unique(tweets$source), method = 'radix')
  counts <- function(x) tabulate(match(x, outlets), nbins = length(outlets))
  audit <- data.frame(source = outlets, all_years = counts(tweets$source),
                      in_year = counts(tweets$source[within_year]),
                      windows_1252 = counts(tweets$source[tweets$legacy_encoding]))
  audit$included <- audit$in_year >= min_tweets
  audit$reason <- ifelse(audit$included, 'Included',
                         ifelse(audit$in_year == 0L, 'No tweets that year', 'Below outlet threshold'))
  tweets <- tweets[within_year & tweets$source %in% audit$source[audit$included], ]
  tweets$month <- format(tweets$timestamp, '%Y-%m', tz = 'UTC')
  rownames(tweets) <- NULL
  list(tweets = tweets, audit = audit)
}

tokenize <- function(text, stop = c(tm::stopwords('en'), 'amp', 'rt', 'via', 'www')) {
  text <- chartr(intToUtf8(c(0x2018, 0x2019)), "''", text)
  text <- chartr('ABCDEFGHIJKLMNOPQRSTUVWXYZ', 'abcdefghijklmnopqrstuvwxyz', text)
  text <- gsub('(?:https?://|www[.])[^[:space:]|]+|@[a-z0-9_]+', ' ', text, perl = TRUE)
  text <- gsub('\\bhttps?\\b', ' ', text, perl = TRUE)
  text <- gsub("\\b(?:can't|won't|shan't|ain't)\\b", ' not ', text, perl = TRUE)
  text <- gsub("(?<=[a-z])n't\\b", ' not', text, perl = TRUE)
  text <- gsub("(?<=[a-z])'(?:s|re|ve|ll|d|m)\\b", '', text, perl = TRUE)
  words <- regmatches(text, gregexpr('[a-z]{2,}', text, perl = TRUE))
  lapply(words, function(x) x[!x %in% stop])
}

count_words <- function(tokens, ids, vocabulary = NULL) {
  stopifnot(length(tokens) == length(ids), !anyDuplicated(ids))
  if (is.null(vocabulary)) vocabulary <- sort(unique(unlist(tokens)), method = 'radix')
  terms <- match(unlist(tokens, use.names = FALSE), vocabulary)
  keep <- !is.na(terms)
  Matrix::sparseMatrix(i = rep.int(seq_along(tokens), lengths(tokens))[keep],
                       j = terms[keep], x = rep(1, sum(keep)),
                       dims = c(length(ids), length(vocabulary)),
                       dimnames = list(ids, vocabulary))
}

stratified_split <- function(outlet, fraction = 0.2, seed = 2024L) {
  set.seed(seed)
  groups <- split(seq_along(outlet), outlet)
  validation <- sort(unlist(lapply(groups, function(rows) {
    size <- min(length(rows) - 1L, max(1L, floor(fraction * length(rows))))
    rows[sample.int(length(rows), size)]
  }), use.names = FALSE))
  list(train = setdiff(seq_along(outlet), validation), validation = validation)
}

choose_vocabulary <- function(counts, min_df = 10L, max_share = 0.5, max_terms = 3000L) {
  df <- Matrix::colSums(counts > 0)
  boilerplate <- c('can', 'get', 'may', 'new', 'people', 'says', 'video', 'will')
  eligible <- which(df >= min_df & df <= nrow(counts) * max_share & !names(df) %in% boilerplate)
  ranked <- eligible[order(-df[eligible], names(df)[eligible], method = 'radix')]
  names(df)[head(ranked, max_terms)]
}
