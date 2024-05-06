annual_totals <- function(annual) {
  years <- sort(unique(annual$year))
  data.frame(year = years, tweets = vapply(years, function(y) sum(annual$tweets[annual$year == y]), numeric(1L)),
             active = vapply(years, function(y) sum(annual$year == y & annual$tweets > 0), integer(1L)))
}

aligned_overlap <- function(topic_words, reference) {
  sets <- lapply(split(topic_words, topic_words$seed), function(rows) {
    rows <- rows[order(rows$topic, rows$rank), ]
    matrix(rows$word, nrow = max(rows$rank))
  })
  anchor <- sets[[as.character(reference)]]
  stopifnot(!is.null(anchor), length(sets) > 1L)
  others <- sets[names(sets) != as.character(reference)]
  aligned <- lapply(others, function(words) {
    fit <- match_topics(anchor, words)
    fit$overlap[, fit$alignment, drop = FALSE]
  })
  mean_overlap <- Reduce('+', aligned) / length(aligned)
  rows <- expand.grid(reference_topic = seq_len(nrow(mean_overlap)),
                      aligned_topic = seq_len(ncol(mean_overlap)))
  rows$mean_jaccard <- as.vector(mean_overlap)
  rows
}

preprocessing_examples <- function(tweets) {
  patterns <- c('^RT @', '#[[:alpha:]]', 'https?://')
  display <- gsub('https?://[^[:space:]|]+', '[link]', tweets$text, perl = TRUE)
  take <- integer()
  for (pattern in patterns) {
    eligible <- which(grepl(pattern, tweets$text) & nchar(display) >= 48 & nchar(display) <= 87 &
                        !tweets$source %in% tweets$source[take] & grepl('^[ -~]+$', display))
    if (!length(eligible)) next
    take <- c(take, eligible[1L])
  }
  clean <- vapply(tokenize(tweets$text[take]), paste, character(1L), collapse = ' ')
  data.frame(source = tweets$source[take], date = as.Date(tweets$timestamp[take], tz = 'UTC'),
             before = display[take], after = clean, stringsAsFactors = FALSE)
}

daily_tweet_counts <- function(tweets) {
  days <- seq(as.Date('2014-01-01'), as.Date('2014-12-31'), by = 'day')
  dates <- as.character(as.Date(tweets$timestamp, tz = 'UTC'))
  daily <- as.data.frame(table(date = factor(dates, levels = as.character(days)),
                                  source = tweets$source), stringsAsFactors = FALSE)
  names(daily)[3L] <- 'tweets'
  stopifnot(sum(daily$tweets) == nrow(tweets))
  daily
}

visual_data <- function(prepared, grid) {
  tweets <- prepared$tweets
  term_count <- Matrix::colSums(prepared$counts)
  terms <- head(order(-term_count, names(term_count), method = 'radix'), 100L)
  words <- data.frame(term = names(term_count)[terms], count = unname(term_count[terms]))
  list(daily_counts = daily_tweet_counts(tweets), word_counts = words,
       preprocessing_examples = preprocessing_examples(tweets),
       topic_word_ranks = subset(grid$topic_words, seed == grid$selected$seed),
       topic_jaccard = aligned_overlap(grid$topic_words, grid$selected$seed))
}
