source('R/data.R')
source('R/model.R')
source('R/visual-data.R')

prepare_analysis <- function(cache = file.path('.cache', snapshot)) {
  corpus <- load_corpus(cache = cache)
  selection <- select_year(corpus)
  tweets <- selection$tweets
  counts <- count_words(tokenize(tweets$text), tweets$id)
  split <- stratified_split(tweets$source)
  vocabulary <- choose_vocabulary(counts[split$train, , drop = FALSE])
  if (length(vocabulary) < 10L) stop('Not enough training terms for the topic model')
  model_counts <- counts[, vocabulary, drop = FALSE]
  modeled <- Matrix::rowSums(model_counts) > 0
  train <- split$train[modeled[split$train]]
  validation <- split$validation[modeled[split$validation]]
  list(tweets = tweets, audit = selection$audit, counts = counts,
       model_counts = model_counts, train = train, validation = validation,
       split = split, corpus = corpus)
}

analyze <- function(prepared, ks = c(4L, 6L, 8L, 10L, 12L), seeds = c(17L, 41L, 73L, 101L)) {
  with(prepared, {
    train_counts <- model_counts[train, , drop = FALSE]
    validation_counts <- model_counts[validation, , drop = FALSE]
    grid <- fit_grid(train_counts, validation_counts, ks, seeds)
    selected <- grid$selected
    k <- ncol(selected$words)
    theta <- topicmodels::posterior(selected$model, newdata = as_triplet(validation_counts),
                                    control = list(alpha = 0.1, estimate.alpha = FALSE))$topics
    stopifnot(identical(rownames(theta), tweets$id[validation]),
              all(abs(rowSums(theta) - 1) < 1e-8))
    outlet_profile <- profile_topics(theta, tweets$source[validation])
    month_profile <- profile_topics(theta, tweets$month[validation])
    topics <- data.frame(topic = seq_len(k),
                         top_terms = apply(selected$words, 2L, paste, collapse = ', '),
                         coherence = selected$coherence, pooled_share = colMeans(theta),
                         equal_outlet_share = as.numeric(tapply(outlet_profile$share, outlet_profile$topic, mean)))
    months <- format(seq(as.Date('2014-01-01'), by = 'month', length.out = 12L), '%Y-%m')
    monthly <- as.data.frame(table(month = factor(tweets$month, levels = months), source = tweets$source),
                             stringsAsFactors = FALSE)
    names(monthly)[3L] <- 'tweets'
    ebola <- if ('ebola' %in% colnames(counts)) counts[, 'ebola'] > 0 else rep(FALSE, nrow(tweets))
    monthly$ebola_mentions <- as.integer(table(month = factor(tweets$month[ebola], levels = months),
      source = factor(tweets$source[ebola], levels = sort(unique(tweets$source)))))
    ebola_trend <- do.call(rbind, lapply(split(monthly, monthly$month), function(x) {
      active <- x$tweets > 0
      data.frame(month = x$month[1L], tweets = sum(x$tweets), mentions = sum(x$ebola_mentions),
                 pooled_rate = sum(x$ebola_mentions) / sum(x$tweets),
                 equal_outlet_rate = mean(x$ebola_mentions[active] / x$tweets[active]),
                 active_outlets = sum(active))
    }))
    date <- as.Date(corpus$timestamp, tz = 'UTC')
    annual <- as.data.frame(table(year = format(date, '%Y'), source = corpus$source), stringsAsFactors = FALSE)
    names(annual)[3L] <- 'tweets'
    coverage <- aggregate(cbind(tweets = rep.int(1L, nrow(tweets)),
                               train = as.integer(seq_len(nrow(tweets)) %in% train),
                               validation = as.integer(seq_len(nrow(tweets)) %in% validation)),
                          list(source = tweets$source), sum)
    coverage$without_model_terms <- with(coverage, tweets - train - validation)
    metrics <- data.frame(snapshot = snapshot, raw_tweets = nrow(corpus),
                          raw_sources = nrow(audit), tweets_in_year = sum(audit$in_year),
                          selected_tweets = nrow(tweets), selected_sources = sum(audit$included),
                          train_tweets = length(train), validation_tweets = length(validation),
                          validation_coverage = length(validation) / length(split$validation),
                          excluded_empty = nrow(tweets) - length(train) - length(validation),
                          excluded_train = length(split$train) - length(train),
                          excluded_validation = length(split$validation) - length(validation),
                          median_validation_tokens = median(Matrix::rowSums(validation_counts)),
                          vocabulary = ncol(model_counts), selected_k = k, selected_seed = selected$seed,
                          first_date = min(date), last_date = max(date))
    c(list(study_summary = metrics, source_audit = audit, annual_counts = annual,
         monthly_counts = monthly, ebola_trend = ebola_trend,
         model_coverage = coverage, model_grid = grid$diagnostics,
         model_runs = grid$runs, model_pairs = grid$pairs, topics = topics,
         outlet_profiles = outlet_profile, month_profiles = month_profile,
         association_rules = pair_rules(counts)), visual_data(prepared, grid))
  })
}

write_results <- function(results, output = 'results') {
  dir.create(output, recursive = TRUE, showWarnings = FALSE)
  for (name in names(results)) {
    write.csv(results[[name]], file.path(output, paste0(name, '.csv')), row.names = FALSE)
  }
  invisible(results)
}
