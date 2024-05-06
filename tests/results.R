read_result <- function(name) read.csv(file.path('results', paste0(name, '.csv')))
s <- read_result('study_summary')
audit <- read_result('source_audit')
coverage <- read_result('model_coverage')
annual <- read_result('annual_counts')
monthly <- read_result('monthly_counts')
trend <- read_result('ebola_trend')
grid <- read_result('model_grid')
runs <- read_result('model_runs')
pairs <- read_result('model_pairs')
topics <- read_result('topics')
profiles <- read_result('outlet_profiles')
months <- read_result('month_profiles')
rules <- read_result('association_rules')
daily <- read_result('daily_counts')
words <- read_result('word_counts')
examples <- read_result('preprocessing_examples')
ranks <- read_result('topic_word_ranks')
overlap <- read_result('topic_jaccard')
near <- function(a, b) stopifnot(all(abs(a - b) < 1e-9))

stopifnot(s$raw_tweets == 63326L, s$raw_sources == 16L,
          s$selected_tweets == 25769L, s$selected_sources == 12L,
          sum(audit$all_years) == s$raw_tweets, sum(audit$in_year) == s$tweets_in_year,
          audit$in_year[audit$source == 'Good Health'] == 1435L,
          audit$in_year[audit$source == 'LA Times Health'] == 1062L,
          sum(annual$tweets) == s$raw_tweets, sum(monthly$tweets) == s$selected_tweets,
          nrow(daily) == 365L * s$selected_sources, sum(daily$tweets) == s$selected_tweets,
          max(daily$tweets) > 0L, all(diff(words$count) <= 0L), nrow(examples) == 3L,
          !any(c('http', 'https', 'don', 're') %in% c(words$term, ranks$word)),
          nrow(ranks) == 10L * s$selected_k, all(ranks$seed == s$selected_seed),
          nrow(overlap) == s$selected_k^2L, all(overlap$mean_jaccard >= 0 & overlap$mean_jaccard <= 1),
          nrow(trend) == 12L, sum(trend$mentions) == 3886L,
          sum(trend$mentions) == sum(monthly$ebola_mentions),
          sum(coverage$train) == s$train_tweets, sum(coverage$validation) == s$validation_tweets,
          sum(coverage$without_model_terms) == s$excluded_empty,
          s$excluded_train + s$excluded_validation == s$excluded_empty,
          s$train_tweets + s$validation_tweets + s$excluded_empty == s$selected_tweets,
          s$median_validation_tokens > 0,
          nrow(grid) == 5L, nrow(runs) == 20L, nrow(pairs) == 30L,
          all(grid$pairs == 6L), sum(grid$selected) == 1L,
          grid$k[grid$selected] == s$selected_k, length(topics$topic) == s$selected_k,
          all(lengths(strsplit(topics$top_terms, ', ', fixed = TRUE)) == 10L),
          nrow(profiles) == s$selected_k * s$selected_sources, nrow(months) == 12L * s$selected_k,
          all(grid$stability >= 0 & grid$stability <= 1), all(abs(topics$coherence) <= 1),
          nrow(rules) > 0L, all(rules$support >= 0.01 & rules$confidence >= 0.5 & rules$lift > 1))
near(rules$support, rules$count / s$selected_tweets)
near(trend$pooled_rate, trend$mentions / trend$tweets)
near(trend$equal_outlet_rate, vapply(split(monthly, monthly$month), function(x) {
  active <- x$tweets > 0L
  mean(x$ebola_mentions[active] / x$tweets[active])
}, numeric(1L)))
near(grid$coherence, as.numeric(tapply(runs$coherence, runs$k, mean)))
near(grid$stability, as.numeric(tapply(pairs$jaccard, pairs$k, mean)))
near(tapply(profiles$share, profiles$group, sum), 1)
near(tapply(months$share, months$group, sum), 1)
near(sum(topics$pooled_share), 1)
near(sum(topics$equal_outlet_share), 1)
daily_by_outlet <- tapply(daily$tweets, daily$source, sum)
near(daily_by_outlet, audit$in_year[match(names(daily_by_outlet), audit$source)])
reference_pairs <- subset(pairs, k == s$selected_k & (seed_a == s$selected_seed | seed_b == s$selected_seed))
near(mean(overlap$mean_jaccard[overlap$reference_topic == overlap$aligned_topic]),
     mean(reference_pairs$jaccard))

figure_names <- c('outlet-counts', 'tweet-density-2014', 'outlet-density-ridges',
                  'preprocessing-examples', 'wordcloud-2014', 'lda-schematic',
                  'lda-topic-word-ranks', 'topic-jaccard', 'model-diagnostics',
                  'ebola-mentions', 'outlet-topic-profile', 'association-rule-graph',
                  'outlet-counts-all-years', 'outlets-by-year', 'outlet-ebola-calendar',
                  'topic-by-month', 'outlet-density-facets')
figures <- file.path('Figures', c(paste0(figure_names, '.png'), paste0(figure_names, '.pdf')))
stopifnot(all(file.exists(figures)), all(file.size(figures) > 1024))
marks <- read.csv('Figures/logos/sources.csv', na.strings = '')
stopifnot(setequal(marks$source, audit$source), !anyDuplicated(marks$source),
          all(file.exists(file.path('Figures', 'logos', na.omit(marks$file)))),
          identical(marks$source[is.na(marks$file)], 'Kaiser Health News'))
cat('Passed checks on the full corpus, model grid, topic profiles, rules and figures.\n')
