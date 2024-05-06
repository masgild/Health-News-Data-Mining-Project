source('R/analysis.R')

near <- function(x, y, tolerance = 1e-10) {
  stopifnot(isTRUE(all.equal(unname(x), unname(y), tolerance = tolerance)))
}

expect_error <- function(expr, pattern) {
  actual <- tryCatch({ force(expr); '' }, error = conditionMessage)
  stopifnot(grepl(pattern, actual))
}

legacy <- rawToChar(as.raw(c(0x49, 0x74, 0x92, 0x73)))
records <- parse_feed(c(
  '586266658731388929|Wed Jan 01 00:00:00 +0000 2014|"A title | a subtitle',
  paste0('586266658731388928|Tue Dec 31 23:59:59 +0000 2013|', legacy),
  '586266658731388927|Wed Jan 01 00:07:00 +0000 2014|Caf\u00e9'
), 'Test Outlet')
stopifnot(identical(records$id, c('586266658731388929', '586266658731388928', '586266658731388927')),
          identical(records$text, c('"A title | a subtitle', 'It\u2019s', 'Caf\u00e9')),
          identical(records$legacy_encoding, c(FALSE, TRUE, FALSE)),
          identical(format(records$timestamp, '%Y', tz = 'UTC'), c('2014', '2013', '2014')))
expect_error(parse_feed('missing separators', 'Test Outlet'), 'malformed record')
expect_error(parse_feed('1|Wed Feb 30 00:00:00 +0000 2014|News', 'Test Outlet'), 'invalid UTC timestamp')
expect_error(parse_feed('1|Wed Jan 01 00:00:00 +0100 2014|News', 'Test Outlet'), 'invalid UTC timestamp')

selection <- select_year(records, min_tweets = 2L)
stopifnot(nrow(selection$tweets) == 2L, selection$audit$all_years == 3L,
          selection$audit$in_year == 2L, selection$audit$included)
stopifnot(nrow(select_year(records, min_tweets = 3L)$tweets) == 0L)
feeds <- read_manifest()
stopifnot(feeds$file[feeds$source == 'Good Health'] == 'goodhealth.txt',
          feeds$file[feeds$source == 'LA Times Health'] == 'latimeshealth.txt')
manifest <- tempfile(fileext = '.csv')
write.csv(rbind(feeds, feeds[1L, ]), manifest, row.names = FALSE)
expect_error(read_manifest(manifest), 'Duplicated')
unlink(manifest)

words <- tokenize(c('RT @editor: #Ebola Ebola\u2019s www.example.org/a|outbreak and https://t.co/x', 'RT'))
stopifnot(identical(words[[1L]], c('ebola', 'ebola', 'outbreak')), !length(words[[2L]]))
cleaned <- tokenize(c("Don't panic: we're ready, you’ve tested it. http https https://example.com/click",
                      "Reuters can't report until doctors' results arrive."))
stopifnot(identical(cleaned[[1L]], c('panic', 'ready', 'tested')),
          identical(cleaned[[2L]], c('reuters', 'report', 'doctors', 'results', 'arrive')))
counts <- count_words(words, c('aa', 'bb'))
stopifnot(identical(rownames(counts), c('aa', 'bb')), counts['aa', 'ebola'] == 2,
          sum(counts['bb', ]) == 0)
near(as.matrix(as_triplet(counts)), as.matrix(counts))
vocab_fixture <- count_words(list(c('train', 'seen'), 'train', 'extra', 'extra'), letters[1:4])
stopifnot(identical(choose_vocabulary(vocab_fixture[1:2, ], min_df = 1, max_share = 1), c('train', 'seen')))
parts <- stratified_split(rep(LETTERS[1:2], each = 10L), seed = 99L)
stopifnot(identical(parts, stratified_split(rep(LETTERS[1:2], each = 10L), seed = 99L)),
          length(parts$validation) == 4L, !length(intersect(parts$train, parts$validation)),
          sum(parts$validation <= 10L) == 2L)

bin <- count_words(list(c('aa', 'bb'), c('aa', 'bb'), 'cc', 'cc'), letters[1:4]) > 0
near(npmi(c('aa', 'bb'), bin), 1)
near(npmi(c('aa', 'cc'), bin), -1)
a <- cbind(c('ebola', 'outbreak', 'africa'), c('law', 'insurance', 'care'))
b <- cbind(a[, 2L], c('ebola', 'outbreak', 'liberia'))
alignment <- match_topics(a, b)
stopifnot(identical(alignment$alignment, c(2L, 1L)), identical(dim(alignment$overlap), c(2L, 2L)))
near(alignment$similarity, 0.75)

basket <- count_words(list(c('aa', 'aa', 'bb'), c('aa', 'bb'), 'aa', 'cc'), letters[1:4])
rules <- pair_rules(basket, support = 0.25)
stopifnot(nrow(rules) == 2L, all(rules$count == 2L), all(rules$support == 0.5),
          nrow(pair_rules(basket, support = 0.75)) == 0L)
near(rules$confidence[rules$lhs == 'aa'], 2 / 3)
near(rules$lift, rep(4 / 3, 2))
near(rules$leverage, rep(0.125, 2))
profile <- profile_topics(matrix(c(0.1, 0.9, 0.5, 0.5, 0.6, 0.4), ncol = 2L, byrow = TRUE), c('A', 'A', 'B'))
near(profile$share, c(0.3, 0.7, 0.6, 0.4))
near(profile$pooled, rep(c(0.4, 0.6), 2))

cat('Passed parser, corpus selection, sparse counts, split, coherence, topic matching, rules and profile tests.\n')
