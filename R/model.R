as_triplet <- function(counts) {
  cells <- Matrix::summary(counts)
  slam::simple_triplet_matrix(cells$i, cells$j, cells$x, nrow(counts), ncol(counts),
                              dimnames(counts))
}

top_words <- function(beta, n = 10L) {
  n <- min(n, ncol(beta))
  vapply(seq_len(nrow(beta)), function(i) {
    colnames(beta)[head(order(-beta[i, ], colnames(beta), method = 'radix'), n)]
  }, character(n))
}

npmi <- function(words, present) {
  pairs <- utils::combn(words, 2L)
  n <- nrow(present)
  marginal <- Matrix::colSums(present[, words, drop = FALSE]) / n
  joint <- Matrix::colSums(present[, pairs[1L, ], drop = FALSE] *
                            present[, pairs[2L, ], drop = FALSE]) / n
  scores <- rep(-1, length(joint))
  observed <- joint > 0 & joint < 1
  scores[joint == 1] <- 1
  scores[observed] <- log(joint[observed] /
    (marginal[pairs[1L, observed]] * marginal[pairs[2L, observed]])) / -log(joint[observed])
  mean(scores)
}

match_topics <- function(a, b) {
  stopifnot(ncol(a) == ncol(b))
  k <- ncol(a)
  overlap <- vapply(seq_len(k), function(j) {
    vapply(seq_len(k), function(i) {
      length(intersect(a[, i], b[, j])) / length(union(a[, i], b[, j]))
    }, numeric(1L))
  }, numeric(k))
  dim(overlap) <- c(k, k)
  alignment <- as.integer(clue::solve_LSAP(overlap, maximum = TRUE))
  list(alignment = alignment, similarity = mean(overlap[cbind(seq_len(k), alignment)]),
       overlap = overlap)
}

fit_grid <- function(train, validation, ks = c(4L, 6L, 8L, 10L, 12L),
                     seeds = c(17L, 41L, 73L, 101L)) {
  stopifnot(identical(colnames(train), colnames(validation)), length(seeds) > 1L,
            nrow(train) > 0L, nrow(validation) > 0L, min(ks) >= 2L)
  triplet <- as_triplet(train)
  present <- validation > 0
  fits <- diagnostics <- vector('list', length(ks))
  for (i in seq_along(ks)) {
    k <- ks[i]
    message('Fitting ', k, ' topics across ', length(seeds), ' seeds')
    runs <- lapply(seeds, function(seed) {
      model <- topicmodels::LDA(triplet, k = k, method = 'VEM',
                               control = list(seed = seed, alpha = 0.1, estimate.alpha = FALSE,
                                              estimate.beta = TRUE, var = list(iter.max = 30L, tol = 1e-6),
                                              em = list(iter.max = 150L, tol = 1e-4)))
      beta <- topicmodels::posterior(model)$terms
      words <- top_words(beta)
      ranks <- seq_len(nrow(words))
      ids <- rep(seq_len(k), each = length(ranks))
      terms <- data.frame(seed = seed, topic = ids, rank = rep(ranks, k), word = as.vector(words),
                          probability = beta[cbind(ids, match(as.vector(words), colnames(beta)))])
      coherence <- apply(words, 2L, npmi, present = present)
      list(model = model, words = words, terms = terms, coherence = coherence, seed = seed)
    })
    scores <- vapply(runs, function(x) mean(x$coherence), numeric(1L))
    pairs <- utils::combn(seq_along(runs), 2L)
    by_pair <- apply(pairs, 2L, function(index) {
      match_topics(runs[[index[1L]]]$words, runs[[index[2L]]]$words)$similarity
    })
    overlaps <- matrix(0, length(runs), length(runs))
    overlaps[t(pairs)] <- by_pair
    overlaps <- overlaps + t(overlaps)
    medoid <- order(-rowSums(overlaps), -scores, seeds)[1L]
    diagnostics[[i]] <- data.frame(k, coherence = mean(scores), coherence_sd = sd(scores),
                                    stability = mean(by_pair), pairs = length(by_pair),
                                    seed = seeds[medoid])
    fits[[i]] <- list(representative = runs[[medoid]],
                      topic_words = do.call(rbind, lapply(runs, `[[`, 'terms')),
                      runs = data.frame(k, seed = seeds, coherence = scores,
                                        representative = seq_along(seeds) == medoid),
                      pairs = data.frame(k, seed_a = seeds[pairs[1L, ]],
                                         seed_b = seeds[pairs[2L, ]], jaccard = by_pair))
  }
  diagnostics <- do.call(rbind, diagnostics)
  chosen <- with(diagnostics, order(-coherence, -stability, k)[1L])
  diagnostics$selected <- seq_along(ks) == chosen
  list(selected = fits[[chosen]]$representative, diagnostics = diagnostics,
       topic_words = fits[[chosen]]$topic_words,
       runs = do.call(rbind, lapply(fits, `[[`, 'runs')),
       pairs = do.call(rbind, lapply(fits, `[[`, 'pairs')))
}

pair_rules <- function(counts, support = 0.01, confidence = 0.5) {
  stopifnot(nrow(counts) > 0L, support > 0, support <= 1,
            confidence > 0, confidence <= 1)
  n <- nrow(counts)
  present <- 1 * (counts > 0)
  marginal <- Matrix::colSums(present)
  terms <- which(marginal / n >= support)
  co <- Matrix::summary(Matrix::crossprod(present[, terms, drop = FALSE]))
  # Sparse crossproducts store one triangle, so add the reverse direction explicitly.
  co <- co[co$i != co$j & co$x / n >= support, ]
  lhs <- c(terms[co$i], terms[co$j])
  rhs <- c(terms[co$j], terms[co$i])
  count <- rep(co$x, 2L)
  conf <- count / marginal[lhs]
  lift <- conf / (marginal[rhs] / n)
  leverage <- count / n - (marginal[lhs] / n) * (marginal[rhs] / n)
  rules <- data.frame(lhs = colnames(counts)[lhs], rhs = colnames(counts)[rhs], count,
                      support = count / n, confidence = conf, lift, leverage)
  rules <- rules[rules$confidence >= confidence & rules$lift > 1, ]
  rules[order(-rules$lift, -rules$count, rules$lhs, method = 'radix'), ]
}

profile_topics <- function(theta, group) {
  rows <- split(seq_len(nrow(theta)), group)
  shares <- do.call(rbind, lapply(rows, function(i) colMeans(theta[i, , drop = FALSE])))
  data.frame(group = rep(names(rows), each = ncol(theta)),
             topic = rep(seq_len(ncol(theta)), times = length(rows)),
             tweets = rep(lengths(rows), each = ncol(theta)),
             share = as.vector(t(shares)),
             pooled = rep(colMeans(theta), times = length(rows)), row.names = NULL)
}
