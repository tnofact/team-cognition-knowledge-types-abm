# Task environment: n_types situation types, each a pattern of n_features binary
# features (-1/+1) with a required response on n_response_dims binary dimensions.
# Types differ on at least min_type_distance features. In each confusable pair,
# the second type is rewritten to differ from the first on confusable_feature_distance
# features and on at least confusable_response_distance response dimensions.

create_environment <- function(p) {
  set.seed(p$seed_environment)
  nf <- p$n_features; nr <- p$n_response_dims; nt <- p$n_types

  # Situation templates
  sit <- matrix(NA, nrow = nt, ncol = nf)
  base <- sample(c(-1, 1), nf, replace = TRUE)
  n_flip <- max(p$min_type_distance, 2)
  sit[1, ] <- base
  for (k in 2:nt) {
    valid <- FALSE; attempt <- 0
    while (!valid && attempt < 5000) {
      attempt <- attempt + 1
      candidate <- base
      flip <- sample(seq_len(nf), n_flip, replace = FALSE)
      candidate[flip] <- candidate[flip] * -1
      dist <- apply(sit[1:(k - 1), , drop = FALSE], 1, function(x) sum(candidate != x))
      valid <- all(dist >= p$min_type_distance)
    }
    if (!valid) warning(sprintf("No valid situation template for type %d", k))
    sit[k, ] <- candidate
  }

  # Response templates (all distinct)
  rsp <- matrix(NA, nrow = nt, ncol = nr)
  rsp[1, ] <- sample(c(-1, 1), nr, replace = TRUE)
  for (k in 2:nt) {
    valid <- FALSE; attempt <- 0
    while (!valid && attempt < 1000) {
      candidate <- sample(c(-1, 1), nr, replace = TRUE)
      attempt <- attempt + 1
      dist <- apply(rsp[1:(k - 1), , drop = FALSE], 1, function(x) sum(candidate != x))
      valid <- all(dist >= 1)
    }
    rsp[k, ] <- candidate
  }

  # Confusable pairs
  pairs <- matrix(NA_integer_, nrow = 0, ncol = 2)
  n_pairs <- min(p$n_confusable_pairs, floor(nt / 2))
  if (n_pairs > 0) {
    idx <- sample(seq_len(nt))
    pairs <- matrix(idx[seq_len(2 * n_pairs)], ncol = 2, byrow = TRUE)
    for (k in seq_len(n_pairs)) {
      a <- pairs[k, 1]; b <- pairs[k, 2]
      others <- setdiff(seq_len(nt), c(a, b))

      valid <- FALSE; attempt <- 0
      while (!valid && attempt < 5000) {
        attempt <- attempt + 1
        candidate <- sit[a, ]
        flip <- sample(seq_len(nf), p$confusable_feature_distance, replace = FALSE)
        candidate[flip] <- candidate[flip] * -1
        valid <- length(others) == 0 ||
          all(apply(sit[others, , drop = FALSE], 1, function(x) sum(candidate != x)) >= p$min_type_distance)
      }
      if (!valid) warning(sprintf("No valid situation template for confusable pair %d", k))
      sit[b, ] <- candidate

      valid <- FALSE; attempt <- 0
      while (!valid && attempt < 5000) {
        attempt <- attempt + 1
        candidate <- sample(c(-1, 1), nr, replace = TRUE)
        if (sum(candidate != rsp[a, ]) < p$confusable_response_distance) next
        valid <- length(others) == 0 ||
          all(apply(rsp[others, , drop = FALSE], 1, function(x) sum(candidate != x)) >= 1)
      }
      if (!valid) warning(sprintf("No valid response template for confusable pair %d", k))
      rsp[b, ] <- candidate
    }
  }

  list(sit_templates = sit, rsp_templates = rsp, confusable_pairs = pairs,
       n_types = nt, n_features = nf, n_response_dims = nr)
}
