# Helper functions. cos_similarity, and encode are adapted from SiRJ
# (Grand, 2020;JAP)

# Cosine similarity between a probe and each row of a matrix
cos_similarity <- function(mem_mat, probe) {
  mem_mat <- as.matrix(mem_mat)
  probe <- as.numeric(probe)
  denom <- sqrt(rowSums(mem_mat^2)) * sqrt(sum(probe^2))
  denom[denom == 0] <- 1e-10
  as.numeric((mem_mat %*% probe) / denom)
}

# Softmax with temperature (higher values give a more peaked distribution)
soft_max <- function(x, temp) {
  shifted <- x - max(x)
  exp(temp * shifted) / sum(exp(temp * shifted))
}

# Each value is retained with probability fidelity and set to 0 otherwise
encode <- function(x, fidelity) {
  x[runif(length(x)) > fidelity] <- 0
  x
}

clamp <- function(x, lo = -1, hi = 1) pmin(pmax(x, lo), hi)

# Observation record: own and received observations are pooled by majority
# sign on each feature (0 if no information or a tie)
pool_observations <- function(o_self, o_other) {
  o_working <- o_self
  for (f in seq_along(o_working)) {
    vals <- c(o_self[f], o_other[, f])
    vals <- vals[abs(vals) > 1e-6]
    o_working[f] <- if (length(vals) == 0) 0 else sign(sum(vals))
  }
  o_working
}

# Working response: own response on expertise dimensions; elsewhere the mean of
# the responses received from teammates, or the own response if none arrived
adopt_responses <- function(p_self, p_other, expertise) {
  p_working <- p_self
  for (d in seq_along(p_working)) {
    if (expertise[d] && abs(p_working[d]) > 1e-6) next
    vals <- p_other[, d]
    vals <- vals[abs(vals) > 1e-6]
    if (length(vals) > 0) p_working[d] <- mean(vals)
  }
  p_working
}

# Response evidence: similarity of the received team response to the agent's own
# response template for each situation type (requires values on 2+ dimensions)
response_evidence <- function(p_other, rsp_templates) {
  team_response <- apply(p_other, 2, function(v) {
    v <- v[abs(v) > 1e-6]
    if (length(v) > 0) mean(v) else 0
  })
  scores <- rep(0, nrow(rsp_templates))
  observed <- abs(team_response) > 1e-6
  if (sum(observed) < 2) return(scores)
  x <- team_response[observed]
  for (k in seq_len(nrow(rsp_templates))) {
    y <- rsp_templates[k, observed]
    nn <- sqrt(sum(x^2)) * sqrt(sum(y^2))
    if (nn > 1e-10) scores[k] <- sum(x * y) / nn
  }
  scores
}

# Situation representation: distribution over situation types from observation
# evidence and, if available, response evidence, weighted by the type prior
compute_beliefs <- function(so_scores, sr_scores, alpha, gamma_r, temperature, type_prior) {
  b <- soft_max(so_scores, temperature)
  if (gamma_r > 0 && !is.null(sr_scores) && any(abs(sr_scores) > 1e-6)) {
    b <- alpha * b + gamma_r * soft_max(sr_scores, temperature)
  }
  b <- b * type_prior
  b / sum(b)
}

# Provisional response: on each gated dimension, the template values weighted by
# the sharpened representation (scaled by generalist_weight outside expertise), plus noise
construct_response <- function(beliefs, rsp_templates, expertise, gate, p) {
  w <- beliefs^p$kappa
  w <- w / sum(w)
  out <- rep(0, ncol(rsp_templates))
  for (d in seq_len(ncol(rsp_templates))) {
    if (!gate[d]) next
    if (expertise[d]) {
      val <- sum(w * rsp_templates[, d])
    } else if (p$generalist_weight > 0) {
      val <- sum(w * rsp_templates[, d]) * p$generalist_weight
    } else {
      next
    }
    out[d] <- clamp(val + rnorm(1, mean = 0, sd = p$sigma_response))
  }
  out
}

# Team response and performance. W holds the working responses (agents x dimensions).
# Correctness: cosine between the team response (mean of non-zero values per
# dimension) and the required response. Decisiveness: mean absolute value of the
# mean working response over dimensions with at least one response.
team_outcomes <- function(W, required) {
  active <- apply(W, 2, function(v) any(abs(v) > 1e-6))
  team_response <- apply(W, 2, function(v) {
    v <- v[abs(v) > 1e-6]
    if (length(v) > 0) mean(v) else 0
  })
  nn <- sqrt(sum(team_response^2)) * sqrt(sum(required^2))
  correctness <- if (nn < 1e-10) 0 else sum(team_response * required) / nn
  decisiveness <- if (any(active)) mean(abs(colMeans(W))[active]) else 0
  list(performance = decisiveness * correctness, correctness = correctness, decisiveness = decisiveness)
}

# Response alignment: mean pairwise cosine between agents' working responses
response_alignment <- function(W) {
  x <- numeric(0)
  for (i in 1:(nrow(W) - 1)) for (j in (i + 1):nrow(W)) {
    nn <- sqrt(sum(W[i, ]^2)) * sqrt(sum(W[j, ]^2))
    if (nn > 1e-10) x <- c(x, sum(W[i, ] * W[j, ]) / nn)
  }
  if (length(x) > 0) mean(x) else 0
}
