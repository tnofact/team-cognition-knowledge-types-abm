# Team: n_agents agents, each with an expertise scope (response dimensions on
# which its templates are reliable), a situation-response library and a type prior.

create_team <- function(env, p) {
  if (!is.null(p$seed_agents)) set.seed(p$seed_agents)
  na <- p$n_agents; nf <- env$n_features; nr <- env$n_response_dims; nt <- env$n_types

  # Expertise: every response dimension is assigned to one agent and to each other
  # agent with probability 1 - I_level; every agent covers at least min_expertise_dims
  expertise <- matrix(FALSE, nrow = na, ncol = nr)
  for (d in seq_len(nr)) expertise[sample(seq_len(na), 1), d] <- TRUE
  for (i in seq_len(na)) for (d in seq_len(nr)) {
    if (!expertise[i, d] && runif(1) < (1 - p$I_level)) expertise[i, d] <- TRUE
  }
  for (i in seq_len(na)) {
    while (sum(expertise[i, ]) < p$min_expertise_dims) {
      uncovered <- which(!expertise[i, ])
      if (length(uncovered) == 0) break
      expertise[i, sample(uncovered, 1)] <- TRUE
    }
  }

  flip <- function(m, prob) {
    mask <- matrix(runif(length(m)) < prob, nrow = nrow(m))
    m[mask] <- m[mask] * -1
    m
  }

  agents <- vector("list", na)
  for (i in seq_len(na)) {
    sit <- env$sit_templates
    if (!p$shared_libraries) sit <- flip(sit, p$library_deviation)
    if (p$template_error > 0) sit <- flip(sit, p$template_error)

    rsp <- env$rsp_templates
    if (!p$shared_libraries) rsp <- flip(rsp, p$library_deviation)
    if (p$template_error > 0) rsp <- flip(rsp, p$template_error)
    for (d in seq_len(nr)) {
      if (!expertise[i, d]) {
        mask <- runif(nt) < p$generalist_error
        rsp[mask, d] <- rsp[mask, d] * -1
      }
    }

    prior <- runif(nt, min = 0.9, max = 1.1)

    agents[[i]] <- list(
      sit_templates = sit, rsp_templates = rsp, expertise = expertise[i, ],
      type_prior = prior / sum(prior)
    )
  }

  reset_team(list(agents = agents, expertise = expertise), env)
}

# Clears all working states (at the start of a run and of each segment)
reset_team <- function(team, env) {
  n_mates <- length(team$agents) - 1
  for (i in seq_along(team$agents)) {
    a <- team$agents[[i]]
    a$o_self <- rep(0, env$n_features)
    a$o_other <- matrix(0, nrow = n_mates, ncol = env$n_features)
    a$o_working <- rep(0, env$n_features)
    a$p_self <- rep(0, env$n_response_dims)
    a$p_other <- matrix(0, nrow = n_mates, ncol = env$n_response_dims)
    a$p_working <- rep(0, env$n_response_dims)
    a$msg_p <- rep(0, env$n_response_dims)
    a$beliefs <- rep(1 / env$n_types, env$n_types)
    team$agents[[i]] <- a
  }
  team
}
