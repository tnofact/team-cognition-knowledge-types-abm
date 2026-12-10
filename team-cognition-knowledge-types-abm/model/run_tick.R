# One tick: situation assessment, interpretation, convergence (plannability
# only) and coordinated response. Returns the updated team and the tick measures.

run_tick <- function(team, task, env, p, segment_tick) {
  agents <- team$agents
  na <- length(agents)
  mates <- lapply(seq_len(na), function(i) setdiff(seq_len(na), i))

  # Situation assessment. Each feature in scope is observed with probability
  # observation_prob and misread with probability observation_error. Features not
  # observed in this tick keep their earlier value, multiplied by evidence_decay.
  for (i in seq_len(na)) {
    a <- agents[[i]]
    fresh <- rep(0, env$n_features)
    for (f in which(task$scope[i, ])) {
      if (runif(1) < p$observation_prob) {
        fresh[f] <- if (runif(1) < p$observation_error) task$features[f] * -1 else task$features[f]
      }
    }
    if (p$evidence_decay > 0 && segment_tick > 1) {
      a$o_self <- ifelse(abs(fresh) > 1e-6, fresh, a$o_self * p$evidence_decay)
    } else {
      a$o_self <- fresh
    }
    agents[[i]] <- a
  }

  # Observability: agents receive their teammates' observation records and pool them with their own
  for (i in seq_len(na)) {
    a <- agents[[i]]
    if (p$O_sharing) {
      for (k in seq_along(mates[[i]])) a$o_other[k, ] <- encode(agents[[mates[[i]][k]]]$o_self, p$decode_fidelity)
    }
    a$o_working <- pool_observations(a$o_self, a$o_other)
    agents[[i]] <- a
  }

  # Interpretation: provisional representation from observation evidence and
  # provisional response on dimensions that pass the gate
  gate <- vector("list", na)
  for (i in seq_len(na)) {
    a <- agents[[i]]
    a$beliefs <- compute_beliefs(cos_similarity(a$sit_templates, a$o_working), NULL,
                                 p$alpha, 0, p$softmax_temperature, a$type_prior)
    gate[[i]] <- sapply(task$relevant_features, function(f) mean(a$o_working[f] != 0) >= p$gate_threshold)
    a$p_self <- construct_response(a$beliefs, a$rsp_templates, a$expertise, gate[[i]], p)
    a$msg_p <- a$p_self * a$expertise
    agents[[i]] <- a
  }

  # Convergence. With plannability, agents receive their teammates' responses on
  # their expertise dimensions and use them as evidence about the situation.
  # Agents are updated in order; each sends its updated response once it is updated.
  for (i in seq_len(na)) {
    a <- agents[[i]]
    sr <- NULL
    if (p$P_sharing) {
      for (k in seq_along(mates[[i]])) a$p_other[k, ] <- encode(agents[[mates[[i]][k]]]$msg_p, p$decode_fidelity)
      if (p$gamma_r > 0) sr <- response_evidence(a$p_other, a$rsp_templates)
    }
    a$beliefs <- compute_beliefs(cos_similarity(a$sit_templates, a$o_working), sr,
                                 p$alpha, p$gamma_r, p$softmax_temperature, a$type_prior)
    a$p_self <- construct_response(a$beliefs, a$rsp_templates, a$expertise, gate[[i]], p)
    a$msg_p <- a$p_self * a$expertise
    agents[[i]] <- a
  }

  # Coordinated response. With plannability, agents adopt teammates' responses
  # on dimensions outside their own expertise.
  for (i in seq_len(na)) {
    a <- agents[[i]]
    a$p_working <- if (p$P_sharing) adopt_responses(a$p_self, a$p_other, a$expertise) else a$p_self
    agents[[i]] <- a
  }

  # Measures
  W <- do.call(rbind, lapply(agents, function(a) a$p_working))
  interpretation <- sapply(agents, function(a) which.max(a$beliefs))
  pairs <- combn(na, 2)
  team$agents <- agents
  list(team = team, measures = c(
    team_outcomes(W, task$required),
    response_alignment = response_alignment(W),
    representation_agreement = mean(interpretation[pairs[1, ]] == interpretation[pairs[2, ]]),
    representation_accuracy = mean(interpretation == task$situation_type)
  ))
}
