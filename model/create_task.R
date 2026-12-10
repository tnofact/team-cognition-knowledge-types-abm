# Task: the first situation, the perceptual scopes of the agents, and the two
# relevant features of each response dimension (d and d + 1, cyclic).

create_task <- function(env, p) {
  if (!is.null(p$seed_task)) set.seed(p$seed_task)
  na <- p$n_agents; nf <- env$n_features

  type <- sample(seq_len(env$n_types), 1)

  # Perceptual scope: every feature is assigned to one agent and to each other
  # agent with probability 1 - I_level
  scope <- matrix(FALSE, nrow = na, ncol = nf)
  for (f in seq_len(nf)) scope[sample(seq_len(na), 1), f] <- TRUE
  for (i in seq_len(na)) for (f in seq_len(nf)) {
    if (!scope[i, f] && runif(1) < (1 - p$I_level)) scope[i, f] <- TRUE
  }

  relevant <- lapply(seq_len(env$n_response_dims), function(d) unique(c(((d - 1) %% nf) + 1, (d %% nf) + 1)))

  list(situation_type = type, features = env$sit_templates[type, ], required = env$rsp_templates[type, ],
       scope = scope, relevant_features = relevant)
}

# Draws the situation for a new segment
new_situation <- function(task, env, seed) {
  set.seed(seed)
  type <- sample(seq_len(env$n_types), 1)
  task$situation_type <- type
  task$features <- env$sit_templates[type, ]
  task$required <- env$rsp_templates[type, ]
  task
}
