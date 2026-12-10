# One simulation run. The run consists of total_ticks ticks in segments of
# segment_length ticks. Each segment starts with a new situation and cleared
# working states; within a segment the situation can drift. Libraries, scopes
# and expertise stay fixed for the whole run.
#
# Returns the run means of the tick measures, the number of drift events, and
# the tick-level data (ticks).

MEASURES <- c("performance", "correctness", "decisiveness", "response_alignment",
              "representation_agreement", "representation_accuracy")

run_model <- function(...) {
  p <- model_parameters(...)
  env <- create_environment(p)
  team <- create_team(env, p)
  task <- create_task(env, p)
  run_seed <- if (is.null(p$seed_task)) 42 else p$seed_task

  n <- p$total_ticks
  ticks <- data.frame(tick = seq_len(n), segment = NA_integer_, segment_tick = NA_integer_,
                      situation_type = NA_integer_, drift = FALSE, type_changed = FALSE)
  m <- matrix(NA_real_, nrow = n, ncol = length(MEASURES), dimnames = list(NULL, MEASURES))
  segment <- 1
  segment_tick <- 0

  for (t in seq_len(n)) {
    set.seed(run_seed + t)
    segment_tick <- segment_tick + 1

    # Drift: drift_n_flip features change value; the situation becomes the closest type
    if (runif(1) < p$drift_rate) {
      old_type <- task$situation_type
      flip <- sample(env$n_features, p$drift_n_flip)
      task$features[flip] <- task$features[flip] * -1
      task$situation_type <- which.max(cos_similarity(env$sit_templates, task$features))
      task$required <- env$rsp_templates[task$situation_type, ]
      ticks$drift[t] <- TRUE
      ticks$type_changed[t] <- task$situation_type != old_type
    }

    out <- run_tick(team, task, env, p, segment_tick)
    team <- out$team
    m[t, ] <- unlist(out$measures[MEASURES])
    ticks$segment[t] <- segment
    ticks$segment_tick[t] <- segment_tick
    ticks$situation_type[t] <- task$situation_type

    if (segment_tick >= p$segment_length && t < n) {
      segment <- segment + 1
      segment_tick <- 0
      task <- new_situation(task, env, seed = run_seed + segment * 1e6)
      team <- reset_team(team, env)
    }
  }

  ticks <- cbind(ticks, m)
  c(as.list(colMeans(m)), list(n_drift_events = sum(ticks$drift), ticks = ticks))
}
