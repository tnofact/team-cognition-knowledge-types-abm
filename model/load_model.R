# Loads the model. Run from the repository root.
for (f in c("parameters.R", "functions.R", "create_environment.R", "create_team.R",
            "create_task.R", "run_tick.R", "run_model.R")) {
  source(file.path("model", f))
}
