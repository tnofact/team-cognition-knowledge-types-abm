# Model parameters. The defaults are the values of the focal model.
# Any parameter can be changed when calling run_model(), for example
#   run_model(O_sharing = TRUE, P_sharing = FALSE, I_level = 0.8, seed_agents = 1, seed_task = 2)

model_parameters <- function(

  # Conditions
  O_sharing = TRUE,                  # observability: agents send their observation records to teammates
  P_sharing = TRUE,                  # plannability: agents send their provisional responses on their expertise dimensions
  I_level = 0.5,                     # task interdependence: each feature (response dimension) is assigned to one agent
                                     # and to each other agent with probability 1 - I_level

  # Task environment
  n_features = 10,                   # binary features that describe a situation
  n_response_dims = 8,               # binary dimensions of the required response
  n_types = 18,                      # situation types
  min_type_distance = 2,             # minimum number of features on which two situation types differ
  n_confusable_pairs = 3,            # pairs of types with similar features but different required responses
  confusable_feature_distance = 1,   # number of features on which the two types of a confusable pair differ
  confusable_response_distance = 5,  # minimum number of response dimensions on which they differ
  total_ticks = 200,
  segment_length = 10,               # a new situation is drawn at the start of each segment
  drift_rate = 0.10,                 # probability per tick that the situation drifts
  drift_n_flip = 2,                  # number of features that change value in a drift event

  # Agents
  n_agents = 3,
  shared_libraries = FALSE,          # TRUE: all agents hold the same situation-response library
  library_deviation = 0.10,          # probability that an entry of an individual library deviates from the environment
  template_error = 0.05,             # probability that a library entry is wrong
  generalist_error = 0.20,           # additional error probability of response templates outside expertise
  min_expertise_dims = 2,            # minimum number of response dimensions in each agent's expertise
  gate_threshold = 0.5,              # share of a response dimension's two relevant features that must be present
                                     # in the agent's observation record before it responds on that dimension

  # Perception and communication
  observation_prob = 0.50,           # probability per tick that an agent observes a feature in its scope
  observation_error = 0.10,          # probability that an observed feature value is misread
  evidence_decay = 0.60,             # factor by which unrefreshed observations are retained per tick
  decode_fidelity = 0.85,            # probability that a transmitted value is received

  # Interpretation and response
  softmax_temperature = 6.7,         # inverse temperature tau of the situation representation
  alpha = 0.50,                      # weight on observation evidence
  gamma_r = 0.50,                    # weight on response evidence (only with plannability)
  kappa = 1.7,                       # sharpening of the representation when constructing a response
  generalist_weight = 0.50,          # magnitude of responses outside expertise relative to responses inside expertise
  sigma_response = 0.05,             # SD of the noise added to each response value

  # Seeds
  seed_environment = 714270,
  seed_agents = NULL,
  seed_task = NULL
) {
  as.list(environment())
}
