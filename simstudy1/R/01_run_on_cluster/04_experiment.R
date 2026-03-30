# R/04_experiment.R

# create the experiment

experiment <-
  create_experiment(name = "{modulatR} E[Y^d] - E[Y]") |>
  add_dgp(dgp = simple_dgp) |>
  add_method(m_modulatR)
