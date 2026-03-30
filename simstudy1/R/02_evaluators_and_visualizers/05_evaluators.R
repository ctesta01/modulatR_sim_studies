# R/02_evaluators_and_visualizers/05_evaluators.R

# Evaluator: summarize coverage, bias, sqrt(n)*bias, etc.
eval_ate_summary <- create_evaluator(
  .name = "E[Y^d-Y] summary",
  .eval_fun = function(fit_results, vary_params = NULL, ...) {

    fit_results %>%
      group_by(.dgp_name, .method_name, sample_size) %>%
      summarize(
        n_reps = dplyr::n(),
        coverage = mean(truth <= ci_high & truth >= ci_low, na.rm = TRUE),
        bias = mean(estimate - truth, na.rm = TRUE),
        mean_estimated_se = mean(se, na.rm = TRUE),
        empirical_sd = sd(estimate),
        sqrt_n_bias = mean(sqrt(sample_size) * (estimate - truth), na.rm = TRUE),
        mean_abs_bias = mean(abs(estimate - truth), na.rm=TRUE),
        .groups = "drop"
      )
  }
)
