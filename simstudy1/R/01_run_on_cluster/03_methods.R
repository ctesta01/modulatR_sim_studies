
m_modulatR <- simChef::create_method(
  .method_fun = function(df, truth) {

    # set up the data
    ds <- LMTPData$new(
      data = df,
      A_cols = c("A1", "A2"),
      L_cols = list("L1", "L2"),
      W_cols = "W",
      Y_col = "Y"
    )

    # define the LMTP
    pol <- mtp_additive_shift(delta = 1)
    policy_seq <- repeat_policy_over_time(pol, tau = ds$tau())

    # also define the identity
    identity_seq <- identity_policy(
      A_type = "continuous",
      tau = ds$tau()
    )

    # set up nuisance estimation
    nf_shift <- LMTPNuisanceFactory$new(
      learners_g = nadir::lnr_glm_density,
      policy_seq = policy_seq,
      A_type = "continuous",
      g_mode = "density"
    )

    nf_identity <- LMTPNuisanceFactory$new(
      learners_g = nadir::lnr_glm_density,
      policy_seq = identity_seq,
      A_type = "continuous",
      g_mode = "density"
    )

    fluct <- LMTPFluctuationSubmodel$new(
      family = stats::gaussian()
    )

    # perform two TMLE tasks, one for E[Y^d] and one for E[Y]
    task_shift <- make_lmtp_tl_task(
      ds = ds,
      policy_seq = policy_seq,
      nuisance_factory = nf_shift,
      fluctuation = fluct,
      learners_Q = nadir::lnr_glm
    )

    task_identity <- make_lmtp_tl_task(
      ds = ds,
      policy_seq = identity_seq,
      nuisance_factory = nf_identity,
      fluctuation = fluct,
      learners_Q = nadir::lnr_glm
    )

    fit_shift <- task_shift$run()
    fit_identity <- task_identity$run()

    # calculate difference
    fit_diff <- lmtp_delta_contrast(
      fit1 = fit_shift,
      fit0 = fit_identity,
      transform = "difference"
    )

    return(list(
      estimate = fit_diff$estimate,
      truth = truth['diff'],
      se = fit_diff$se,
      ci_low = fit_diff$ci['lower'],
      ci_high = fit_diff$ci['upper']
    ))
  },
  .name = 'modulatR'
)
