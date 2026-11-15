run_model_now <- function(expanded_grid, R, p, q, equilibrium = FALSE) {
  # browser()

  if (
    !equilibrium &
      time_horizon >
        n_distinct(dplyr::select(
          filter(fvec, year >= params$start_fvec_year + 1),
          year
        ))
  ) {
    stop(paste0(
      "Time horizon (",
      time_horizon,
      " years) is greater than the number of years in the fvec input (",
      n_distinct(dplyr::select(
        filter(fvec, year >= params$start_fvec_year + 1),
        year
      )),
      " years). Please adjust the time horizon."
    ))
  }

  if (max(R) > 0) {
    mpa <- TRUE
  } else {
    mpa <- FALSE
  }
  if ("expected_rcp" %in% names(expanded_grid)) {
    rcp_option <- unique(expanded_grid$expected_rcp)
  } else {
    rcp_option <- FALSE
  }

  if (rcp_option) {
    R0_chosen <- eval(as.name(paste0("R0_vec_", rcp_option)))
  } else {
    R0_chosen <- R0_vec_hist
  }

  output <- expanded_grid %>%
    as_tibble() %>%
    mutate(
      resutls = future_pmap(
        .l = eval(parse(
          text = ifelse(
            rcp_option,
            "list(alpha = alpha, theta = theta, trade = trade, rcp = rcp_option, time_horizon = time_horizon)",
            "list(alpha = alpha, theta = theta, trade = trade, seed = expected_seed, time_horizon = time_horizon)"
          )
        )),
        .f = allocate_wrap,
        R = R,
        R0 = R0_chosen,
        fvec = fvec,
        r = r,
        K = K,
        K_scalar = K_scalar,
        p = p,
        q = q,
        Xvec = Bnow_vec,
        beta = beta,
        c = c,
        E = E,
        nonPNA_E = nonPNA_E,
        climate_change = ifelse(rcp_option, TRUE, FALSE),
        equilibrium = equilibrium,
        .options = furrr_options(seed = TRUE)
      )
    )

  return(
    output %>%
      unnest(cols = c(resutls)) %>%
      mutate(
        model_run = case_when(
          mpa & rcp_option ~ "mpa_cc",
          mpa & !rcp_option ~ "mpa_no_cc",
          !mpa & rcp_option ~ "bau_cc",
          !mpa & !rcp_option ~ "bau_no_cc"
        )
      )
  )
}
