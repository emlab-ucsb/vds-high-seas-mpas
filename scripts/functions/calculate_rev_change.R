calculate_rev_change <- function(model, baseline, group_name, byyear = FALSE) {
  if ("expected_rcp" %in% names(model) & "expected_rcp" %in% names(baseline)) {
    join_bys <- c("trade", "theta", "alpha", "rcp", "time_horizon")
  } else if (
    "expected_seed" %in% names(model) & "expected_seed" %in% names(baseline)
  ) {
    join_bys <- c("trade", "theta", "alpha", "seed", "time_horizon")
  } else {
    join_bys <- c("trade", "theta", "alpha", "time_horizon")
  }

  if ("expected_rcp" %in% names(model)) {
    model <- model %>%
      mutate(rcp = if_else(year <= 0, expected_rcp, rcp))

    model_groupby <- c(
      "trade",
      "alpha",
      "scenario",
      "scenario_clean",
      "R",
      "theta",
      "rcp",
      "time_horizon"
    )
  } else {
    model <- model %>%
      mutate(seed = if_else(year <= 0, expected_seed, seed))

    model_groupby <- c(
      "trade",
      "alpha",
      "scenario",
      "scenario_clean",
      "R",
      "theta",
      "seed",
      "time_horizon"
    )
  }

  if ("expected_rcp" %in% names(baseline)) {
    baseline <- baseline %>%
      mutate(rcp = if_else(year <= 0, expected_rcp, rcp))

    baseline_groupby <- c(
      "trade",
      "alpha",
      "scenario",
      "scenario_clean",
      "R",
      "theta",
      "rcp",
      "time_horizon"
    )
  } else {
    baseline <- baseline %>%
      mutate(seed = if_else(year <= 0, expected_seed, seed))

    baseline_groupby <- c(
      "trade",
      "alpha",
      "scenario",
      "scenario_clean",
      "R",
      "theta",
      "seed",
      "time_horizon"
    )
  }

  if (byyear) {
    join_bys <- c(join_bys, "year")
    model_groupby <- c(model_groupby, "year")
    baseline_groupby <- c(baseline_groupby, "year")
    second_groupby <- c(
      "trade",
      "alpha",
      "scenario",
      "scenario_clean",
      "theta",
      "rcp",
      "seed",
      "time_horizon"
    )
  }

  model <- model %>%
    filter(year >= 0) %>%
    mutate(trade = ifelse(trade, "Trading", "No Trading")) %>%
    group_by(across(all_of(model_groupby[model_groupby %in% names(model)]))) %>%
    summarize(rev = sum(rev_tot), disc_rev = sum(rev_tot_disc)) %>%
    ungroup()

  baseline <- baseline %>%
    filter(year >= 0) %>%
    mutate(trade = ifelse(trade, "Trading", "No Trading")) %>%
    group_by(across(all_of(baseline_groupby[
      baseline_groupby %in% names(baseline)
    ]))) %>%
    summarize(
      baseline_rev = sum(rev_tot),
      baseline_disc_rev = sum(rev_tot_disc)
    ) %>%
    ungroup()

  if ("scenario" %in% names(baseline)) {
    baseline <- baseline %>%
      rename(scenario_baseline = scenario)
  }

  rev_change <- model %>%
    left_join(baseline, by = join_bys) %>%
    mutate(
      rev_change = rev - baseline_rev,
      disc_rev_change = disc_rev - baseline_disc_rev,
      rev_change_perc = (rev - baseline_rev) / baseline_rev,
      disc_rev_change_perc = (disc_rev - baseline_disc_rev) / baseline_disc_rev
    ) #%>%
  # mutate(group = group_name)

  # if(byyear) {
  #
  # # Lagged revenue losses
  # rev_losses <- rev_losses %>%
  #   group_by(across(all_of(second_groupby[second_groupby %in% names(.)]))) %>%
  #   mutate(rev_loss_perc_yearly = (lag(rev_loss_perc) - rev_loss_perc) * -1,
  #          rev_loss_perc_yearly = replace_na(rev_loss_perc_yearly, 0),
  #          disc_rev_loss_perc_yearly = (lag(disc_rev_loss_perc) - disc_rev_loss_perc) * -1,
  #          disc_rev_loss_perc_yearly = replace_na(disc_rev_loss_perc_yearly, 0)) %>%
  #   ungroup() %>%
  #   filter(year != 0) %>%
  #   mutate(group = group_name)

  # rev_losses <- model %>%
  #   left_join(baseline, by = join_bys) %>%
  #   mutate(rev_loss_yearly = baseline_rev - rev,
  #          disc_rev_loss_yearly = baseline_disc_rev - disc_rev,
  #          rev_loss_perc_yearly = (baseline_rev - rev) / baseline_rev,
  #          disc_rev_loss_perc_yearly = (baseline_disc_rev - disc_rev) / baseline_disc_rev) %>%
  #   mutate(group = group_name)
  # }

  return(list(
    "rev_change" = rev_change,
    "model" = model,
    "baseline" = baseline
  ))
}
