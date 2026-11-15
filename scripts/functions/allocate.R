#' Allocation function
#'
#' @description This function takes a data.frame of allocations, historical usage,
#' patch-specific stock size, and VDS price. It then calculates what would be next
#' year's allocation based on the \code{(alpha * Ei) + ((1 - alpha) * Xi} formula
#' which balances a running-mean of biomass and effort based on specified moving
#' time windows (in years)
#'
#' @param alloc_input
#' @param alpha
#' @param year
#'
#' @return
#' @export
#'
#' @examples
allocate <- function(
  alloc_input,
  alpha,
  this_year,
  effort_time_window = 7,
  biomass_time_window = 10,
  fvec = NULL,
  theta = NULL,
  R = NULL,
  r = NULL,
  K = NULL,
  K_scalar = NULL,
  p = NULL,
  q = NULL,
  beta = NULL,
  c = NULL,
  E = NULL,
  nonPNA_E = NULL,
  trade = NULL,
  time_horizon = NULL,
  climate_change = NULL,
  rcp = NULL,
  seed = NULL,
  equilibrium = NULL
) {
  mean_effort <- alloc_input %>%
    filter(year > (this_year - effort_time_window), !country == "HS") %>%
    group_by(country) %>%
    summarize(
      Ei = mean(Ei)
    ) %>%
    ungroup()

  mean_biomass <- alloc_input %>%
    filter(year > (this_year - biomass_time_window), !country == "HS") %>%
    group_by(country) %>%
    summarize(
      Xi = mean(Xi)
    ) %>%
    ungroup()

  allocations <- left_join(mean_effort, mean_biomass) %>%
    mutate(
      Ei = Ei / E,
      Xi = Xi / K,
      alloc_rule = (alpha * Ei) + ((1 - alpha) * Xi),
      alloc_prop = alloc_rule / sum(alloc_rule),
      Ea = E * alloc_prop
    ) %>%
    dplyr::select(country, Ea) %>%
    arrange(country)

  Ea <- c(allocations$Ea, "HS" = NA)
  Xvec <- alloc_input$Xi[alloc_input$year == this_year]

  if (trade) {
    out <-
      move_in_time(
        fvec = fvec,
        theta = theta,
        R = R,
        r = r,
        K = K,
        K_scalar = K_scalar,
        p = p,
        q = q,
        Xvec = Xvec,
        beta = beta,
        c = c,
        E = E,
        nonPNA_E = nonPNA_E,
        Ea = Ea,
        year = this_year + 1,
        time_horizon = time_horizon,
        climate_change = climate_change,
        rcp = rcp,
        seed = seed,
        equilibrium = equilibrium
      )
  } else {
    out <-
      move_in_time_no_trading(
        fvec = fvec,
        theta = theta,
        R = R,
        r = r,
        K = K,
        K_scalar = K_scalar,
        p = p,
        q = q,
        Xvec = Xvec,
        beta = beta,
        c = c,
        Evec = Ea,
        year = this_year + 1,
        time_horizon = time_horizon,
        climate_change = climate_change,
        rcp = rcp,
        seed = seed,
        equilibrium = equilibrium
      )
  }

  return(out)
}
