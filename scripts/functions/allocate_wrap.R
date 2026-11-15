#' Allocate wrap
#'
#' @description This is a wrapper function to call allocate multiple
#' times and estimate different scenarios of the input parameters
#'
#' @param alpha
#' @param R
#' @param theta
#' @param trade
#'
#' @return
#' @export
#'
#' @examples

allocate_wrap <- function(
  alpha,
  R,
  theta,
  time_horizon,
  trade = NULL,
  R0 = NULL,
  fvec = NULL,
  r = NULL,
  K = NULL,
  K_scalar = NULL,
  p = NULL,
  q = NULL,
  beta = NULL,
  c = NULL,
  E = NULL,
  nonPNA_E = NULL,
  Xvec = NULL,
  climate_change = NULL,
  rcp = NULL,
  seed = NULL,
  equilibrium = NULL
) {
  # browser()

  # Define initial state, based on what we know from year 0 backwards in time
  # The columns in this data frame must match those output from move_in_time()
  no_reserve <- left_join(effort_pres_df, Bnow_df) %>%
    mutate(
      seed = NA_integer_,
      rcp = NA_real_,
      Ea = ifelse(iso_ter1 != "HS", scaled_effort, NA)
    ) %>%
    rename(country = iso_ter1, Ei = scaled_effort, Xi = biomass_mt) %>%
    mutate(
      pi = rep(
        c(rep(8000, length(R0) - 1), NA),
        length(unique(effort_pres_df$year))
      ),
      year = year - max(effort_pres_df$year),
      Hi = NA_real_,
      R_total = NA_real_
    ) %>% #,
    # fval = NA_real_) %>%
    dplyr::select(seed, year, rcp, country, Ea, Ei, Hi, Xi, pi, R_total) #, fval)

  # Do year one of movement

  # Add new MPA coverage to previous MPA coverage
  Rvec <- ifelse(R0 + R > 1, 1, R0 + R)

  if (trade) {
    Xvec <- no_reserve$Xi[no_reserve$year == 0]
    Ea <- no_reserve$Ea[no_reserve$year == 0]
    Ea <-
      reserve <-
        move_in_time(
          fvec = fvec,
          theta = theta,
          R = Rvec,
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
          year = 1,
          time_horizon = time_horizon,
          climate_change = climate_change,
          rcp = rcp,
          seed = seed,
          equilibrium = equilibrium
        )
  } else {
    # Extract optimal allocation vector of efforts
    Evec <- no_reserve$Ei

    # Define fishable biomass
    omega <- (1 - R) * (1 + theta * R)

    # Calculate effort received per patch on every year
    reserve <-
      no_reserve %>%
      mutate(
        year = 1,
        pi = pmax(0, (p * q * Xi * omega) - (beta * c * (Ea^(beta - 1))))
      ) %>%
      dplyr::select(
        seed,
        year,
        rcp,
        country,
        Ea,
        Ei,
        Hi,
        Xi,
        pi
      )
  }

  # Allocate given year one and iterate over rest of time horizon

  alloc_input <- rbind(no_reserve, reserve)

  for (i in 1:(time_horizon - 1)) {
    alloc_i <- allocate(
      alloc_input = alloc_input,
      alpha = alpha,
      this_year = i,
      fvec = fvec,
      theta = theta,
      R = Rvec,
      r = r,
      K = K,
      K_scalar = K_scalar,
      p = p,
      q = q,
      beta = beta,
      c = c,
      E = E,
      nonPNA_E = nonPNA_E,
      trade = trade,
      time_horizon = time_horizon,
      climate_change = climate_change,
      rcp = rcp,
      seed = seed,
      equilibrium = equilibrium
    )
    alloc_input <- rbind(alloc_input, alloc_i)
  }

  # Add column for the additional R values for our own sanity
  alloc_input <- alloc_input %>%
    mutate(
      R_new = rep(R, ifelse(length(R) == 1, nrow(.), nrow(.) / length(R0))),
      p = rep(p, nrow(.) / length(p))
    )

  return(alloc_input)
}
