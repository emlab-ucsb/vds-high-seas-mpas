move_in_time_no_trading <- function(fvec = NULL, theta = NULL, R = NULL, r = NULL, K = NULL, K_scalar = NULL, p = NULL, q = NULL, Xvec = NULL, beta = NULL, c = NULL, Evec = NULL, year = NULL, time_horizon = NULL, climate_change = NULL, rcp = NULL, seed = NULL, equilibrium = NULL) {
  
  omega <- (1-R)*(1+theta*R)
  
  pis <- pmax(0,
              (p * q * Xvec) - (beta * c * (Evec ^ (beta - 1))))
  
  pis[1] <- max(0,
                (p * q[1] * Xvec[1] * omega[1]) - (beta * c * (Evec[1] ^ (beta - 1))))
  
  pis[10] <- 0
  
  ## Calculate harvest vector
  # Initial harvest vector based on Evec
  Hvec <- (q * Evec * Xvec)
  # Modify harvest in patch 1 due to closure
  Hvec[1] <- q[1] * Evec[1] * Xvec[1] * omega[1]
  # Make sure that harvest does not exceed available biomass
  Hvec <- pmin(Hvec, Xvec)
  
  ## Escapement
  # Calculate patch-level escapement
  evec <- Xvec - Hvec
  # Calculate total escapement
  e_all <- sum(evec)
  
  ## Growth
  
  # Get appropriate K scalar
  if(equilibrium) 
  { K_scalar_this_year <- 1 }
  else if(climate_change) {
    K_scalar_this_year <- K_scalar %>% 
      rename(yr = year,
             rcp_scenario = rcp) %>%
      filter(near(yr, params$start_fvec_year + year),
             rcp_scenario == rcp) %>% 
      pull(prop_biomass_change)
  } else {
    # Get randomly sampled year index
    hist_bell_years <- K_scalar %>% # Define historical years from Bell
      filter(is.na(rcp)) %>%
      distinct(year) %>% 
      arrange(year) %>% 
      pull(year)
    
    # If hist_bell_years isn't long enough for our time horizon, sample with replacement
    if(length(hist_bell_years) > time_horizon)
      replace_boolean <- FALSE else {replace_boolean <- TRUE} 
    
    set.seed(seed)  
    year_index <- sample(1:(time_horizon), time_horizon, replace = replace_boolean)
    
    K_scalar_this_year <- K_scalar %>% 
      rename(yr = year,
             rcp_scenario = rcp) %>%
      filter(near(yr, hist_bell_years[year_index[year]]),
             is.na(rcp_scenario)) %>% # This is.na() should be redundant to above line  
      pull(prop_biomass_change)
  }
  
  # Make fish grow
  Xnew <- grow(e = e_all, 
               r = r, 
               K = K + (K * K_scalar_this_year))
  
  # Get appropriate fvec (distribution of biomass in patches)
  
  # Fixed share of fish goes to each patch
  if(equilibrium) {
    fvec_this_year <- fvec_now
  } 
  # Year-specific proportion of fish goes to each patch
  else if(climate_change) {
    # Forward-projected biomass distributions
    fvec_this_year <- fvec %>%
      rename(yr = year,
             rcp_scenario = rcp) %>%
      filter(near(yr, params$start_fvec_year + year),
             rcp_scenario == rcp) %>%
      dplyr::select(iso_ter1, prop_biomass) %>%
      deframe()
    
  } else {
    # Historical biomass distributions - sample a year using the index defined above
    fvec_this_year <- fvec %>% 
      rename(yr = year,
             rcp_scenario = rcp) %>% 
      filter(near(yr, hist_bell_years[year_index[year]]),
             is.na(rcp_scenario)) %>% # This is.na() should be redundant to above line 
      dplyr::select(iso_ter1, prop_biomass) %>%
      deframe()
  }
  
  # Generate Xvec
  Xvec <- fvec_this_year * Xnew
  
  if(climate_change) {
    next_time <- tibble(
      seed = NA_integer_,
      year = year,
      rcp = rcp, # Add RCP for climate change scenarios
      country = names(fvec_this_year),
      Ea = Ea,
      Ei  = Evec,
      Hi = Hvec,
      Xi = Xvec, 
      pi = pis)
  } else { 
    next_time <- tibble(
      seed = seed, # Add seed for no climate change scenarios
      year = year,
      rcp = NA_real_,
      country = names(fvec_this_year),
      Ea = Ea,
      Ei  = Evec,
      Hi = Hvec,
      Xi = Xvec, 
      pi = pis)
  }
  
  return(next_time)
  
}
