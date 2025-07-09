move_in_time <- function(fvec = NULL, theta = NULL, R = NULL, r = NULL, K = NULL, K_scalar = NULL, p = NULL, q = NULL, Xvec = NULL, beta = NULL, c = NULL, E = NULL, nonPNA_E = NULL, Ea = NULL, year = NULL, time_horizon = NULL, climate_change = NULL, rcp = NULL, seed = NULL, equilibrium = NULL){

    n_patches <- length(Xvec)
  # OPTIMIZATION FOR PI
  ## set up
  others <- list(
    "E" = E,
    "p" = ifelse(length(p) == 1, p, p[1:(n_patches-1)]),
    "q" = q[1:(n_patches-1)],
    "Xvec" = Xvec[1:(n_patches-1)],
    "theta" = theta,
    "R" = R[1:(n_patches-1)],
    "beta" = beta,
    "c" = ifelse(length(c) == 1, c, c[1:(n_patches-1)])
  )
  
  ## run optimization to get pi for given Xvec
  ## 1. SEE BIOMASS 2. DECIDE WTP 3. FIGURE OUT WHAT EFFORT LOOKS LIKE 4. FISH 5. GROW FISH 6. RESDISTRIBUTE FISH (BACK TO TOP)
  opt <- nlminb(
    start = c("pi" = 1000),
    objective = solve_pi,
    others = others,
    lower = c("pi" = 0),
    upper = c("pi" = 150000),
    control = list(
      iter.max = 1e6,
      abs.tol = 5,
      step.min = 10,
      step.max = 1000
    )
  )
  ## extract pi
  pi <- opt$par[["pi"]]
  ## marginal profit in nonPNA is constant at L
  pis <- c(rep(pi, n_patches-1), nonPNA_L)
  
  # CALCULATE HARVESST AND BIOMASS

  ## Calculate Ei (effort) in the PNA with the optimized pi
  ##WHERE DO PEOPLE FISH
  E_PNA <-E_vec_fxn(
      p = ifelse(length(p) == 1, p, p[1:(n_patches-1)]),
      q = q[1:(n_patches-1)], 
      Xvec = Xvec[1:(n_patches-1)], 
      pi = pis[1:(n_patches-1)], 
      theta = theta, 
      R = R[1:(n_patches-1)],
      beta = beta,
      c = ifelse(length(c) == 1, c, c[1:(n_patches-1)]), 
      E = E
    )

  ## Calculate Ei (effort) in the nonPNA with the constant marginal profit L
  E_HS <- E_vec_fxn(
      p = ifelse(length(p) == 1, p, p[n_patches]),
      q = q[n_patches], 
      Xvec = Xvec[n_patches], 
      pi = pis[n_patches], 
      theta = theta, 
      R = R[n_patches],
      beta = beta,
      c = ifelse(length(c) == 1, c, c[n_patches]), 
      E = nonPNA_E*100) # Allows the function to solve for 0 without crashing.
                        # The effort equation that solves for 0 looks up to the 
                        # max value provided. If the function can’t find the 
                        # solution below the max it crashes - extending the max 
                        # allows it to find a solution
  
  Evec <- c(E_PNA[["E_vec"]], E_HS[["E_vec"]])
  
  ## Remove the effort cap because we now use L
  ## Cap the effort in the nonPNA patch to the scaled effort value
  # if(Evec[10] > nonPNA_E) { Evec[10] <- nonPNA_E }
  ## end remove effort cap
  
  # fval <- c(E_PNA[["fval"]], E_HS[["fval"]])
  
  ## Calculate harvest vector
  Hvec <- (q * Evec * Xvec)
  # Harvest cannot be more than available biomass
  Hvec <- pmin(Hvec, Xvec)
  
  # Escapement is biomass - harvests
  evec <- Xvec - Hvec
  # Total escapement is sum of patch-level escapement
  e_all <- sum(evec)
  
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
  
  # Fish grow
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
  
  # pis <- c(rep(pi, length(fvec_this_year) - 1), 0)
  
  if(climate_change) {
    next_time <- tibble(
      seed = NA_integer_,
      year = year,
      rcp = rcp, # Add RCP for climate change scenarios
      country = names(fvec_this_year),
      Ea = Ea,
      Ei  = Evec,
      Hi = Hvec,
      Xi = Xvec, #THIS IS WHAT GETS USED EACH TIME, THIS IS THE IMPORTANT EQ. DISTRIBUTION
      #REQUIRES PERFECT INFORMATION
      pi = pis, 
      R_total = R)#, 
      # fval = fval)
  } else { 
    next_time <- tibble(
      seed = seed, # Add seed for no climate change scenarios
      year = year,
      rcp = NA_real_,
      country = names(fvec_this_year),
      Ea = Ea,
      Ei  = Evec,
      Hi = Hvec,
      Xi = Xvec, #THIS IS WHAT GETS USED EACH TIME, THIS IS THE IMPORTANT EQ. DISTRIBUTION
      #REQUIRES PERFECT INFORMATION
      pi = pis, 
      R_total = R) #, 
      # fval = fval)
  }
  
  return(next_time)
}
