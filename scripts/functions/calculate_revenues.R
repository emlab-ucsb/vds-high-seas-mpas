calculate_revenues <- function(input) { 
  output <- input %>% 
    mutate(
      rev_dir = Ei * pi,
      deltaE = Ea - Ei,
      rev_sells = deltaE * pi * (1-rel_transaction_cost),
      rev_tot = rev_dir + rev_sells,
      fct = delta ^ year,
      rev_tot_disc = rev_tot * fct
    )
  
  
  if(length(names(input)[grepl("scenario", names(input))]) > 0) { 
    output <- output %>% 
      dplyr::select(model_run, scenario, scenario_clean, everything())
  } else {
    output <- output %>% 
      dplyr::select(model_run, everything())
  }
  
  
  return(output)
}
