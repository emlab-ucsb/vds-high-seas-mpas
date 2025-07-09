#' Effort allocation
#'
#' @description Given parameters (pi and X the most important ones),
#' this function calculates the effort for each patch. If efforts were to
#' be negative, a zero is returned instead.
#'
#' @param p Price per ton
#' @param q Catchability
#' @param Xvec Biomass vector
#' @param theta Movement parameter (between 0 and 1)
#' @param Rvec Percent of patch as reserve (between 0 and 1)
#' @param pi Vessel day price
#' @param beta beta coefficient in costs
#' @param c costs
#'
#' @return a numeric vector of length Xvec containing the effort allocation to each parcel
#' @export
#'
E_vec_fxn <- function(p = NULL, q = NULL, Xvec = NULL, theta = NULL, Rvec = NULL, pi = NULL, beta = NULL, c = NULL, E = NULL) {

  # Get the number of patches
  n_patches <- length(Xvec)
  
  # Create an omega term that "scales" biomass to
  # "fishable" biomass based on R and theta
  omega_vec <- (1-Rvec)*(1+theta*Rvec)
  
  if(length(pi) == 1) { 
    pi <- rep(pi, n_patches)
  }
  
  # Calculate the attainable level of effort in each patch
  solve_effort <- function(E_val, pi, p, q, omega_vec, Xvec, beta, c ) {
    return(pi - p*q*omega_vec*Xvec*(1-q*E_val) + beta*c*E_val^(beta-1))
  }

  E_vec <- c()
  fval <- c()
  for(i in 1:n_patches) {
    # the tryCatch() suppresses errors, otherwise the model will not run 
    # (the optimization function purposely tries options at the boundaries, which 
    # will cause fzero to not be able to find a solution)
    temp <- tryCatch( pracma::fzero(solve_effort, x = c(0, ifelse(length(E) == 1, E, E[i])), pi = pi[i],
                                          p = p, q = q[i], omega_vec = omega_vec[i],
                                          Xvec = Xvec[i], beta = beta, c = c),
                            error = function(e) {}, 
                            warning = function(w) {}, 
                            finally = {}
    )
    
    E_vec <- c(E_vec, ifelse(is.null(temp), NA, temp$x))
    fval <- c(fval, ifelse(is.null(temp), NA, temp$fval))
  }
  
  # if(length(E_vec) != n_patches) { stop("Error in effort function - couldn't find an answer") }
  
  # These are the revenues. Prices cannot be higher than this, or would
  # imply negative efforts
  threshold <-p*q*omega_vec*Xvec
  
  # Replace values that are above the threshold with zeros
  E_vec[threshold < pi] <- 0
  E_vec[is.na(E_vec)] <- 0 # NaNs arise when a negative number is raised to exponent when calculating E_vec
  
  # Return the vector
  return(list("E_vec" = E_vec, "fval" = fval))
  # return(E_vec)
}
