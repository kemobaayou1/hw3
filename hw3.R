
foo <- function(a, min_new, max_new, na.rm = TRUE) {
  if (!is.numeric(a)) stop("`a` must be numeric.")
  rng <- range(a, na.rm = na.rm)
  mn  <- rng[1]; mx <- rng[2]
  
  if (!is.finite(mn) || !is.finite(mx)) return(rep(NA_real_, length(a)))
  
  if (mx == mn) return(rep((min_new + max_new)/2, length(a)))
  
  scaled01 <- (a - mn) / (mx - mn)                 # map to [0,1]
  scaled   <- scaled01 * (max_new - min_new) + min_new
  scaled
}
ages <- c(13,15,16,16,19,20,20,21,22,22,25,25,25,25,30,33,33,35,35,35,35,36,40,45,46,52,70)
foo(ages, 0, 1)   
foo(ages, -1, 1)  
