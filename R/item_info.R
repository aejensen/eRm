i_info <- function(hvec, itembeta, theta = seq(-5, 5, 0.01)) {
    p <- exp(category_logprob(theta, itembeta, hvec))
    info <- category_moments(p, hvec)$variance
    # -p_h times the second derivative of log p_h equals p_h Var(X).
    # This form also has the correct limit when p_h underflows to zero.
    list(c.info = p * info, i.info = info)
}

item_info <- function(ermobject, theta = seq(-5, 5, 0.01)) {
    lapply(item_betas(ermobject), function(b) i_info(0:length(b), b, theta))
}
