"rsctrl" <-
function(burn_in=100, n_eff=100, step=16,
                 seed=0, tfixed=FALSE)
{
    RET<-list(burn_in=burn_in, n_eff=n_eff, step=step,
              seed=seed, tfixed=tfixed)
    check_controls(RET)
    class(RET)<-"RSctr"
    RET
}

is_whole_number <- function(x) {
    is.numeric(x) && length(x) == 1L && is.finite(x) && x == trunc(x)
}

check_controls <- function(controls) {
    valid <- function(x, lower, upper = .Machine$integer.max) {
        is_whole_number(x) && x >= lower && x <= upper
    }
    ier <- 0L
    if (!valid(controls$n_eff, 1, 8191)) ier <- ier + 4L
    if (!valid(controls$burn_in, 0)) ier <- ier + 8L
    if (!valid(controls$step, 1)) ier <- ier + 16L
    if (!valid(controls$seed, 0, 2^31 - 2)) ier <- ier + 128L
    if (ier > 0L) rserror(ier)
    if (!is.logical(controls$tfixed) || length(controls$tfixed) != 1L ||
        is.na(controls$tfixed))
        stop("tfixed must be TRUE or FALSE")
}
