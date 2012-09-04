hypoexpVaru <- function(process) {
    .ruinprob <- hypoexpRuinprob(process)
    .psi.r    <- attr(.ruinprob, 'diagnostics')$r
    .psi.C    <- attr(.ruinprob, 'diagnostics')$C
    .psi      <- .ruinprob$psi

    if (length(.psi.r) == 1L) {
        .log.C <- log(.psi.C)

        .varu  <- function(prob) {
            (.log.C - log(prob)) / .psi.r
        }
    } else {
        .adjcoef <- min(Re(.psi.r[which(Im(.psi.r) == 0.0 &
                                        Re(.psi.r) >  0.0)]))

        .varu    <- function(prob) {
            ## Compute the Lundberg approximation (without multiplicative constant),
            ## multiplied by 4.0 (more generally: a constant bigger than 1) to err on the safe
            ## side, and use this a upper bound for the interval to be considered for the
            ## VaRu.

            .res <- mapply(FUN      = uniroot,
                           upper    = -4.0 * log(prob) / .adjcoef,
                           .prob    = prob,
                           MoreArgs = list(f = function(.reserve, .prob) {
                                               .psi(.reserve) - .prob
                                           },
                                           lower = 0.0))

            return(unname(unlist(.res['root',])))
        }
    }

    return(.varu)
}
