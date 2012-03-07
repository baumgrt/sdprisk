adjcoef <- function(riskproc) {
    if (is.hypoexp(riskproc)) {
        .r <- attr(ruinprob(riskproc, method = 'hypoexp'), 'diagnostics')$r
        return(min(Re(.r[which(Im(.r) == 0 & Re(.r) > 0)])))
    } else {
        .adjcoef <- NULL
        try({
            .mgfMaxAggregateLoss <-  function(.x) {
                with(riskproc, {
                     freq * claims$mgf(.x) + 0.5 * variance * .x^2 - premium * .x - freq
                })
            }
            # Find the largest root to get an upper bound of the interval
            .adjcoef <- max(rootSolve::uniroot.all(
                f     = .mgfMaxAggregateLoss,
                lower = .Machine$double.eps^(1/4),
                upper = 1e+8,
            ))
            # Find the smallest non-zero root with high accuracy
            .adjcoef <- min(rootSolve::uniroot.all(
                f     = .mgfMaxAggregateLoss,
                lower = .Machine$double.eps^(1/4),
                upper = .adjcoef + 1,
                n = 1e+5
            ))
        }, silent = TRUE)
        return(.adjcoef)
    }
}
