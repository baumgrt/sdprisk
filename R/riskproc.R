#------------------------------------------------------------------------------+
# FILE: riskproc.R                                                             |
# DATE: 2012-02-25, 16:33:39                                                   |
#------------------------------------------------------------------------------;

riskproc <- function(claims, premium, freq, variance){
    stopifnot(
        is.numeric(premium),            premium > 0,
        is.numeric(freq),               freq > 0,
        is.numeric(variance),           variance >= 0,
        inherits(claims, 'claiminfo'),  "mu" %in% names(claims)
    )

    structure(
        list(
            premium   = premium,
            freq      = freq,
            variance  = variance,
            diffusion = (variance != 0),
            p         = 1 - freq * claims$mu / premium,
            q         = freq * claims$mu / premium,
            beta      = premium / (freq * claims$mu) - 1,
            zeta      = 2 * premium / variance,
            claims    = claims
        ),
        class = c('riskproc', 'list')
    )
}
