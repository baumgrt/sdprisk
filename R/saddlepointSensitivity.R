saddlepointSensitivity <- function(measure = c('varu', 'tvaru'), riskproc, ...) {
    measure <- match.arg(measure)

    .p <- with(riskproc, p)
    .zeta <- with(riskproc, zeta)
    KL.d2 <- with(riskproc, KL.d2)
    rv <- with(riskproc, rv)

    .sensitivity <- switch(measure,
        varu  = function(prob, ...) {
            .v <- attr(saddlepointVaru(prob, ...), 'saddlepoint')
            return(-sqrt(KL.d2(.v)) / stats::dnorm(rv(.v)))
        },
        tvaru = function(prob, ...) {
            (saddlepointVaru(prob, ...) - saddlepointTvaru(prob, ...)) / prob
        }
    )

    return(.sensitivity)
}
