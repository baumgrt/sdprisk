hypoexpSensitivity <- function(measure = c('varu', 'tvaru'), riskproc, ...) {
    measure <- match.arg(measure)
    .p <- with(riskproc, p)
    .zeta <- with(riskproc, zeta)

    .sensitivity <- switch(measure,
        varu  = function(prob, ...) {
            .psi.1 <- hypoexpRuinprob(riskproc)$psi.1
            -1 / (.p * .zeta * .psi.1(hypoexpVaru(prob, ...)))
        },
        tvaru = function(prob, ...) {
            (hypoexpVaru(prob, ...) - hypoexpTvaru(prob, ...)) / prob
        }
    )

    return(.sensitivity)
}
