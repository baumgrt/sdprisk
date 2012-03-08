hypoexpVaru <- function(riskproc, ...) {
    .ruinprob <- hypoexpRuinprob(eval(substitute(riskproc)))
    .psi.r <- attr(.ruinprob, 'r') 
    .psi.C <- attr(.ruinprob, 'C')
    .psi <- .ruinprob$psi

    if (length(.psi.r) == 1) {
        .log.C <- log(.psi.C)
        .varu <- function(prob) {
            return(
                (.log.C - log(prob)) / .psi.r
            )
        }
    } else {
        .adjcoef <- min(Re(.psi.r[which(Im(.psi.r) == 0 & Re(.psi.r) > 0)]))
        .varu <- function(prob) {
            .x.initial <- -log(prob) / .adjcoef
            .difffun <- function(.reserve, .prob) {
                .psi(.reserve) - prob
            }
            .res <- mapply(FUN = uniroot,
                           lower = 0.9 * .x.initial,
                           upper = 1.1 * .x.initial,
                           .prob = prob,
                           MoreArgs = list(f = .difffun))
            return(unname(unlist(.res)))
        }
    }

    return(.varu)
}
