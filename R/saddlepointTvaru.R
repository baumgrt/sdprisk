saddlepointTvaru <- function(riskproc, type, ...) {
    stopifnot(type %in% 1:4, length(type) == 1)
#     type <- match.arg(type)

    .adjcoef <- adjcoef(riskproc)
    .q <- with(riskproc, q)
    .p <- with(riskproc, p)
    .zeta <- with(riskproc, zeta)
    KL.d1 <- with(riskproc, KL.d1)
    KL.d2 <- with(riskproc, KL.d2)

    .tvaru <- function(alpha, method = 1) {
        .quant <- saddlepointVaru(prob, ...)
        .intmin <- attr(.quant, 'saddlepoint')
        .quant <- as.vector(.quant)
        .aux <- lower.tri(x = matrix(1, .temp <- length(prob), .temp),
                          diag = TRUE)

        switch(type,
            {   ## Lugannani-Rice (Tail)
                drop(
                    int.multi(
                        f = function(.v) {
                            F.ruin.lr(.v) * KL.d2(.v)
                        },
                        nodes = c(.intmin, .adjcoef)
                    ) %*% .aux
                ) / prob + .quant
            },
            {   ## Jensen (Tail)
                drop(
                    int.multi(
                        f = function(.v) {
                            F.ruin.jen(.v) * KL.d2(.v)
                        },
                        nodes = c(.intmin, .adjcoef)
                    ) %*% .aux
                ) / prob + .quant
            },
            {   ## Daniels (Density)
                drop(
                    int.multi(
                        f = function(.v) {
                            # F.osc.lr(.v) * dKL(.v) * ddKL(.v) * .p * .zeta
                            stats::dnorm(r(.v)) * KL.d1(.v) * sqrt(KL.d2(.v))
                        },
                        nodes = c(.intmin, .adjcoef)
                    ) %*% .aux
                ) / prob
            },
            {   ## Jensen (Density)
                drop(
                    int.multi(
                        f = function(.v) {
                            F.osc.jen(.v) * KL.d1(.v) * KL.d2(.v)
                        },
                        nodes = c(.intmin, adjcoef)
                    ) %*% .aux * .p * .zeta
                ) / prob
            }
        )
    }

    return(.tvaru)
}



