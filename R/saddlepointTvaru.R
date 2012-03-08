saddlepointTvaru <- function(process, type = 1, ...) {
    stopifnot(type %in% 1:4, length(type) == 1)

    .adjcoef <- adjcoef(process)
    .q <- get('q', process)
    .p <- get('p', process)
    .zeta <- get('zeta', process)
    .KL.d1 <- get('KL.d1', process)
    .KL.d2 <- get('KL.d2', process)

    .varu <- saddlepointVaru(process)
    .quant <- .varu(prob)
    .intmin <- attr(.quant, 'saddlepoint')
    .quant <- as.vector(.quant)
    .aux <- lower.tri(x = matrix(1, .temp <- length(prob), .temp), diag = TRUE)

    .tvaru <- function(prob) {
        switch(type,
            {   ## Lugannani-Rice (Tail)
                drop(
                    int.multi(
                        f = function(.v) {
                            F.ruin.lr(.v) * .KL.d2(.v)
                        },
                        nodes = c(.intmin, .adjcoef)
                    ) %*% .aux
                ) / prob + .quant
            },
            {   ## Jensen (Tail)
                drop(
                    int.multi(
                        f = function(.v) {
                            F.ruin.jen(.v) * .KL.d2(.v)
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
                            stats::dnorm(r(.v)) * .KL.d1(.v) * sqrt(.KL.d2(.v))
                        },
                        nodes = c(.intmin, .adjcoef)
                    ) %*% .aux
                ) / prob
            },
            {   ## Jensen (Density)
                drop(
                    int.multi(
                        f = function(.v) {
                            F.osc.jen(.v) * .KL.d1(.v) * .KL.d2(.v)
                        },
                        nodes = c(.intmin, .adjcoef)
                    ) %*% .aux * .p * .zeta
                ) / prob
            }
        )
    }

    return(.tvaru)
}
