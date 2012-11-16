saddlepointRuinprob <- function(process, jensen = FALSE, normalize = FALSE) {
    stopifnot(is.logical(jensen), is.logical(normalize))

    p    <- process[['p']]
    zeta <- process[['zeta']]
    vx   <- process[['vx']]

    whichzero <- function(x) {
        vapply(X         = Map(all.equal, x, repl.int(0.0, length(x))),
               FUN       = isTRUE,
               FUN.VALUE = logical(1L))
    }

    if (!jensen && normalize) {
#         rv    <- process[['rv']]
        KL    <- process[['KL']]
        KL.d1 <- process[['KL.d1']]
        KL.d2 <- process[['KL.d2']]

        corrconst <- integrate(
            f = function(v) {
#                 exp(KL(v) - v * KL.d1(v)) * KL.d2(v) / sqrt(2.0 * pi * KL.d2(v))
                exp(KL(v) - v * KL.d1(v)) * sqrt(KL.d2(v)) * dnorm(0.0)
#                 dnorm(rv(v)) * sqrt(KL.d2(v))
#                 dnorm(sign(v) * sqrt(2.0 * (v * KL.d1(v) - KL(v)))) * sqrt(KL.d2(v))
            },
            lower = -Inf,
            upper = adjcoef(process) - .Machine$double.eps^(2.0 / 3.0)
        )$value
    } else {
        corrconst <- 1.0
    }

    if (jensen) { ## Jensen (1992)
        psi <- function(x) {
            res <- pnorm(vx(x)$z, lower.tail = FALSE)
            res[whichzero(x)] <- 1.0
            return(res)
        }

        psi.v <- function(v) {
            pnorm(process[['zv']](v), lower.tail = FALSE)
        }

        psi.1 <- function(x) {
            v <- vx(x)
            res <- pnorm(v$z - log(1.0 - v$v / zeta / p) / v$r) - pnorm(v$z)
            res[whichzero(x)] <- 1.0
            return(res)
        }

        psi.1.v <- function(v) {
            z <- process[['zv']](v)
            r <- process[['rv']](v)
            pnorm(z - log(1.0 - v / zeta / p) / r) - pnorm(z)
        }

        psi.2 <- function(x) {
            v <- vx(x)
            res <- pnorm(v$z - log(1.0 - v$v / zeta / p) / v$r, lower.tail = FALSE)
            res[whichzero(x)] <- 0.0
            return(res)
        }

        psi.2.v <- function(v) {
            z <- process[['zv']](v)
            r <- process[['rv']](v)
            pnorm(z - log(1.0 - v / zeta / p) / r, lower.tail = FALSE)
        }
    } else { # Lugannani and Rice (1980), Daniels (1954)
        psi <- function(x) {
            v <- vx(x)
            res <- pnorm(v$r, lower.tail = FALSE) - dnorm(v$r) * (1.0 / v$r - 1.0 / v$s)
            res[whichzero(x)] <- 1.0
            return(res)
        }

        psi.v <- function(v) {
            r <- process[['rv']](v)
            s <- process[['sv']](v)
            pnorm(r, lower.tail = FALSE) - dnorm(r) * (1.0 / r - 1.0 / s)
        }

        psi.1 <- function(x) {
            v <- vx(x)
            ## dnorm(0.0) == 1.0 / sqrt(2 * pi)
            res <- exp(v$value) * dnorm(0.0) / (sqrt(v$hessian) * p * zeta * corrconst)
#             res <- dnorm(v$r) * v$v / (v$s * p * zeta * corrconst)
            res[whichzero(x)] <- 1.0
            return(res)
        }

        psi.1.v <- function(v) {
            dnorm(process[['rv']](v)) * v / (process[['sv']](v) * p * zeta * corrconst)
        }

        psi.2 <- function(x) {
            v <- vx(x)
            res <- pnorm(v$r, lower.tail = FALSE) - dnorm(v$r) * (1.0 / v$r - 1.0 / v$s * (1.0 - v$v / (p * zeta * corrconst)))
            res[whichzero(x)] <- 0.0
            return(res)
        }

        psi.2.v <- function(v) {
            r <- process[['rv']](v)
            s <- process[['sv']](v)
            pnorm(r, lower.tail = FALSE) - dnorm(r) * (1.0 / r - 1.0 / s * (1.0 - v / (p * zeta * corrconst)))
        }
    }

    return(structure(list(psi     = psi,
                          psi.1   = psi.1,
                          psi.2   = psi.2),
                     compmethod  = 'saddlepoint',
                     riskproc    = process,
                     parameters  = list(jensen    = jensen,
                                        normalize = normalize),
                     diagnostics = list(corrconst = corrconst,
                                        psi.v     = psi.v,
                                        psi.1.v   = psi.1.v,
                                        psi.2.v   = psi.2.v)))
}
