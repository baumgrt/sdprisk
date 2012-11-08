saddlepointRuinprob <- function(process, jensen = FALSE, normalize = FALSE) {
    stopifnot(is.logical(jensen), is.logical(normalize))

    p     <- get('p',     process)
    zeta  <- get('zeta',  process)
    KL    <- get('KL',    process)
    KL.d1 <- get('KL.d1', process)
    KL.d2 <- get('KL.d2', process)
    vx    <- get('vx',    process)

#     rv <- get('rv', process)
#     sv <- get('sv', process)
#     zv <- get('zv', process)

    if (!jensen && normalize) {
        corrconst <- integrate(
            f = function(v) {
                # exp(KL(v) - v * KL.d1(v)) * KL.d2(v) / sqrt(2.0 * pi * KL.d2(v))
                # dnorm(rv(v)) * sqrt(KL.d2(v))
                dnorm(sign(v) * sqrt(2.0 * (v * KL.d1(v) - KL(v)))) * sqrt(KL.d2(v))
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
            res[mapply(isTRUE, Map(all.equal, x, 0.0))] <- 1.0
            return(res)
        }

        psi.1 <- function(x) {
            v <- vx(x)
            res <- pnorm(v$z - log(1.0 - v$v / zeta / p) / v$r) - pnorm(v$z)
            res[mapply(isTRUE, Map(all.equal, x, 0.0))] <- 1.0
            return(res)
        }

        psi.2 <- function(x) {
            v <- vx(x)
            res <- pnorm(v$z - log(1.0 - v$v / zeta / p) / v$r, lower.tail = FALSE)
            res[mapply(isTRUE, Map(all.equal, x, 0.0))] <- 0.0
            return(res)
        }
    } else { # Lugannani and Rice (1980), Daniels (1954)
        psi <- function(x) {
            v <- vx(x)
            res <- pnorm(v$r, lower.tail = FALSE) - dnorm(v$r) * (1.0 / v$r - 1.0 / v$s)
            res[mapply(isTRUE, Map(all.equal, x, 0.0))] <- 1.0
            return(res)
        }

        psi.1 <- function(x) {
            v <- vx(x)
            ## dnorm(0.0) == 1.0 / sqrt(2 * pi)
            res <- exp(v$value) * dnorm(0.0) / (sqrt(v$hessian) * p * zeta * corrconst)
#             res <- dnorm(v$r) * v$v / (v$s * p * zeta * corrconst)
            res[mapply(isTRUE, Map(all.equal, x, 0.0))] <- 1.0
            return(res)
        }

        psi.2 <- function(x) {
            v <- vx(x)
            res <- pnorm(v$r, lower.tail = FALSE) - dnorm(v$r) * (1.0 / v$r - 1.0 / v$s * (1.0 - v$v / (p * zeta * corrconst)))
            res[mapply(isTRUE, Map(all.equal, x, 0.0))] <- 0.0
            return(res)
        }
    }

    return(
        structure(
            list(psi   = psi,
                 psi.1 = psi.1,
                 psi.2 = psi.2),
            compmethod  = 'saddlepoint',
            riskproc    = process,
            parameters  = list(jensen    = jensen,
                               normalize = normalize),
            diagnostics = list(corrconst = corrconst)
        )
    )
}
