hypoexpRuinprob <- function(process) {
    stopifnot(is.hypoexp(process))

    .p      <- get('p',      process)
    .q      <- get('q',      process)
    .zeta   <- get('zeta',   process)
    .claims <- get('claims', process)

    .coef   <- get('hypoexp', .claims)$coef
    .rates  <- get('hypoexp', .claims)$rates
    .mu     <- mean(.claims)

    mypoly.factors <- PolynomF::as.polylist(
        lapply(X   = .rates,
               FUN = function(.arg) {
                   c(.arg, -1.0)
               })
    )

    mypoly.rhs <- .mu * PolynomF::polynom(c(.zeta, -1.0)) * prod(mypoly.factors)
    mypoly.lhs <- .zeta * .q * sum(PolynomF::as.polylist(
        lapply(X   = seq.int(along.with = mypoly.factors),
               FUN = function(.index) {
                   .coef[.index] * prod(mypoly.factors[-.index])
               })
    ))

    .r <- PolynomF:::solve.polynom(mypoly.lhs - mypoly.rhs)

    .const <- solve(
        a = rbind(outer(X   = .rates,
                        Y   = .r,
                        FUN = function(..rates, ..r) {
                            ..rates / (..rates - ..r)
                        }),
                  rep.int(1.0, length(.r))),
        b = rep.int(1, length(.r))
    )

    .const1 <- .r * .const / (.p * .zeta)
    .const2 <- .const - .const1

    psi <- function(x) {
        pmin.int(1.0, Re(drop(crossprod(exp(outer(-.r, x)), .const))))
    }

    psi.1 <- function(x) {
        pmin.int(1.0, Re(drop(crossprod(exp(outer(-.r, x)), .const1))))
    }

    psi.2 <- function(x) {
        pmin.int(1.0, Re(drop(crossprod(exp(outer(-.r, x)), .const2))))
    }

    return(structure(list(psi   = psi,
                          psi.1 = psi.1,
                          psi.2 = psi.2),
                     compmethod  = 'hypoexp',
                     riskproc    = process,
                     parameters  = list(NULL),
                     diagnostics = list(C  = .const,
                                        C1 = .const1,
                                        C2 = .const2,
                                        r  = .r)))
}
