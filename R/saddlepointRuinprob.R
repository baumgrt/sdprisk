saddlepointRuinprob <- function(riskproc, type = c('lugannani-rice', 'jensen'), interval, maxreserve, normalize = FALSE) {
    type <- match.arg(type)

    myp <- get('p', eval(substitute(riskproc)))
    myq <- get('q', eval(substitute(riskproc)))
    myzeta <- get('zeta', eval(substitute(riskproc)))
    myclaims <- get('claims', eval(substitute(riskproc)))

    mu <- mean(myclaims)

    mgf <- myclaims$mgf
    dMX <- myclaims$mgf.d1
    ddMX <- myclaims$mgf.d2

    reserve <- seq(0, maxreserve, interval)

    KL <- function(x) {
        val <- myp * x / (x - x^2 / myzeta + myq / mu * (1 - mgf(x)))
        val[which(x == 0)] <- 1
        return(log(val))
    }

    dKL <- function(x) {
        (x^2 * mu + myq * myzeta - myq * myzeta * mgf(x) + x * dMX(x) * myq * myzeta
        ) / (x * myzeta * mu - x^2 * mu + myq * myzeta - myq * myzeta * mgf(x)) / x
    }

    ddKL <- function(x) {
        -(-2 * x * myzeta^2 * mu * myq * mgf(x) + 2 * x^2 * myzeta^2 * mu * dMX(x) * myq + 4 *
          x^2 * mu * myq * myzeta * mgf(x) - 4 * x^3 * mu * dMX(x) * myq * myzeta - 2 * myq^2
          * myzeta^2 * mgf(x) + myq^2 * myzeta^2 * mgf(x)^2 - ddMX(x) * myq * myzeta^2 * x^3 *
          mu + ddMX(x) * myq * myzeta * x^4 * mu + x^2 * ddMX(x) * myq^2 * myzeta^2 * mgf(x) +
          2 * x * myzeta^2 * mu * myq - 4 * x^2 * mu * myq * myzeta - x^2 * dMX(x)^2 * myq^2 *
          myzeta^2 - x^2 * ddMX(x) * myq^2 * myzeta^2 - x^4 * mu^2 + myq^2 * myzeta^2
        ) / ( - x * myzeta * mu + x^2 * mu - myq * myzeta + myq * myzeta * mgf(x))^2 / x^2
    }

    vu <- sapply(reserve, function(.x) {
        optimize(function(.u) abs(dKL(.u) - .x), interval = c(-1e+10, 10))$minimum
    })

    ru <- sapply(vu, function(.v) {
        sign(.v) * sqrt(2 * (.v * dKL(.v) - KL(.v)))
    })

    su <- sapply(vu, function(.v) {
        .v * sqrt(ddKL(.v))
    })

    if (normalize) {
        corrconst <- integrate(
            f = function(x) {
                exp(KL(x) - x * dKL(x)) * ddKL(x) / sqrt(2 * pi * ddKL(x))
            },
            lower = -Inf,
            upper = optimize(
                function(.x){
                    abs(dKL(.x) - 1e+10)  
                },
                interval = c(-100000, 100)
            )$minimum,
            subdivisions = length(reserve)
        )$value
    } else {
        corrconst <- 1
    }

    return(
        structure(
            switch(type,
                `lugannani-rice` = data.frame(
                    x     = reserve,
                    psi   = pnorm(ru, lower.tail = FALSE)
                            - dnorm(ru) * (1/ru - 1/su),
                    psi.1 = dnorm(ru) * vu / (su * myp * myzeta * corrconst),
                    psi.2 = pnorm(ru, lower.tail = FALSE)
                            - dnorm(ru) * (1/ru - 1/su * (1 - vu/(myp * myzeta * corrconst)))
                ),
                `jensen` = data.frame(
                    x     = reserve,
                    psi   = pnorm(ru + log(su / ru) / ru, lower.tail = FALSE),
                    psi.1 = pnorm(ru + log(su / ru) / ru, lower.tail = FALSE)
                            - pnorm(ru + log(su / (ru * (1 - vu / (myp * myzeta)))) / ru,
                                    lower.tail = FALSE),
                    psi.2 = pnorm(ru + log(su / (ru * (1 - vu / (myp * myzeta)))) / ru,
                                  lower.tail = FALSE)
                )
            ),
            reserve   = maxreserve,
            interval  = interval,
            sp.r      = ru,
            sp.s      = su,
            vu        = vu,
            corrconst = corrconst
        )
    )

#     return(
#         structure(
#             list(psi = psi, psi.1 = psi.1, psi.2 = psi.2),
#             compmethod  = 'saddlepoint',
#             riskproc    = eval(substitute(riskproc)),
#             parameters  = list(interval = interval,
#                                maxreserve = maxreserve,
#                                type = type),
#             diagnostics = list(corrconst = corrconst)
#         )
#     )

}
