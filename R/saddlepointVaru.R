saddlepointVaru <- function(process, type = 2L) {

    switch(type,
        { # TYPE 1 (switching back and forth between the monetary domain and the frequency
          # domain)
            vx  <- get('vx', process)
            phi <- function(x, prob, i) {
                if (i == 0L) {
                    return(stats::qexp(prob, adjcoef(process), lower.tail = FALSE))
                } else {
                    v <- vx(x)
                    return(x + 0.5 * (stats::qnorm(prob)^2.0 - v$z^2.0) / v$v)
                }
            }
            varu <- function(prob, n = 4L) {
                stopifnot(n >= 0L)
                for(i in 0L:n) {
                    x <- phi(x, prob, i)
                }
                return(x)
            }
        },
        { # TYPE 2 (iteration in the frequency domain)
            zv    <- get('zv', process)
            KL.d1 <- get('KL.d1', process)
            KL.d2 <- get('KL.d2', process)

            phi <- function(v, prob, i) {
                if (i == 0L) {
                    return(adjcoef(process) * (1.0 + 1.0 / log(prob)))
                } else {
                    if (i == 1L) {
                        div <- stats::qexp(prob, adjcoef(process), lower.tail = FALSE)
                    } else {
                        div <- v * KL.d2(v)
                    }
                    return(v + 0.5 * (stats::qnorm(prob)^2.0 - zv(v)^2.0) / div)
                }
            }
            varu <- function(prob, n = 4L) {
                stopifnot(n >= 0L)
                for(i in 0L:n) {
                    v <- phi(v, prob, i)
                }
                return(structure(KL.d1(v), saddlepoint = v))
            }
        }
    )

    return(varu)
}
