ratetoalpha <- function(rate) {
    stopifnot(is.numeric(rate), all(is.finite(rate)))

    sapply(X   = seq_along(rate),
           FUN = function(i) {
               prod(rate[-i] / (rate[-i] - rate[i]))
           }
    )
}
