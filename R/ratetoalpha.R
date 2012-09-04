ratetoalpha <- function(rate) {
    stopifnot(is.numeric(rate), all(is.finite(rate)))

    sapply(seq.int(along.with = rate),
           function(i) {
               prod(rate[-i] / (rate[-i] - rate[i]))
           }
    )
}
