saddlepointSensitivity <- function(process, ...) {

    varu  <- saddlepointVaru(process)
    tvaru <- saddlepointTvaru(process, ...)

    return(list(varu.sens  = function(prob) {
                    v <- attr(varu(prob), 'saddlepoint')
                    return(-sqrt(process[['KL.d2']](v)) / stats::dnorm(process[['rv']](v)))
                },
                tvaru.sens = function(prob) {
                    return((varu(prob) - tvaru(prob)) / prob)
                }))
}
