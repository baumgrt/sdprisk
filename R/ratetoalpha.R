ratetoalpha <- function(rate){
    sapply(
        X = 1:length(rate),
        FUN = function(i){
            prod(
                rate[-i] / (rate[-i] - rate[i])
            )
        }
    )
}
