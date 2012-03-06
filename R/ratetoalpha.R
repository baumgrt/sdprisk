ratetoalpha <- function(rate){
    sapply(1:length(rate),
           function(i){
               prod(rate[-i] / (rate[-i] - rate[i]))
           }
    )
}
