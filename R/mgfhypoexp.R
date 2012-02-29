mgfhypoexp <- function(x, rate, difforder = 0){
    foo <- 1 / outer(rate, x, '-')
    prod(rate) * apply(foo, 2, prod) * switch(difforder + 1,
        1,
        colSums(foo),
        colSums(foo)^2 + colSums(foo^2)
    )
}
