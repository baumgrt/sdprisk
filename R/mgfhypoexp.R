mgfhypoexp <- function(x, rate, difforder = 0){
    inv.diff <- 1 / outer(rate, x, '-')
    prod(rate) * apply(inv.diff, 2, prod) * switch(difforder + 1,
        1,
        colSums(inv.diff),
        colSums(inv.diff)^2 + colSums(inv.diff^2)
    )
}
