hypoexpTvaru <- function(riskproc, type = c(), ...) {
    .psi <- hypoexpRuinprob(riskproc)$psi

    .tvaru <- function(prob) {
        .quant <- hypoexpVaru(prob, ...)
        return(
            rev(cumsum(rev(int.multi(f = .psi, nodes = c(.quant, Inf))))) / prob + .quant
        )
    }
    
return(.tvaru)
}
