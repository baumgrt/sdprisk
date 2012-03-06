riskproc <- function(claims, premium, freq, variance){
    stopifnot(is.numeric(premium), premium > 0, is.numeric(freq), freq > 0,
              is.numeric(variance), variance >= 0, "mu" %in% names(claims),
              is.claiminfo(claims))
    mu <- mean(claims)
    structure(
        list(premium   = premium,
             freq      = freq,
             variance  = variance,
             diffusion = (variance != 0),
             p         = 1 - freq * mu / premium,
             q         = freq * mu / premium,
             beta      = premium / (freq * mu) - 1,
             zeta      = 2 * premium / variance,
             claims    = claims),
        class = c('riskproc', 'list')
    )
}
