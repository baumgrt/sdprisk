#------------------------------------------------------------------------------+
# FILE: hypoexpRuinprob.R                                                      |
# DATE: 2012-02-25, 16:36:35                                                   |
#------------------------------------------------------------------------------;

require(polynom)

hypoexpRuinprob <- function(riskproc){
    stopifnot(is.hypoexp(riskproc$claims))

    mycoef <- riskproc$claims$hypoexp$coef
    myrates <- riskproc$claims$hypoexp$rates
    mymu <- riskproc$claims$mu

    myp <- riskproc$p
    myzeta <- riskproc$zeta

    mypoly.factors <- polynom::as.polylist(
        lapply(
            X = myrates,
            FUN = function(arg){
                c(arg, -1)
            }
        )
    )

    mypoly.rhs <- mymu * polynom::polynomial(c(myzeta, -1)) * prod(mypoly.factors)
    mypoly.lhs <- myzeta * (1 - myp) * sum(
        polynom::as.polylist(lapply(
            X = 1:length(mypoly.factors),
            FUN = function(ind){
                mycoef[ind] * prod(mypoly.factors[-ind])
            }
        ))
    )

    myr <- polynom:::solve.polynomial(mypoly.lhs - mypoly.rhs)

    myC <- solve(
        a = rbind(
            outer(myrates, myr, FUN = function(beta, r){beta / (beta - r)}),
            rep.int(1, length(myr))
        ),
        b = rep.int(1, length(myr))
    )

    myC1 <- myr * myC / (myp * myzeta)

    myC2 <- myC - myC1

    return(
        structure(
            list(
                psi   = Vectorize(function(x){Re(drop(myC  %*% exp(-myr * x)))}),
                psi.1 = Vectorize(function(x){Re(drop(myC1 %*% exp(-myr * x)))}),
                psi.2 = Vectorize(function(x){Re(drop(myC2 %*% exp(-myr * x)))})
            ),
            C = myC,
            C1 = myC1,
            C2 = myC2,
            r = myr
        )
    )
}
