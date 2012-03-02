hypoexpRuinprob <- function(riskproc){
    stopifnot(is.hypoexp(riskproc))
    myclaims <- get('claims', eval(substitute(riskproc)))

    mycoef <- myclaims$hypoexp$coef
    myrates <- myclaims$hypoexp$rates
    mymu <- myclaims$mu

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

    psi <- function(x){
        x[which(x < 0)] <- 0
        Re(drop(exp(outer(x, -myr)) %*% myC))
    }

    psi.1 <- function(x){
        x[which(x < 0)] <- 0
        Re(drop(exp(outer(x, -myr)) %*% myC1))
    }

    psi.2 <- function(x){
        x[which(x < 0)] <- 0
        Re(drop(exp(outer(x, -myr)) %*% myC2))
    }

    structure(
        list(psi = psi, psi.1 = psi.1, psi.2 = psi.2),
        C = myC, C1 = myC1, C2 = myC2, r = myr
    )
}
