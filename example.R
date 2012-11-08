#------------------------------------------------------------------------------+
# FILE: example.R                                                              |
# DATE: 2012-02-28, 16:50:05                                                   |
#------------------------------------------------------------------------------;

## Import every R file in the directory 'R'
for (filename in dir(path = './R', pattern = "[^example].*\\.R")) {
    source(paste('./R', filename, sep = '/'))
}

## Compile the library if it is missing or out of date, then load it.
# mylib <- paste('./src/rpbounds', .Platform$dynlib.ext, sep = '')
# mysrc <- paste('./src/rpbounds', '.c', sep = '')
# if (!file.exists(mylib) | file.info(mylib)$mtime < file.info(mysrc)$mtime) {
#     if (is.loaded('rpbounds')) {
#         dyn.unload(mylib)
#     }
#     if (.Platform$OS.type == 'windows') {
#         shell(paste('R CMD SHLIB', mysrc))
#     } else {
#         system(paste('R CMD SHLIB', mysrc))
#     }
# }
# if (!is.loaded('rpbounds')) {
#     dyn.load(mylib)
# }

## Define a 'riskproc' object containing a compound Poisson risk process
## with diffusion with hypo-exponentially(1, 10) distributed claims,
## a premium rate of 2, a claim frequency of 1 and a diffusion
## volatility of sqrt(0.4).  Note that all objects necessary for the
## subsequent calculations are stored within this 'riskproc' object.
myprocess <- riskproc(claims   = claiminfo(hypoexp = list(rates = c(1.0, 10.0))),
                      premium  = 2.0,
                      freq     = 1.0,
                      variance = 0.4)

## Uncomment this in order to force 'boundsRuinprob()' to compute
## a rough approximation to the integrated tail area distribution
## function.
## NOTE:  This does not yet work correctly.
## TO DO: Fix the algorithm using the method of bounds. 
# myprocess$claims$cdf.tailarea <- NULL

## In case of hypo-exponentially distributed claim amounts, we are able
## to compute the theoretical probability of ruin.  So this is the real
## deal!
psi <- ruinprob(process = myprocess,
                method  = 'hypoexp')

## Use the other methods to compute an approximation to the probability
## of ruin.

psi.fft <- ruinprob(process    = myprocess,
                    method     = 'fft',
                    interval   = 0.01,
                    maxreserve = 40.96)

psi.s <- ruinprob(process   = myprocess,
                  method    = 'saddlepoint',
                  jensen    = FALSE,
                  normalize = FALSE)

psi.sn <- ruinprob(process   = myprocess,
                   method    = 'saddlepoint',
                   jensen    = FALSE,
                   normalize = TRUE)

psi.s.star <- ruinprob(process = myprocess,
                       method  = 'saddlepoint',
                       jensen  = TRUE)

# psi.b <- ruinprob(process     = myprocess,
#                   method      = 'bounds',
#                   richardson  = TRUE,
#                   interval    = 0.01,
#                   maxreserve  = 10.0,
#                   use.splines = FALSE)

## Plot some stuff
# par(mai = c(0.55, 0.55, 0.05, 0.05), las = 1)
# plot(0, 0, type = 'n', ylim = c(0, 1), xlim = c(0, 2.5), main = NA, xlab = NA, ylab = NA)
# 
# x <- seq.int(0, attr(psi.b, 'parameters')$maxreserve, attr(psi.b, 'parameters')$interval)
# x1 <- (x - attr(psi.b, 'parameters')$interval / 2)[-1]
# 
# curve(psi$psi(x),   col = 'red', lwd = 2, from = 0, to = 2.5, lty = 1, add = TRUE)
# curve(psi$psi.1(x), col = 'red', lwd = 2, from = 0, to = 2.5, lty = 2, add = TRUE)
# 
# plot(psi.b$psi.lower, col = 1, pch = 16, add = TRUE)
# plot(psi.b$psi.upper, col = 1, pch = 16, add = TRUE)
# points(x1, psi.b$psi(x1), type = 'p', pch = 17, col = 'blue')
# 
# curve(psi.b$psi.1(x), col = 'blue', lty = 2, add = TRUE)
# points(x1, psi.b$psi.1(x1), col = 'blue', pch = 17)
# 
# box()

## Unload the library again (so that it can be recompiled in the
## meantime) and do some clean-up.
# if (is.loaded('rpbounds')) {
#     dyn.unload(mylib)
# }
# rm(mylib, mysrc)
rm(filename)
