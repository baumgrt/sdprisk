#------------------------------------------------------------------------------+
# FILE: example.R                                                              |
# DATE: 2012-02-28, 16:50:05                                                   |
#------------------------------------------------------------------------------;

for (filename in dir(pattern = "[^example].*\\.R")) {
    source(filename)
}
rm(filename)
mylib <- paste('../src/rpbounds', .Platform$dynlib.ext, sep = '')
mysrc <- paste('../src/rpbounds', '.c', sep = '')
if (!file.exists(mylib)) {
    shell(paste('R CMD SHLIB -c', mysrc))
}
rm(mysrc)
dyn.load(mylib)

myprocess <- riskproc(
    claims   = claims(hypoexp = list(rates = c(1, 10))),
    premium  = 2,
    freq     = 1,
    variance = 0.4
)

# myprocess$claims$cdf.tailarea <- NULL

# psi <- ruinprob(process = myprocess, method = 'hypoexp')
# psi.fft <- ruinprob(process = myprocess, method = 'fft', interval = 0.01, maxreserve = 40.95)
# ruinprob(process = myprocess, method = 'saddlepoint', type = 'jensen', interval = 0.1, maxreserve = 10)
# ruinprob(process = myprocess, method = 'saddlepoint', type = 'lugannani-rice', interval = 0.1, maxreserve = 10)

# psi.b <- ruinprob(process = myprocess, method = 'bounds', interval = 0.01, maxreserve = 10,
#                   type = 'richardson', use.splines = FALSE)

## Plot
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

# dyn.unload(mylib)
# rm(mylib)
