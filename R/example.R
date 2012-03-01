#------------------------------------------------------------------------------+
# FILE: example.R                                                              |
# DATE: 2012-02-28, 16:50:05                                                   |
#------------------------------------------------------------------------------;

for(filename in dir(pattern = "[^example].*\\.R")){
    source(filename)
} ; rm(filename)

myprocess <- riskproc(
    claims   = claims(hypoexp = list(rates = c(3, 4))),
    premium  = 1,
    freq     = 1,
    variance = 0.4
)

# ruinprob(myprocess, method = 'fft', interval = 0.1, maxreserve = 10)
# ruinprob(myprocess, method = 'saddlepoint', type = 'jensen', interval = 0.1, maxreserve = 10)
# ruinprob(myprocess, method = 'saddlepoint', type = 'lugannani-rice', interval = 0.1, maxreserve = 10)

psi <- ruinprob(myprocess, method = 'hypoexp')
psi.b <- ruinprob(myprocess, method = 'bounds', interval = 0.1, maxreserve = 2)

x <- psi.b$x
lower <- psi.b$lower
upper <- psi.b$upper
rm(psi.b)

psi.lower <- stepfun(x, c(lower, 0), right = TRUE)
psi.upper <- stepfun(x, c(1, upper), right = FALSE)

par(mai = c(0.55, 0.55, 0.05, 0.05))
plot(psi.lower, col = 1, pch = 16, main = NA, xlab = NA, ylab = NA, las = 1)
plot(psi.upper, col = 1, pch = 16, add = TRUE)
curve(psi$psi(x), col = 2, add = TRUE, lwd = 2, from = 0, to = 2.5)
box()
