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
# ruinprob(myprocess, method = 'bounds', interval = 0.1, maxreserve = 10)
# ruinprob(myprocess, method = 'saddlepoint', type = 'jensen', interval = 0.1, maxreserve = 10)
# ruinprob(myprocess, method = 'saddlepoint', type = 'lugannani-rice', interval = 0.1, maxreserve = 10)
# ruinprob(myprocess, method = 'hypoexp')
