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

# fftRuinprob(myprocess, 0.1, 10)
# boundsRuinprob(myprocess, 0.1, 10)
# saddlepointRuinprob(myprocess, type = 'jensen', 0.1, 10)
# saddlepointRuinprob(myprocess, type = 'lugannani-rice', 0.1, 10)
# hypoexpRuinprob(myprocess)
