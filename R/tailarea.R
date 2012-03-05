tailarea <- function(claims){
    if('cdf.tailarea' %in% names(claims)){
        return(claims$cdf.tailarea)
    }

    if('cdf' %in% names(claims)){
        mytailarea <- function(x){
            NULL
        }
        return(NULL)
    } else {
            stop('This method requires either the integrated tail area distribution function (i. e., the
                 normalized integrated tail distribution function of the claims) or the claim distribution
                 function.  Please refer to the help pages.')
    }
}
