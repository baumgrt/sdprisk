int.multi <- function(f, nodes, ...) {
    unname(unlist(mapply(
        FUN      = stats::integrate,
        lower    = utils::head(nodes, -1L),
        upper    = utils::tail(nodes, -1L),
        MoreArgs = list(f = f, ...)
    )[1L, ]))
}
