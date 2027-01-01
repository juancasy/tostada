#' n_maxmin
#'
#' \code{n_maxmin} determines the largest radial order (n) among all the
#'     min(n, L)
#'
#'
#' This function takes one argument, a dataframe with the synthetic oscillation
#' spectra read from read_graco, read_adipls, read_gyre, or read_losc.
#'
#'
#' @param model.df dataframe.
#' @param mono logical option (default FALSE) to calculate minimum n value
#' from which the n vector is monotonic (i.e. diff(n)=1).
#'
#' @return It returns a single numeric value
#'
#'
#'
#' @examples
#' model <- read_filou(system.file("extdata", "filou_rotating.frq",
#'                                 package = "tostada"))
#' n_maxmin(model)
#' @export
n_maxmin <- function(model.df, mono = F){
  L <- unique(model.df$l)
  nmin <- sapply(L, function(x) {
    nn <- sort(unique(model.df$n[which(model.df$l == x)]))
    jumps <- which(diff(nn) > 1)
    if (mono && length(jumps) > 0) nn[max(jumps) + 1] else nn[1]
  })
  max(nmin)
}
