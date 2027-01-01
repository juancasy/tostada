#' n_minmax
#'
#' \code{n_minmax} determines the smallest radial order (n) among all the
#'     max(n, L)
#'
#'
#' This function takes one argument, a dataframe with the synthetic oscillation
#' spectra read from read_graco, read_adipls, read_gyre, or read_losc.
#'
#'
#' @param model.df DataFrame.
#' @return It returns a single numeric value
#'
#'
#'
#' @examples
#' model <- read_filou(system.file("extdata", "filou_rotating.frq",
#'                                 package = "tostada"))
#' n_minmax(model)
#' @export
n_minmax <- function(model.df) {
  L <- unique(model.df$l)
  min(sapply(L, function(x) max(model.df$n[which(model.df$l == x)])))
}
