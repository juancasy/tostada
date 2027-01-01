#' read_gyre
#'
#' \code{read_gyre} reads GYRE oscillation files
#'
#' This function takes one argument, the GYRE file (.txt) to be read with full
#' path. It stores the result in an R dataframe.
#'
#'
#' @param filename String, scalar. GYRE oscillation file.
#' @param header Logic. If TRUE then header of file is read (default F).
#' @return A column-named dataframe containing the following data
#'         l: the mode degree
#'         npg: the mode radial order (n_p - n_g)
#'         np: number of nodes as P mode
#'         ng: number of nodes as G mode
#'         sig: frequency in microHz
#'         sigi: imaginary part of the frequency
#'         n: the same as npg, the name used by \code{\link{l_sep}}
#'
#'
#'
#' @examples
#' sun <- read_gyre(system.file("extdata", "gyre_sun.txt", package = "tostada"))
#' l_sep(sun, L = 0)
#' @seealso \code{\link{read_adipls}}, \code{\link{read_losc}}, and
#'     \code{\link{read_graco}}
#' @export
read_gyre <- function(filename = NULL,
                      header = FALSE) {
  # Reading the data
  if (header) {
    no_skip <- 6
    #To be used when GYRE files contains actual header
    #header <- scan(filename, what = character(), nlines = 7, quiet = T)
    data = utils::read.csv(
      filename,
      header = FALSE,
      sep = "",
      skip = no_skip,
      stringsAsFactors = FALSE,
      col.names = c("l", "npg", "np", "ng", "sig", "sigi")
    )

  }
  else {
    no_skip <- 6
    data = utils::read.csv(
      filename,
      header = FALSE,
      sep = "",
      skip = no_skip,
      stringsAsFactors = FALSE,
      col.names = c("l", "npg", "np", "ng", "sig", "sigi")
    )
  }
  data$n <- data$npg # Name used by l_sep, s_sep and n_range
  data$amp <- 1 # This adds the amplitude variable to the dataframe
  return(data)
}
