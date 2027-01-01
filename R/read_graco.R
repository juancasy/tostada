#' read_graco
#'
#' \code{read_graco} reads GraCo oscillation files
#'
#' This function takes one argument, the GraCo file (.dat) to be read with full
#' path. It stores the result in an R dataframe.
#'
#'
#' @param filename String, scalar. Input GraCo oscillation file
#' @param header Logic. If TRUE then header of file is read (default F)
#' @return A column-named dataframe containing the following data
#'         l: the mode degree
#'         n: the mode radial node
#'         w2: squared oscillation frequency normalized to GMR
#'         sig: oscillation frequency in microHz
#'         P: oscillation period in days
#'         Q: oscillation constant
#'         NP: number of nodes as P mode
#'         NG: number of nodes as G mode
#'
#'
#'
#' @examples
#' \dontrun{
#'   read_graco('/myhome/gracofile.dat')
#' }
#'
#' @seealso \code{\link{read_adipls}}, \code{\link{read_losc}}, and
#'     \code{\link{read_gyre}}
#'
#' @export
read_graco <- function(filename = NULL,
                       header = FALSE) {
  # Reading the data
  data <- read_numeric_table(filename, c("l", "n", "w2", "sig", "p", "q",
                                         "np", "ng"))

  # Lines of the header look like "log Teff = 3.99"
  if (header) {
    lines <- readLines(filename, warn = FALSE)
    lines <- lines[seq_len(first_data_line(lines, 8) - 1)]
    value <- function(name) {
      i <- grep(paste0("^\\s*", name, "\\s*="), lines)
      if (length(i) == 0) return(NA_character_)
      trimws(sub("^[^=]*=", "", lines[i[1]]))
    }
    attr(data, "model") <- value("Model")
    attr(data, "mass") <- as.numeric(value("Mass"))
    attr(data, "logteff") <- as.numeric(value("log Teff"))
    attr(data, "logg") <- as.numeric(value("log g"))
  }
  data$amp <- 1 # This adds the amplitude variable to the dataframe
  return(data)
}
