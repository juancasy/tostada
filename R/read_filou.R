#' read_filou
#'
#' \code{read_filou} reads FILOU oscillation files
#'
#' This function takes one argument, the FILOU file (.frq) to be read with full
#' path. It stores the result in an R dataframe.
#'
#'
#' @param filename String, scalar. Input FILOU oscillation file (.frq)
#' @return A column-named dataframe containing the following data
#'         l: (integer) mode degree
#'         n: (integer) mode radial node
#'         m: (integer) azimuthal order
#'         sig: (double float) oscillation frequency in microHz
#'         fc: (integer) Id of the mode with which is coupled
#'         No: Mode Id
#'         pc: (double float) coupling coefficient
#'         I0: (double float) mode inertia
#'         amp: amplitude, always 1
#'
#'         All data included in file header is stored as attributes. To see all
#'         attributes use:
#'                attributes(yourobject)
#'         To select one particular attribute use
#'                attr(yourobject, "name-of-attribute")
#'
#'
#'
#'
#' @examples
#' model <- read_filou(system.file("extdata", "filou_rotating.frq",
#'                                 package = "tostada"))
#' head(model)
#' attr(model, "mass")
#'
#' @seealso \code{\link{read_adipls}}, \code{\link{read_losc}},
#'     \code{\link{read_graco}}, and \code{\link{read_gyre}}
#'
#' @export
read_filou <- function(filename = NULL) {
  lines <- readLines(filename, warn = FALSE)
  fields <- strsplit(trimws(lines), "[[:space:]]+")

  # The header ends with the names of the columns: n l m nu f(c) ...
  is_names <- vapply(fields, function(x) {
    length(x) > 3 && identical(x[1:3], c("n", "l", "m"))
  }, logical(1))
  if (!any(is_names)) stop("This is not a FILOU oscillation file")
  last <- which(is_names)[1]

  data <- utils::read.csv(
    text = lines[-seq_len(last)],
    header = FALSE,
    sep = "",
    stringsAsFactors = FALSE,
    col.names = c("n", "l", "m",
                  "sig", "fc", "No",
                  "pc", "I0"),
    colClasses = c("integer", "integer", "integer",
                   "numeric", "integer", "integer",
                   "numeric", "numeric")
  )

  header <- filou_header(lines[seq_len(last - 1)])
  for (i in names(header)) attr(data, i) <- header[[i]]

  data$amp <- 1 # This adds the amplitude variable to the dataframe
  return(data)
}

# Header of a FILOU file as a list. Each line of names is followed by a line with
# its values: they are read by name, because their number and order change with
# the version of the code.
filou_header <- function(lines) {
  lines <- trimws(lines)
  lines <- lines[nzchar(lines)]
  fields <- strsplit(lines, "[[:space:]]+")
  first <- fields[[1]]
  sm <- which(lines == "SM")[1]
  out <- list(code = first[1], version = first[2], model = fields[[sm + 1]][1])

  # label in the file (lower case, without "_") = name of the attribute
  attribute <- c(sc = "sc", nodes = "nodes", ngrid = "nshell", bsorder = "bso",
                 modes = "modes", m = "mass", r = "radius", l = "lum",
                 teff = "teff", logg = "logg", xc = "xc", x0 = "x0", z0 = "z0",
                 age = "age", wroti = "wroti", wrots = "wrots",
                 epsilon = "epsilon", nuroti = "nuroti", nurots = "nurots",
                 gmr3 = "gmr3", numin = "numin", numax = "numax",
                 lmin = "lmin", lmax = "lmax", wnorm = "wnorm",
                 nufund = "nufund", nuco = "nuco", nubv = "vais",
                 nucoup = "nucoup", ncoup = "ncoup")
  text <- c("sc", "nodes", "modes")

  i <- sm + 2
  while (i < length(lines)) {
    label <- tolower(gsub("_", "", fields[[i]]))
    if (!all(label %in% names(attribute))) {   # title of a section
      i <- i + 1
      next
    }
    value <- fields[[i + 1]]
    for (k in seq_len(min(length(label), length(value)))) {
      name <- attribute[[label[k]]]
      out[[name]] <- if (name %in% text) value[k] else as.numeric(value[k])
    }
    i <- i + 2
  }
  out
}
