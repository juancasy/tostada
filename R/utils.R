# Internal functions shared by the readers ------------------------------------

# Position of the first line with at least ncol fields, all of them numbers.
# It allows to read files with and without header lines.
first_data_line <- function(lines, ncol = 1) {
  fields <- strsplit(trimws(lines), "[[:space:]]+")
  is_data <- vapply(fields, function(x) {
    length(x) >= ncol && !anyNA(suppressWarnings(as.numeric(x)))
  }, logical(1))
  if (!any(is_data)) stop("No data found in the file", call. = FALSE)
  which(is_data)[1]
}

# Reads a table of numbers separated by blanks, whatever its header
read_numeric_table <- function(filename, col.names) {
  lines <- readLines(filename, warn = FALSE)
  first <- first_data_line(lines, length(col.names))
  utils::read.table(text = lines[first:length(lines)], col.names = col.names,
                    stringsAsFactors = FALSE)
}
