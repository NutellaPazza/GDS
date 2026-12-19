# Writing the formulas. Every formula is valid R code that gives the result.

fmt <- function(v) vapply(v, function(z) format(z, digits = 10, scientific = FALSE, trim = TRUE), "")

# numbers that go after a minus sign or under a power need brackets if negative
br <- function(v) ifelse(v < 0, paste0("(", fmt(v), ")"), fmt(v))

# a proportion as a decimal if that is exact, otherwise as count/n
fmt_prop <- function(p, count, n) {
  exact <- abs(round(p, 4) - p) < 1e-10
  ifelse(exact | is.na(count), fmt(p), paste0(fmt(count), "/", fmt(if (is.null(n)) NA else n)))
}

# sum of value * frequency; with counts the sum is divided by n
txt_sum <- function(d, value) {
  d$value <- value
  d <- d[d$prop > 0, ]
  if (anyNA(d$count)) return(paste0("(", paste0(d$value, "*", fmt(d$prop), collapse = " + "), ")"))
  paste0("(", paste0(d$value, "*", fmt(d$count), collapse = " + "), ")/", fmt(sum(d$count)))
}

# long formulas go to a new line only after an operator, so they can be pasted in R
show_formula <- function(txt, note = TRUE) {
  z <- gsub(" ([-+*/]) ", "~\\1 ", txt)
  z <- strwrap(z, width = max(40, min(getOption("width"), 90) - 4), prefix = "  ")
  cat("Formula:\n", paste0(gsub("~", " ", z), collapse = "\n"), "\n", sep = "")
  if (note)
    cat("Approximate value: the observations are assumed to be uniformly distributed\n",
        "within each class, since the exact data are not available.\n", sep = "")
}
