# Reading the input: every function works on the same small table, with one row
# per class and the columns label, low, up, count (or NA) and prop.

stop_cls <- function(...) stop(paste0(...), call. = FALSE)

NUM <- "[-+]?[0-9]*\\.?[0-9]+(?:[eE][-+]?[0-9]+)?"

# "[10,20)", "(10;20]", "10-20", "10 to 20", "200+", ">200", "<5"
# -> matrix with low and up; NA when the label is not a class
parse_classes <- function(labels) {
  s <- gsub("[[:space:]]+", " ", trimws(labels))
  low <- up <- rep(NA_real_, length(s))
  end <- paste0("(", NUM, "|[-+]?Inf)")
  closed <- paste0("^[[(\\]]? ?", end, " ?(?:,|;|:|/|-|to) ?", end, " ?[])\\[]?$")
  above <- paste0("^(?:(?:>|>=|over) ?(", NUM, ")|(", NUM, ") ?\\+)$")
  below <- paste0("^(?:<|<=|under|up to) ?(", NUM, ")$")
  for (i in seq_along(s)) {
    m <- regmatches(s[i], regexec(closed, s[i], perl = TRUE))[[1]]
    if (length(m)) { low[i] <- as.numeric(m[2]); up[i] <- as.numeric(m[3]); next }
    m <- regmatches(s[i], regexec(above, s[i], perl = TRUE))[[1]]
    if (length(m)) { low[i] <- as.numeric(m[nzchar(m)][2]); up[i] <- Inf; next }
    m <- regmatches(s[i], regexec(below, s[i], perl = TRUE))[[1]]
    if (length(m)) { low[i] <- -Inf; up[i] <- as.numeric(m[2]) }
  }
  cbind(low = low, up = up)
}

is_whole <- function(v) all(abs(v - round(v)) < 1e-9)

# Counts, proportions or percentages? Returns counts (or NULL), props and n.
read_freq <- function(freq, n) {
  if (!is.numeric(freq) || anyNA(freq) || any(freq < 0) || sum(freq) <= 0)
    stop_cls("'freq' must contain the counts or the proportions of the classes.")
  tot <- sum(freq)
  if (all(freq <= 1) && abs(tot - 1) <= 0.02) {
    if (abs(tot - 1) > 1e-9)
      message("Note: the proportions add up to ", fmt(tot), ", not to 1. They are used as they are.")
    return(list(count = NULL, prop = freq, n = n))
  }
  if (!is_whole(freq)) {
    if (abs(tot - 100) <= 2) return(list(count = NULL, prop = freq / 100, n = n))
    stop_cls("'freq' adds up to ", fmt(tot), ". Proportions must add up to 1 and counts must be whole numbers.")
  }
  if (abs(tot - 100) < 1e-9 && is.null(n))
    message("Note: 'freq' is read as counts with n = 100. ",
            "If these are percentages, divide them by 100.")
  if (!is.null(n) && abs(n - tot) > 1e-9) {
    if (abs(tot - 100) < 1e-9) return(list(count = NULL, prop = freq / 100, n = n))
    stop_cls("The counts add up to ", fmt(tot), ", but n is ", fmt(n), ".")
  }
  list(count = freq, prop = freq / tot, n = tot)
}

make_table <- function(label, low, up, fr) {
  d <- data.frame(label = label, low = low, up = up, prop = fr$prop)
  d$count <- if (is.null(fr$count)) NA_real_ else fr$count
  d <- d[order(d$low, d$up), ]
  rownames(d) <- NULL
  if (any(d$up <= d$low))
    stop_cls("The class '", d$label[which(d$up <= d$low)[1]], "' does not go from a smaller to a larger number.")
  k <- nrow(d)
  if (k > 1) {
    gap <- d$low[-1] - d$up[-k]
    if (any(gap < -1e-9)) {
      i <- which(gap < -1e-9)[1]
      stop_cls("The classes '", d$label[i], "' and '", d$label[i + 1], "' overlap.")
    }
    if (any(gap > 1e-9)) {
      i <- which(gap > 1e-9)[1]
      message("Note: there is a gap between the classes '", d$label[i], "' and '", d$label[i + 1], "'.")
    }
  }
  attr(d, "n.obs") <- fr$n
  d
}

# One endpoint is missing. It is not guessed, since a wrong one would give a wrong
# result: the message shows what to write.
stop_missing_endpoint <- function(v) {
  k <- length(v)
  hint <- if (min(v) > 0)
    paste0("If the first class starts from 0, write c(", paste(fmt(c(0, v)), collapse = ", "), ").")
  else
    paste0("Probably the end of the last class is missing: add it after ", fmt(v[k]), ".")
  stop_cls("One endpoint is missing: ", k, " classes need ", k + 1, " endpoints, because you must write\n",
           "both where the first class starts and where the last one ends.\n", hint)
}

# x and freq arrive unevaluated, so that gds.cls.mean(Income, data = df) works
read_input <- function(x, freq, data, n, env) {
  get_it <- function(e) if (is.null(data)) eval(e, env) else eval(e, data, env)
  if (!is.null(data) && !is.data.frame(data)) stop_cls("'data' must be a data frame.")
  v <- get_it(x)
  fr <- get_it(freq)
  if (is.data.frame(v) && ncol(v) == 1) v <- v[[1]]
  if (!is.null(data) && is.character(v) && length(v) == 1 && v %in% names(data)) v <- data[[v]]
  if (!is.null(n) && (!is.numeric(n) || length(n) != 1 || is.na(n) || n < 2))
    stop_cls("'n' must be the number of observations.")

  # a table typed by hand: endpoints or class labels, plus the frequencies
  if (!is.null(fr)) {
    if (is.numeric(v)) {
      if (length(v) == length(fr) && !anyNA(v)) stop_missing_endpoint(v)
      if (length(v) != length(fr) + 1)
        stop_cls("With ", length(fr), " frequencies you need ", length(fr) + 1,
                 " endpoints, but there are ", length(v), ".\n",
                 "Example: gds.cls.mean(c(0, 10, 20, 50), freq = c(0.2, 0.5, 0.3))")
      if (anyNA(v) || any(diff(v) <= 0)) stop_cls("The endpoints must go from the smallest to the largest.")
      k <- length(fr)
      lab <- paste0("[", fmt(v[-(k + 1)]), ",", fmt(v[-1]), c(rep(")", k - 1), "]"))
      return(make_table(lab, v[-(k + 1)], v[-1], read_freq(fr, n)))
    }
    v <- as.character(v)
    if (length(v) != length(fr))
      stop_cls("There are ", length(v), " classes and ", length(fr), " frequencies: they must be the same number.")
    ends <- check_labels(v)
    return(make_table(v, ends[, "low"], ends[, "up"], read_freq(fr, n)))
  }

  # a variable of a data frame
  if (is.numeric(v))
    stop_cls("This variable is not in classes: it contains the exact numbers.\n",
             "Use the normal functions (mean, var, distr.summary.x...). ",
             "For a table typed by hand, add the frequencies with 'freq ='.")
  if (!is.factor(v) && !is.character(v)) stop_cls("This is not a variable measured in classes.")
  lab <- if (is.factor(v)) levels(v) else sort(unique(v[!is.na(v)]))
  if (!length(lab) || all(is.na(v))) stop_cls("This variable is empty.")
  ends <- check_labels(lab)
  if (anyNA(v)) message("Note: ", sum(is.na(v)), " missing values are not counted.")
  cnt <- as.numeric(table(factor(v, levels = lab)))
  if (!is.null(n) && n != sum(cnt)) stop_cls("'n' is only needed for a table typed by hand.")
  make_table(lab, ends[, "low"], ends[, "up"], list(count = cnt, prop = cnt / sum(cnt), n = sum(cnt)))
}

check_labels <- function(lab) {
  ends <- parse_classes(lab)
  bad <- is.na(ends[, "low"]) | is.na(ends[, "up"])
  if (any(bad))
    stop_cls("This variable is not in classes: '", lab[which(bad)[1]], "' is not an interval like [10,20).")
  ends
}

need_closed <- function(d, what) {
  open <- d$prop > 0 & (is.infinite(d$low) | is.infinite(d$up))
  if (any(open))
    stop_cls("The class '", d$label[which(open)[1]], "' has no limit on one side, so the ", what,
             " cannot be calculated.\nChoose a limit and type the table by hand, ",
             "for example gds.cls.mean(c(0, 50, 100, 300), freq = c(...)).")
}
