# ---- calculations on the table of the classes ------------------------------

mid <- function(d) (d$low + d$up) / 2

calc_mean <- function(d) {
  need_closed(d, "mean")
  u <- d$prop > 0
  list(value = sum(mid(d)[u] * d$prop[u]),
       txt = sub("^\\((.*)\\)$", "\\1", txt_sum(d, fmt(mid(d)))))
}

calc_var <- function(d) {
  need_closed(d, "variance")
  n <- attr(d, "n.obs", exact = TRUE)
  u <- d$prop > 0
  m <- sum(mid(d)[u] * d$prop[u])
  v <- sum(mid(d)[u]^2 * d$prop[u]) - m^2
  txt <- paste0(txt_sum(d, paste0(br(mid(d)), "^2")), " - ", br(m), "^2")
  if (!is.null(n)) {
    v <- v * n / (n - 1)
    txt <- paste0("(", fmt(n), "/", fmt(n - 1), ") * (", txt, ")")
  }
  list(value = v, txt = txt)
}

calc_sd <- function(d) {
  v <- calc_var(d)
  list(value = sqrt(v$value), txt = paste0("sqrt(", v$txt, ")"))
}

calc_cv <- function(d) {
  s <- calc_sd(d); m <- calc_mean(d)
  if (abs(m$value) < 1e-12) stop_cls("The mean is 0, so the coefficient of variation cannot be calculated.")
  list(value = s$value / abs(m$value), txt = paste0(fmt(s$value), "/", fmt(abs(m$value))))
}

# value that leaves a proportion p of the observations below it
calc_percentile <- function(d, p) {
  d <- d[d$prop > 0, ]
  cum <- cumsum(d$prop)
  k <- which(cum >= p - 1e-9)[1]
  if (is.na(k)) k <- nrow(d)
  lo <- d$low[k]; up <- d$up[k]
  if (is.infinite(lo) || is.infinite(up))
    stop_cls("The ", fmt(100 * p), "th percentile is in the class '", d$label[k],
             "', which has no limit on one side: it cannot be calculated.")
  before <- if (k == 1) 0 else cum[k - 1]
  n <- attr(d, "n.obs", exact = TRUE)
  cnt.before <- if (k == 1) 0 else sum(d$count[seq_len(k - 1)])
  if (is.null(n)) n <- sum(d$count)
  list(value = lo + (p - before) / (d$prop[k] / (up - lo)),
       txt = paste0(fmt(lo), " + (", fmt(p), " - ", fmt_prop(before, cnt.before, n), ")/(",
                    fmt_prop(d$prop[k], d$count[k], n), "/", fmt(up - lo), ")"),
       class = d$label[k])
}

# proportion of observations between two values
calc_prop <- function(d, from, to) {
  n <- attr(d, "n.obs", exact = TRUE)
  d <- d[d$prop > 0, ]
  a <- pmax(d$low, from); b <- pmin(d$up, to)
  whole <- d$low >= from & d$up <= to
  part <- !whole & b > a
  if (any(part & (is.infinite(d$low) | is.infinite(d$up))))
    stop_cls("The class '", d$label[which(part & (is.infinite(d$low) | is.infinite(d$up)))[1]],
             "' has no limit on one side and cannot be split.")
  share <- ifelse(whole, 1, ifelse(part, (b - a) / (d$up - d$low), 0))
  p <- fmt_prop(d$prop, d$count, n)
  txt <- ifelse(whole, p, paste0(p, "*", fmt(b - a), "/", fmt(d$up - d$low)))
  txt <- txt[share > 0]
  list(value = sum(d$prop * share), txt = if (length(txt)) paste(txt, collapse = " + ") else "0", n = n)
}

dens <- function(d) ifelse(is.infinite(d$up - d$low), NA, d$prop / (d$up - d$low))

# ---- functions for the user --------------------------------------------------

# reads the arguments of the calling function, without evaluating x and freq
input_of_caller <- function(env, data, n) {
  if (eval(quote(missing(x)), env)) stop_cls("Write the variable, for example gds.cls.mean(df$Income).")
  x <- eval(quote(substitute(x)), env)
  freq <- eval(quote(substitute(freq)), env)
  read_input(x, freq, data, n, parent.frame(2))
}

check_f <- function(f) if (!is.logical(f) || length(f) != 1 || is.na(f)) stop_cls("'f' must be TRUE or FALSE.")

give <- function(res, f) {
  check_f(f)
  if (f) {
    if (!is.null(res$class)) cat("Class: ", res$class, "\n", sep = "")
    show_formula(res$txt)
  }
  res$value
}

gds.cls.mean <- function(x, freq = NULL, f = FALSE, data = NULL, n = NULL)
  give(calc_mean(input_of_caller(environment(), data, n)), f)

gds.cls.var <- function(x, freq = NULL, f = FALSE, data = NULL, n = NULL)
  give(calc_var(input_of_caller(environment(), data, n)), f)

gds.cls.sd <- function(x, freq = NULL, f = FALSE, data = NULL, n = NULL)
  give(calc_sd(input_of_caller(environment(), data, n)), f)

gds.cls.cv <- function(x, freq = NULL, f = FALSE, data = NULL, n = NULL)
  give(calc_cv(input_of_caller(environment(), data, n)), f)

gds.cls.median <- function(x, freq = NULL, f = FALSE, data = NULL, n = NULL)
  give(calc_percentile(input_of_caller(environment(), data, n), 0.5), f)

gds.cls.percentile <- function(x, p = c(0.25, 0.5, 0.75), freq = NULL, f = FALSE, data = NULL, n = NULL) {
  check_f(f)
  if (!is.numeric(p) || !length(p) || anyNA(p) || any(p <= 0 | p >= 1))
    stop_cls("'p' must be between 0 and 1: for the 90th percentile write p = 0.90.")
  d <- input_of_caller(environment(), data, n)
  res <- lapply(p, function(q) calc_percentile(d, q))
  if (f) for (i in seq_along(p)) {
    cat("P", fmt(100 * p[i]), " - class ", res[[i]]$class, "\n", sep = "")
    show_formula(res[[i]]$txt, note = i == length(p))
  }
  out <- vapply(res, function(r) r$value, 0)
  if (length(p) > 1) names(out) <- paste0("P", fmt(100 * p))
  out
}

gds.cls.iqr <- function(x, freq = NULL, f = FALSE, data = NULL, n = NULL) {
  d <- input_of_caller(environment(), data, n)
  q1 <- calc_percentile(d, 0.25); q3 <- calc_percentile(d, 0.75)
  give(list(value = q3$value - q1$value, txt = paste0("(", q3$txt, ") - (", q1$txt, ")")), f)
}

gds.cls.mode <- function(x, freq = NULL, f = FALSE, data = NULL, n = NULL) {
  check_f(f)
  d <- input_of_caller(environment(), data, n)
  h <- dens(d)
  if (anyNA(h[d$prop > 0])) need_closed(d, "modal class")
  if (f) {
    cat("Density = proportion / width:\n")
    cat(paste0("  ", format(d$label), "  ", fmt_prop(d$prop, d$count, attr(d, "n.obs", exact = TRUE)), "/",
               fmt(d$up - d$low), " = ", fmt(signif(h, 4)), "\n"), sep = "")
    cat("The modal class is the class with the highest density.\n")
  }
  d$label[which(!is.na(h) & h >= max(h, na.rm = TRUE) - 1e-12)]
}

gds.cls.prop <- function(x, below = Inf, above = -Inf, freq = NULL, f = FALSE, data = NULL, n = NULL) {
  ok <- function(v) is.numeric(v) && length(v) == 1 && !is.na(v)
  if (!ok(below) || !ok(above) || (is.infinite(below) && is.infinite(above)))
    stop_cls("Write a value, for example gds.cls.prop(x, below = 30) or gds.cls.prop(x, above = 85).")
  if (above >= below) stop_cls("'above' must be smaller than 'below'.")
  res <- calc_prop(input_of_caller(environment(), data, n), above, below)
  out <- give(res, f)
  if (f && !is.null(res$n))
    cat("Number of observations: ", fmt(signif(out, 6)), " * ", fmt(res$n), " = ", fmt(round(out * res$n, 2)), "\n", sep = "")
  out
}

gds.cls.table <- function(x, freq = NULL, data = NULL, n = NULL) {
  d <- input_of_caller(environment(), data, n)
  out <- data.frame(Class = d$label, Count = d$count, Prop = d$prop, Cum.Prop = cumsum(d$prop),
                    Width = d$up - d$low, Density = dens(d), Midpoint = mid(d))
  out$Midpoint[is.infinite(out$Midpoint)] <- NA
  if (anyNA(d$count)) out$Count <- NULL
  out
}

gds.cls.summary <- function(x, freq = NULL, data = NULL, n = NULL) {
  d <- input_of_caller(environment(), data, n)
  q <- function(p) calc_percentile(d, p)$value
  c(Mean = calc_mean(d)$value, Q1 = q(0.25), Median = q(0.5), Q3 = q(0.75), IQR = q(0.75) - q(0.25),
    Var = calc_var(d)$value, SD = calc_sd(d)$value, CV = calc_cv(d)$value)
}
