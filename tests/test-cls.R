library(GDS)
near <- function(a, b, tol = 1e-6) stopifnot(length(a) == length(b), all(abs(a - b) < tol))
fails <- function(expr, pattern) {
  m <- tryCatch({ suppressMessages(expr); "no error" }, error = conditionMessage)
  if (!grepl(pattern, m)) stop("expected '", pattern, "', got: ", m)
}
# value of the formula printed by f = TRUE
formula_of <- function(expr) {
  out <- capture.output(expr)
  a <- which(out == "Formula:")[1]; b <- grep("^Approximate", out)[1]
  eval(parse(text = out[(a + 1):(b - 1)]))
}

# a data frame, checked against the same calculation done by hand
v <- c(1, 2, 12, 13, 14, 15, 16, 25, 31, 44, 49)
df <- data.frame(z = cut(v, c(0, 10, 20, 50), right = FALSE))
m <- c(5, 15, 35)[as.integer(df$z)]
near(gds.cls.mean(df$z), mean(m)); near(gds.cls.var(df$z), var(m)); near(gds.cls.sd(df$z), sd(m))
near(gds.cls.cv(df$z), sd(m) / mean(m))
near(gds.cls.median(df$z), 10 + (0.5 - 2/11) / (5/11/10))
stopifnot(gds.cls.mode(df$z) == "[10,20)")
near(gds.cls.prop(df$z, below = 15), 2/11 + 5/11/2)
near(gds.cls.prop(df$z, above = 10, below = 20), 5/11)
near(gds.cls.prop(df$z, above = 15) + gds.cls.prop(df$z, below = 15), 1)

# every way of writing the same input gives the same result
cn <- c(2, 5, 4); e <- c(0, 10, 20, 50); tab <- data.frame(cl = c("[0,10)", "[10,20)", "[20,50]"), k = cn)
all_ways <- c(gds.cls.var(z, data = df), gds.cls.var("z", data = df), gds.cls.var(as.character(df$z)),
              gds.cls.var(e, freq = cn), gds.cls.var(e, cn), gds.cls.var(cl, freq = k, data = tab),
              gds.cls.var(e, freq = cn / 11, n = 11))
near(all_ways, rep(var(m), 7))
near(gds.cls.var(e, freq = cn / 11), var(m) * 10 / 11)
g <- function() { local_df <- df; w <- cn; c(gds.cls.mean(local_df$z), gds.cls.mean(z, data = local_df), gds.cls.mean(e, freq = w)) }
near(g(), rep(mean(m), 3))
near(sapply(list(df$z, df$z), gds.cls.mean), rep(mean(m), 2))
near(sapply(split(df$z, rep(1:2, length.out = 11)), gds.cls.mean), tapply(m, rep(1:2, length.out = 11), mean))

# the printed formula is valid R code and gives the result
near(formula_of(gds.cls.mean(df$z, f = TRUE)), gds.cls.mean(df$z))
near(formula_of(gds.cls.var(df$z, f = TRUE)), gds.cls.var(df$z))
near(formula_of(gds.cls.sd(df$z, f = TRUE)), gds.cls.sd(df$z))
near(formula_of(gds.cls.cv(df$z, f = TRUE)), gds.cls.cv(df$z))
near(formula_of(gds.cls.median(df$z, f = TRUE)), gds.cls.median(df$z))
near(formula_of(gds.cls.iqr(df$z, f = TRUE)), gds.cls.iqr(df$z))
near(formula_of(gds.cls.prop(df$z, 25, 5, f = TRUE)), gds.cls.prop(df$z, 25, 5))
set.seed(1)
for (i in 1:60) {
  k <- sample(2:14, 1)
  b <- sort(sample(-300:900, k + 1)) / sample(c(1, 2, 10), 1)
  w <- sample(0:400, k, TRUE); w[1] <- w[1] + 1
  if (sum(w) %in% c(1, 100)) next
  near(formula_of(gds.cls.mean(b, w, f = TRUE)), gds.cls.mean(b, w), 1e-5)
  near(formula_of(gds.cls.var(b, w, f = TRUE)) / gds.cls.var(b, w), 1, 1e-4)
  near(formula_of(gds.cls.median(b, w, f = TRUE)), gds.cls.median(b, w), 1e-5)
  near(formula_of(gds.cls.iqr(b, w, f = TRUE)), gds.cls.iqr(b, w), 1e-5)
  # half of the observations are below the median
  near(gds.cls.prop(b, below = gds.cls.median(b, w), freq = w), 0.5)
}
# narrow console: the formula is split on several lines but still works
old <- options(width = 45); near(formula_of(gds.cls.mean(c(0:20), rep(0.05, 20), f = TRUE)), 10); options(old)

# labels written in other ways, order of character values, empty classes
near(gds.cls.mean(c("10-20", "0-10"), freq = c(1, 3)), 7.5)
near(gds.cls.mean(c("[1e+05,2e+05)", "[20000,1e+05)")), 105000)
near(gds.cls.mean(factor("[0,2)", levels = c("[0,2)", "[2,4)"))), 1)
stopifnot(nrow(gds.cls.table(df$z)) == 3, length(gds.cls.summary(df$z)) == 8)
near(gds.cls.percentile(df$z, c(0.1, 0.9)), c(5.5, 20 + (0.9 - 7/11) / (4/11/30)))

# an open class blocks the mean but not the median
op <- c("[0,50)", "[50,100)", "100+")
near(gds.cls.median(op, freq = c(0.4, 0.4, 0.2)), 62.5)
fails(gds.cls.mean(op, freq = c(0.4, 0.4, 0.2)), "no limit on one side")

# clear messages when the input is wrong
fails(gds.cls.mean(v), "not in classes: it contains the exact numbers")
fails(gds.cls.mean(c("Yes", "No")), "not in classes: 'No'")
fails(gds.cls.mean(c(0, 1), freq = c(0.2, 0.3, 0.5)), "you need 4")
fails(gds.cls.mean(c(1, 5, 10), freq = c(5, 3, 2)), "write c\\(0, 1, 5, 10\\)")
fails(gds.cls.mean(c(0, 5, 10), freq = c(5, 3, 2)), "add it after 10")
fails(gds.cls.mean(e, freq = c(0.2, 0.5, 0.1)), "add up to 1")
fails(gds.cls.mean(c(0, 20, 10, 50), freq = cn), "smallest to the largest")
fails(gds.cls.mean(c("[0,10)", "[5,20)"), freq = c(1, 2)), "overlap")
fails(gds.cls.percentile(df$z, 90), "0.90")
fails(gds.cls.prop(df$z), "below = 30")
fails(gds.cls.mean(), "Write the variable")
fails(gds.cls.mean(df$z, f = 3), "TRUE or FALSE")
fails(gds.cls.mean(rep(NA_character_, 3)), "empty")
cat("All tests passed\n")
