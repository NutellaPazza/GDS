\name{gds.cls}
\alias{gds.cls}
\alias{gds.cls.mean}
\alias{gds.cls.var}
\alias{gds.cls.sd}
\alias{gds.cls.cv}
\alias{gds.cls.median}
\alias{gds.cls.percentile}
\alias{gds.cls.iqr}
\alias{gds.cls.mode}
\alias{gds.cls.prop}
\alias{gds.cls.table}
\alias{gds.cls.summary}
\title{Summary statistics for variables measured in classes}
\description{
Approximate the usual summary statistics when only the classes of a variable
are known, for example \code{[10,20)}. With \code{f = TRUE} the functions also
print the formula with the numbers filled in.
}
\usage{
gds.cls.mean(x, freq = NULL, f = FALSE, data = NULL, n = NULL)
gds.cls.var(x, freq = NULL, f = FALSE, data = NULL, n = NULL)
gds.cls.sd(x, freq = NULL, f = FALSE, data = NULL, n = NULL)
gds.cls.cv(x, freq = NULL, f = FALSE, data = NULL, n = NULL)
gds.cls.median(x, freq = NULL, f = FALSE, data = NULL, n = NULL)
gds.cls.percentile(x, p = c(0.25, 0.5, 0.75), freq = NULL, f = FALSE,
             data = NULL, n = NULL)
gds.cls.iqr(x, freq = NULL, f = FALSE, data = NULL, n = NULL)
gds.cls.mode(x, freq = NULL, f = FALSE, data = NULL, n = NULL)
gds.cls.prop(x, below = Inf, above = -Inf, freq = NULL, f = FALSE,
         data = NULL, n = NULL)
gds.cls.table(x, freq = NULL, data = NULL, n = NULL)
gds.cls.summary(x, freq = NULL, data = NULL, n = NULL)
}
\arguments{
\item{x}{a variable measured in classes (factor or character). For a table
typed by hand, the endpoints of the classes, \code{c(0, 10, 20, 50)}, or their
labels, \code{c("[0,10)", "[10,20)", "[20,50]")}.}
\item{freq}{only for a table typed by hand: the counts or the proportions of
the classes.}
\item{f}{if \code{TRUE}, the formula is printed before the result.}
\item{data}{the data frame that contains \code{x}. Not needed if you write
\code{df$x}.}
\item{n}{only when \code{freq} contains proportions: the number of
observations. It is used for the factor n/(n-1) of the sample variance.}
\item{p}{the percentiles, between 0 and 1.}
\item{below, above}{the limits of the proportion. Use one of them or both.}
}
\details{
The observations are assumed to be uniformly distributed within each class.
The mean and the variance replace each class with its midpoint. The median and
the percentiles are the points that leave the required area on their left in
the histogram. The modal class is the one with the highest density, not the one
with the highest frequency.

The variance is multiplied by n/(n-1) when the number of observations is known.
If only the proportions are given, it is the variance of a population.
}
\value{
A number. \code{gds.cls.percentile} returns one number for each percentile,
\code{gds.cls.mode} the label of the modal class, \code{gds.cls.table} a data frame and
\code{gds.cls.summary} a named vector.
}
\examples{
df <- data.frame(Income = cut(c(5, 12, 14, 18, 22, 27, 35, 48),
                              c(0, 10, 20, 50), right = FALSE))
gds.cls.mean(df$Income)
gds.cls.mean(Income, data = df, f = TRUE)
gds.cls.prop(df$Income, below = 15, f = TRUE)

# a table typed by hand
ends <- c(0, 10, 20, 50)
p <- c(0.2, 0.5, 0.3)
gds.cls.median(ends, freq = p, f = TRUE)
gds.cls.percentile(ends, 0.9, freq = p)
gds.cls.var(ends, freq = p, n = 200)
}
