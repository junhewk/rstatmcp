\name{practice_data}
\alias{practice_data}
\title{Generate practice data for the current R session}
\usage{
practice_data()
}
\description{
Recreates the simulated practice data for the dataset selected with
\code{\link{add_data}} in this R session.
}
\details{
The generator uses the selected column names, types, categories, and
practice ranges. It draws each column independently and leaves R's
random-number generator state unchanged. The original CSV and the
encrypted copy stay closed.

Save a dataset with \code{\link{add_data}} before calling this function.
The listener runs \code{data <- rstatmcp::practice_data()} when it needs
to initialize \code{data} for a practice call.
}
\value{
A data frame with 200 simulated rows and one column for each selected
column, or zero columns when none are selected. Numeric columns and
date columns (years) are numeric vectors. Categorical columns are factors.
Each column includes four missing values.
}
\examples{
if (interactive()) {
  add_data()
  head(practice_data())
}
}
