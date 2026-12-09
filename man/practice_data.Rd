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
The generator uses rounded summaries to draw invented people. It
approximates pairwise relationships learned from the exploration half.
If either half has fewer than 100 people, it draws columns independently.
When person numbers are shown, columns marked as fixed per person use
one value per person and are missing for whole people.
The model also approximates within-person similarity for numeric,
binary, ordinal, and date columns.
R's random-number generator state stays unchanged. The original CSV and
the encrypted copy stay closed.

Save a dataset with \code{\link{add_data}} before calling this function.
The listener runs \code{data <- rstatmcp::practice_data()} when it needs
to initialize \code{data} for a practice call.
}
\value{
A data frame with one column for each selected column, or zero columns
when none are selected. The number of rows is the size of the exploration
half rounded to two significant digits, capped at 2000. Independent
practice uses 200 rows. Binary, ordinal, and nominal columns are factors, date columns are
\code{Date} vectors, and text columns contain fixed example sentences.
Person numbers are grouped integers, and the number of rows per person
follows rounded shares from the real data. Other columns use rounded missing
shares of at least two percent.
}
\examples{
if (interactive()) {
  add_data()
  head(practice_data())
}
}
