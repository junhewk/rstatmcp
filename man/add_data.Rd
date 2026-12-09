\name{add_data}
\alias{add_data}
\title{Choose columns for the local R connection}
\usage{
add_data()
}
\description{
Opens a file chooser for a CSV in an interactive R session. Choose the
columns and types to use, then check the description and practice rows
before saving. The available types include numbers, ordered and unordered
categories, dates, text, and person numbers for repeated rows. You can
also hide a column.
}
\details{
Saving starts a local socket listener and allows the AI to run practice
code and create variables in this R session. The newest listening R
session receives calls from the registered tools. Practice files and
real results go in \file{~/rstatmcp-results}. The session keeps a password-encrypted
copy of the CSV, the column description, and the request queue in its
temporary directory. R keeps the listener's port and access token in
\file{session.json} in the package's user data directory. Run
\code{add_data()} again after restarting R.

R draws invented people from rounded column summaries. It learns
approximate pairwise relationships from the exploration half. When a
person ID is available, each person's rows stay together even if the
person number is hidden. Use \code{\link{review}} to check
practice findings on the confirmation half. If either half has fewer than
100 people, R draws practice columns independently and reviews all the
data. When a person number is shown, the preview identifies columns that
use one value per person.

The next practice call prepares a new \code{data} object using
\code{\link{practice_data}} after you change the dataset.
The password opens the encrypted copy when
\code{\link{review}} needs the real data. The original CSV stays in
its original location.

Set \code{options(rstatmcp.language = "en")} or
\code{options(rstatmcp.language = "ko")} to select the console language.
By default, messages follow the R session's language, with English
used for languages other than Korean.
}
\value{
Invisibly returns \code{NULL}.
}
\examples{
if (interactive()) {
  add_data()
}
}
