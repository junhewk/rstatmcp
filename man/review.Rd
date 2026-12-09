\name{review}
\alias{review}
\title{Review waiting R requests}
\usage{
review()
}
\description{
Shows the AI's description, R code, and requested packages for local
approval after you choose which practice analyses to apply to the real
data. The session checks requests on practice data in a clean R process
before it queues them. Approved requests run on the selected real data
in a separate R process.
}
\details{
\code{try_code} runs in the open R session. Code and output appear in
the console and figures appear in the Plots pane. The \file{practice}
folder under \file{~/rstatmcp-results} contains numbered runs with their scripts,
output, and PNG figures. Replies include up to four PNG figures.

On approval, enter the password set by \code{\link{add_data}} to open
the encrypted copy. The selected real data remains in memory only while
reviewing requests in this call.

Choose the confirmation half to check a finding from practice. Choose
all data for an analysis planned before practice. When either half has
fewer than 100 people, approved analyses use all data. The output and
\file{log.csv} record the choice of rows. The saved \file{analysis.R}
selects the same rows from the original CSV.

The real run saves its output, plots, and a rerunnable script under
\file{rstatmcp-results} in the operating system's home folder. The
number in a dated result folder is the next available number for that
day and is recorded in \file{log.csv}. The header uses the language
selected when the log is created. New entries use the current session's
language. Request numbers start at 1 in each R session. The console
shows the output. The RStudio Viewer or a browser shows the PNG figures.
The AI receives only the request status. macOS uses a
sandbox for the real run. Windows and Linux show an unsandboxed-run
notice before approval.
}
\value{
Invisibly returns \code{NULL}.
}
\examples{
if (interactive()) {
  review()
}
}
