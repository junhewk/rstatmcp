\name{add_data}
\alias{add_data}
\title{Choose columns for the local R connection}
\usage{
add_data()
}
\description{
Opens a file chooser for a CSV in an interactive R session. Review which
columns the AI can see and check the description and practice rows before
saving.
}
\details{
Saving starts the listener and creates a password-encrypted copy in
the session's temporary directory. R removes the copy, the column
description, and the request queue at the end of the session. Run
\code{add_data()} again after restarting R.

The listener generates random practice data from the column description.
The next practice call prepares a new \code{data} object after you
change the dataset. The password opens the encrypted copy when
\code{\link{review}} needs the real data. The original CSV stays in
its original location.
}
\value{
Invisibly returns \code{NULL}.
}
