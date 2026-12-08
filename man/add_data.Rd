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
The original CSV is read to create a password-encrypted local copy.
The local gateway generates random practice data from the saved column
description. Choose which analyses to request based on what each
analysis is designed to show. The password opens the copy when
\code{\link{review}} needs the real data.
}
\value{
Invisibly returns \code{NULL}.
}
