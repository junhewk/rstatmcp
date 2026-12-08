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
The CSV path and the selected real data stay in the current R session.
The local gateway reads the saved description and generates practice data
from it.
}
\value{
Invisibly returns \code{NULL}.
}
